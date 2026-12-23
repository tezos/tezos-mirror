// SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>
//
// SPDX-License-Identifier: MIT

//! Execution of Michelson views reachable through the cross-runtime HTTP
//! protocol.
//!
//! A view call is an HTTP GET on `http://tezos/<address>/<view_name>`. The
//! request body carries the view's input as Micheline bytes (empty body →
//! `Unit`). The Micheline-encoded result is deposited on the dispatch
//! slot of the CRAC journal (same slot the Michelson `%collect_result`
//! entry fills for entrypoint calls); the outer `serve()` takes that
//! slot to build the HTTP response body.
//!
//! An implicit account has no code: its only view is
//! [`tezos_execution::authenticator::AUTHENTICATE_MANAGER`], served natively
//! once it is stateful.
//!
//! Views are read-only: no value transfer is accepted, no CRAC receipt is
//! produced, and MIR rejects side-effectful instructions inside view code
//! at typechecking time.

use std::collections::BTreeMap;
use tezos_evm_runtime::runtime_keyspaces::RuntimeKeyspaces;

use mir::ast::{
    AddressHash, BorrowedUnparseError, Micheline, RcTypedValue, Type, TypedValue,
};
use mir::context::{CtxTrait, LookupViewError, TypecheckingCtx};
use mir::gas::OutOfGas;
use mir::interpreter::{EnshrinedViewDispatchError, InterpretError};
use mir::parser::Parser;
use mir::typechecker::type_props::TypeProperty;
use mir::typechecker::{
    typecheck_value, typecheck_view, AllowForgedLazyStorageId, TcError,
};
use tezos_execution::account_storage::{TezosAccount, TezosOriginatedAccount};
use tezos_execution::authenticator::implicit_view_type;
use tezos_execution::context;
use tezos_execution::mir_ctx::{Ctx, ExecCtx, InterpretContext, OperationCtx, TcCtx};
use tezos_execution::TezlinkOperationGas;
use tezos_protocol::contract::Contract;
use tezos_smart_rollup::types::PublicKeyHash;
use tezos_smart_rollup_keyspace::KeySpaceLoader;
use tezosx_interfaces::{Milligas, TezosXRuntimeError};
use tezosx_journal::TezosXJournal;
use tezosx_types::Mutez;

use crate::{headers, url, ExecuteRequestOutcome, RequestFailure, NULL_PKH};

/// Classify a MIR typechecker error into the right HTTP-surface error.
///
/// The invariant here is that **every** error must map to a catchable
/// 4XX status — a 5XX would abort the whole block, and view
/// typechecking iterates over types declared by the target contract,
/// so an attacker could otherwise deploy a contract with deeply-nested
/// storage/view types and force an uncatchable failure during
/// `parse_ty`.
///
/// `OutOfGas` (and the other resource-exhaustion shapes, see
/// [`TcError::is_out_of_gas`]) needs specific routing
/// (→ [`TezosXRuntimeError::OutOfGas`], catchable 429). Every other
/// `TcError` is a deterministic, caller-visible failure (malformed
/// input, type mismatch, unknown entrypoint, ...) and maps to
/// [`TezosXRuntimeError::BadRequest`] (→ 400).
fn classify_tc_error(e: TcError) -> TezosXRuntimeError {
    if e.is_out_of_gas() {
        TezosXRuntimeError::OutOfGas
    } else {
        TezosXRuntimeError::BadRequest(e.to_string())
    }
}

/// Classify a MIR interpreter error. Same invariant as
/// [`classify_tc_error`]: every error must map to a catchable 4XX
/// **except** kernel-side failures surfaced via
/// [`InterpretError::EnshrinedViewDispatch`] (alias resolution,
/// request-build, unclassifiable peer response),
/// [`InterpretError::AddressRegistryError`] (durable storage I/O) and
/// [`InterpretError::ViewLookupError`] (unreadable stored code or keyring),
/// which route to [`TezosXRuntimeError::Custom`] (→ 500).
/// The `InvalidDestination` arm of `EnshrinedViewDispatch` is
/// caller-controllable (Michelson `string` allows characters that
/// `http::Uri` rejects), so it routes to `BadRequest` instead.
/// Resource exhaustion (see [`InterpretError::is_out_of_gas`], which also
/// covers the exhaustions nested under `TcError` and `LazyStorageError`)
/// routes to [`TezosXRuntimeError::OutOfGas`]; everything else defaults to
/// [`TezosXRuntimeError::BadRequest`].
fn classify_interpret_error(e: InterpretError) -> TezosXRuntimeError {
    // The arms borrow the variant fields; `e` is dropped at function end.
    match &e {
        // All flavours of resource exhaustion → OutOfGas, single-sourced in
        // MIR so that this cannot drift from `classify_tc_error`.
        // `CompareError::Incomparable` (a deterministic type failure) falls
        // through to BadRequest.
        _ if e.is_out_of_gas() => TezosXRuntimeError::OutOfGas,
        InterpretError::EnshrinedViewDispatch(
            err @ EnshrinedViewDispatchError::InvalidDestination { .. },
        ) => TezosXRuntimeError::BadRequest(err.to_string()),
        InterpretError::EnshrinedViewDispatch(err) => {
            TezosXRuntimeError::Custom(err.to_string())
        }
        // Kernel-internal storage failure: must not be catchable as a 4XX.
        // Registry out-of-gas arrives as `InterpretError::OutOfGas`, above.
        InterpretError::AddressRegistryError(err) => {
            TezosXRuntimeError::Custom(err.to_string())
        }
        // The stored code or keyring of an account is unreadable: a failure
        // of the kernel, as for the lookup of the view below. Its out-of-gas
        // arrives above.
        InterpretError::ViewLookupError(err) => {
            TezosXRuntimeError::Custom(err.to_string())
        }
        other => TezosXRuntimeError::BadRequest(mir::bounded_fmt::display_bounded(
            other,
            mir::bounded_fmt::MAX_INTERPRET_ERROR_RENDER_BYTES,
        )),
    }
}

/// The 404 of an implicit account without the view `view_name`, in particular
/// `authenticate_manager` when it has no keyring.
///
/// Do not change this message: `isValidSignature` of `alias_forwarder.sol` and
/// deployed contracts compare it.
fn implicit_view_not_found(
    view_name: &str,
    account: &PublicKeyHash,
) -> TezosXRuntimeError {
    TezosXRuntimeError::NotFound(format!(
        "view {view_name:?} not found on account {account}"
    ))
}

/// Execute a cross-runtime view call.
///
/// The URL must have the shape `http://tezos/<address>/<view_name>`. An
/// implicit account runs its native views, as `VIEW` does.
/// `X-Tezos-Amount` must be `0` — views cannot receive value.
///
/// The Micheline-encoded result is deposited on the CRAC
/// [`TezosXJournal`]'s dispatch slot via
/// [`MichelsonJournal::set_dispatch_result`] — exactly the slot that
/// the entrypoint path fills via the Michelson `%collect_result`
/// entry. [`TezosRuntime::serve`] takes that slot to build the HTTP
/// body, so view and entrypoint results travel through the same
/// mechanism. This also means the view observes the same journal
/// state that an entrypoint call would (storage writes are revertible
/// through the journal) rather than reading out of the
/// operation-start snapshot.
///
/// The returned [`ExecuteRequestOutcome`] carries the gas consumed during
/// typechecking and interpretation, and [`RequestFailure`] does the same
/// on failure, so the caller can report it to the gateway.
pub(crate) fn execute_view_call<Host>(
    runtime: &crate::TezosRuntime,
    registry: &impl tezosx_interfaces::Registry<Journal = tezosx_journal::TezosXJournal>,
    rk: &mut RuntimeKeyspaces<'_, Host>,
    journal: &mut TezosXJournal,
    request: http::Request<Vec<u8>>,
) -> Result<ExecuteRequestOutcome, RequestFailure>
where
    Host: KeySpaceLoader,
{
    let parsed = url::parse_tezos_view_url(request.uri())?;
    let hdrs = headers::parse_request_headers(request.headers())?;

    // Views do not accept value transfer.
    if hdrs.amount != Mutez::ZERO {
        return Err(TezosXRuntimeError::BadRequest(
            "views cannot receive value (X-Tezos-Amount must be 0)".into(),
        )
        .into());
    }

    let view_name = parsed.view_name;
    let destination = parsed.destination;

    // Read the destination's balance once (before `tc_ctx` takes a
    // mutable borrow on `host`) and feed it straight into
    // `ExecCtx.balance` so MIR's `BALANCE` opcode sees the contract
    // balance. `lookup_view_storage_balance` below re-reads balance
    // internally; the extra storage read is the price of keeping this
    // ctx initialized in one shot rather than patching a placeholder.
    let (self_address, contract_account, balance) = match &destination {
        Contract::Originated(kt1) => {
            let dest_account = TezosOriginatedAccount::from_kt1(kt1).map_err(|e| {
                TezosXRuntimeError::NotFound(format!(
                    "destination contract {kt1:?} not found: {e:?}"
                ))
            })?;
            let balance: i64 = dest_account.balance(rk.tez_accounts())?.into();
            (AddressHash::Kt1(kt1.clone()), Some(dest_account), balance)
        }
        // An implicit account runs no contract, and no view of it reads its
        // balance.
        Contract::Implicit(account) => (AddressHash::Implicit(account.clone()), None, 0),
    };

    let source_pkh = PublicKeyHash::from_b58check(NULL_PKH).map_err(|e| {
        TezosXRuntimeError::ConversionError(format!("failed to parse null address: {e}"))
    })?;
    let source_account = context::implicit_from_public_key_hash(&source_pkh)?;

    // Any error here comes from an invalid `X-Tezos-Gas-Limit` header
    // (value above `MAX_LIMIT` or not a valid u32), i.e. a caller
    // mistake — surface it as a catchable 400 rather than a 500
    // `Custom`, and propagate the original error's message through its
    // `Display` impl.
    let mut gas =
        TezlinkOperationGas::start_milligas(u64::from(Milligas::from(hdrs.gas_limit)))
            .map_err(|e| TezosXRuntimeError::BadRequest(e.to_string()))?;
    let mut tc_ctx = TcCtx {
        rk,
        operation_gas: &mut gas,
        big_map_diff: BTreeMap::new(),
        interpret_context: InterpretContext::new(),
        temporary_big_map_id_allocator: journal
            .michelson
            .temporary_big_map_id_allocator(),
        stateful_accounts_enabled: runtime.stateful_accounts_enabled,
    };
    // Views have no notion of origination or of a running batch: no
    // internal operations are produced (typechecked away by `in_view`)
    // and no new contract can be originated, so the per-operation
    // counter is left at default — it is never observed by view code.
    // The origination nonce is not set up at all: it lives on the
    // journal, and view code cannot reach it.
    let mut counter = 0u128;
    let mut operation_ctx = OperationCtx {
        source: &source_account,
        counter: &mut counter,
        // Views cannot emit operations, so no internal-operation
        // replay can occur; the set is left empty.
        applied_counters: std::collections::BTreeSet::new(),
        level: &hdrs.block_number,
        now: &hdrs.timestamp,
        chain_id: &runtime.chain_id,
        source_public_key: &[],
        crac_chain_depth: hdrs.crac_depth,
        crac_origin: hdrs.crac_origin_contract.clone(),
        delegated_storage_cost: Mutez::ZERO,
    };

    // Arena holding all Micheline allocations for typechecking and
    // interpretation. Its lifetime is bounded by this function's scope,
    // which matches the typechecked view code's `'a`.
    let parser = Parser::new();

    let body = request.into_body();
    let input_mich = if body.is_empty() {
        Micheline::from(())
    } else {
        Micheline::decode_raw(&parser.arena, &body, tc_ctx.gas())
            .map_err(|OutOfGas| TezosXRuntimeError::OutOfGas)?
            .map_err(|e| {
                TezosXRuntimeError::BadRequest(format!(
                    "failed to decode view input as Micheline: {e:?}"
                ))
            })?
    };

    // ExecCtx carries what MIR's VIEW semantics expect: self = dest,
    // sender = caller alias, amount = 0 (checked above), balance =
    // destination balance just read, and no contract for an implicit
    // account.
    let sender_address = match &hdrs.sender {
        Contract::Originated(kt1) => AddressHash::Kt1(kt1.clone()),
        Contract::Implicit(pkh) => AddressHash::Implicit(pkh.clone()),
    };
    let exec_ctx = ExecCtx {
        sender: sender_address,
        amount: 0,
        self_address,
        balance,
        contract_account,
    };

    let mut mir_ctx = Ctx {
        tc_ctx: &mut tc_ctx,
        exec_ctx,
        operation_ctx: &mut operation_ctx,
        journal: &mut *journal,
        registry,
        address_registry_diff: Vec::new(),
        enshrined_paid_storage: 0.into(),
    };

    // Wrap the metered work so its gas can be read once after it runs. On
    // failure the metered figure is attached to the RequestFailure below,
    // so a fault after metering reports its real gas rather than unset.
    let mir_result: Result<Vec<u8>, TezosXRuntimeError> = (|| {
        let result_rc = match &destination {
            Contract::Originated(destination_kt1) => {
                let (view, storage_ty_mich, storage_bytes, _) = mir_ctx
                    .lookup_view_storage_balance(
                        destination_kt1,
                        &view_name,
                        &parser.arena,
                    )
                    .map_err(|e| match e {
                        // Decoding the target's script is metered against the
                        // caller's forwarded budget: exhausting it is a caller
                        // mistake (catchable 429), not a kernel fault. Every other
                        // lookup failure means an originated contract's stored
                        // code is unreadable, which is.
                        LookupViewError::OutOfGas(OutOfGas) => {
                            TezosXRuntimeError::OutOfGas
                        }
                        e => TezosXRuntimeError::Custom(format!(
                            "view lookup on contract {destination_kt1:?} failed: {e}"
                        )),
                    })?
                    .ok_or_else(|| {
                        TezosXRuntimeError::NotFound(format!(
                            "view {view_name:?} not found on contract {destination_kt1:?}"
                        ))
                    })?;

                // Type parsing runs on types declared by the target contract — an
                // attacker-controllable surface. Route OOG here as OutOfGas so
                // malformed type declarations cannot abort the block.
                let storage_ty = storage_ty_mich
                    .parse_ty(mir_ctx.gas())
                    .map_err(classify_tc_error)?;
                let input_ty = view
                    .input_type
                    .parse_ty(mir_ctx.gas())
                    .map_err(classify_tc_error)?;
                let output_ty = view
                    .output_type
                    .parse_ty(mir_ctx.gas())
                    .map_err(classify_tc_error)?;

                // Typecheck the contract's stored storage against its declared type.
                // Use the module-level `typecheck_value` that takes a `&Type` so
                // that MIR doesn't re-parse `storage_ty` from a Micheline roundtrip
                // on every view call (saves 3 `parse_ty` over the hot path).
                let storage_mich =
                    Micheline::decode_raw(&parser.arena, &storage_bytes, mir_ctx.gas())
                        .map_err(|OutOfGas| TezosXRuntimeError::OutOfGas)?
                        .map_err(|e| {
                            TezosXRuntimeError::Custom(format!(
                                "failed to decode storage: {e:?}"
                            ))
                        })?;
                // The storage is the target contract's own committed state, so it may
                // legitimately reference big_maps it owns by id.
                let storage = typecheck_value(
                    &storage_mich,
                    &mut mir_ctx,
                    &storage_ty,
                    AllowForgedLazyStorageId::Yes,
                )
                .map_err(classify_tc_error)?;

                // Typecheck the caller-supplied input against the view's declared input
                // type. The input comes from outside the contract's own state, so
                // forged lazy-storage ids are rejected.
                let input = typecheck_value(
                    &input_mich,
                    &mut mir_ctx,
                    &input_ty,
                    AllowForgedLazyStorageId::No,
                )
                .map_err(classify_tc_error)?;

                // Typecheck the view body. `typecheck_view` sets the `in_view` flag
                // that bars side-effectful instructions. Reaching the non-Seq
                // branch would mean the target contract's on-chain view is
                // structurally corrupt (L1 origination would have rejected it), so
                // we surface it as a server-side `Custom` error rather than blaming
                // the caller with a 400.
                let instrs = match view.code {
                    Micheline::Seq(s) => s,
                    _ => {
                        return Err(TezosXRuntimeError::Custom(format!(
                            "view {view_name:?} on {destination_kt1:?} has non-Seq code; \
                             contract storage is corrupt"
                        )));
                    }
                };
                let stateful_accounts = mir_ctx.stateful_accounts();
                let code = typecheck_view(
                    instrs,
                    mir_ctx.gas(),
                    Type::new_pair(input_ty, storage_ty),
                    output_ty,
                    stateful_accounts,
                )
                .map_err(classify_tc_error)?;

                let mut stk = mir::stk![TypedValue::new_pair(input, storage)];
                for instr in code.as_ref() {
                    instr
                        .interpret(&mut mir_ctx, &parser.arena, &mut stk)
                        .map_err(classify_interpret_error)?;
                }

                stk.pop().ok_or_else(|| {
                    TezosXRuntimeError::Custom(
                        "view execution left an empty stack".into(),
                    )
                })?
            }
            Contract::Implicit(account) => {
                let (input_ty, output_ty) = implicit_view_type(&view_name)
                    .ok_or_else(|| implicit_view_not_found(&view_name, account))?;
                let input = typecheck_value(
                    &input_mich,
                    &mut mir_ctx,
                    &input_ty,
                    AllowForgedLazyStorageId::No,
                )
                .map_err(classify_tc_error)?;
                // The same function as `VIEW`; `None` when the account has no
                // keyring, which lets the EVM runtime fall back to its key.
                let result = mir_ctx
                    .run_implicit_view(account, &view_name, &input, &input_ty, &output_ty)
                    .map_err(classify_interpret_error)?
                    .ok_or_else(|| implicit_view_not_found(&view_name, account))?;
                RcTypedValue::new(result)
            }
        };

        result_rc
            .clone_into_micheline_optimized_legacy(
                &parser.arena,
                mir_ctx.gas(),
                Some(TypeProperty::Packable),
            )
            .map_err(|e| match e {
                BorrowedUnparseError::OutOfGas => TezosXRuntimeError::OutOfGas,
                BorrowedUnparseError::UnsupportedUnparsing => TezosXRuntimeError::Custom(
                    "view result carries an operation, which cannot be unparsed".into(),
                ),
                BorrowedUnparseError::UnsatisfiedProperty(prop) => {
                    TezosXRuntimeError::Custom(format!(
                        "view result carries a sub-value that is not {prop}"
                    ))
                }
            })?
            .encode(mir_ctx.gas())
            .map_err(|OutOfGas| TezosXRuntimeError::OutOfGas)?
            .map_err(|e| {
                TezosXRuntimeError::Custom(format!("failed to encode view result: {e}"))
            })
    })();

    // Release the inner `&mut` borrow on `staticcall_bridge` (and
    // through it on `journal`) before reading gas back from `tc_ctx`
    // and before the outer caller writes to `journal`.
    drop(mir_ctx);
    let consumed_milligas: u64 = tc_ctx.operation_gas.total_milligas_consumed().into();

    let encoded = mir_result.map_err(|error| RequestFailure {
        error,
        consumed_milligas: Some(consumed_milligas),
    })?;

    // Deposit the encoded view result on the dispatch slot that
    // `TezosRuntime::serve` opened for this call — the same slot the
    // entrypoint path fills via `%collect_result`. `NoSlot` is
    // impossible because `serve` always pushes the slot at entry;
    // `AlreadySet` is impossible because the view path writes the
    // slot exactly once per dispatch and Michelson view code cannot
    // emit a `%collect_result` operation (typechecker forbids
    // side-effectful instructions with `in_view = true`).
    journal
        .michelson
        .set_dispatch_result(encoded)
        .map_err(|e| {
            TezosXRuntimeError::Custom(format!(
                "failed to deposit view result into journal: {e}"
            ))
        })?;
    Ok(ExecuteRequestOutcome {
        delegated_storage_cost: Mutez::ZERO,
        consumed_milligas,
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn classify_tc_error_out_of_gas() {
        assert!(matches!(
            classify_tc_error(TcError::OutOfGas(mir::gas::OutOfGas)),
            TezosXRuntimeError::OutOfGas
        ));
    }

    #[test]
    fn classify_tc_error_other_is_bad_request() {
        assert!(matches!(
            classify_tc_error(TcError::FailNotInTail),
            TezosXRuntimeError::BadRequest(_)
        ));
    }

    #[test]
    fn classify_interpret_error_out_of_gas() {
        assert!(matches!(
            classify_interpret_error(InterpretError::OutOfGas),
            TezosXRuntimeError::OutOfGas
        ));
    }

    #[test]
    fn classify_interpret_error_nested_tc_out_of_gas() {
        assert!(matches!(
            classify_interpret_error(InterpretError::TcError(TcError::OutOfGas(
                mir::gas::OutOfGas
            ))),
            TezosXRuntimeError::OutOfGas
        ));
    }

    #[test]
    fn classify_interpret_error_other_is_bad_request() {
        assert!(matches!(
            classify_interpret_error(InterpretError::Overflow),
            TezosXRuntimeError::BadRequest(_)
        ));
    }

    #[test]
    fn classify_tc_error_cost_overflow_and_compare_cost_are_oog() {
        use mir::gas::{CompareError, CostOverflow};
        assert!(matches!(
            classify_tc_error(TcError::CostOverflow(CostOverflow)),
            TezosXRuntimeError::OutOfGas
        ));
        assert!(matches!(
            classify_tc_error(TcError::CompareError(CompareError::Cost(CostOverflow))),
            TezosXRuntimeError::OutOfGas
        ));
        // A COMPARE that exhausts the budget mid-walk surfaces as
        // CompareError::OutOfGas and must route to OutOfGas, not BadRequest.
        assert!(matches!(
            classify_tc_error(TcError::CompareError(CompareError::OutOfGas(
                mir::gas::OutOfGas
            ))),
            TezosXRuntimeError::OutOfGas
        ));
    }

    #[test]
    fn classify_tc_error_incomparable_is_bad_request() {
        use mir::gas::CompareError;
        assert!(matches!(
            classify_tc_error(TcError::CompareError(CompareError::Incomparable)),
            TezosXRuntimeError::BadRequest(_)
        ));
    }

    #[test]
    fn classify_interpret_error_cost_overflow_and_nested_tc_are_oog() {
        use mir::gas::{CompareError, CostOverflow};
        assert!(matches!(
            classify_interpret_error(InterpretError::CostOverflow(CostOverflow)),
            TezosXRuntimeError::OutOfGas
        ));
        assert!(matches!(
            classify_interpret_error(InterpretError::CompareError(CompareError::Cost(
                CostOverflow
            ))),
            TezosXRuntimeError::OutOfGas
        ));
        assert!(matches!(
            classify_interpret_error(InterpretError::CompareError(
                CompareError::OutOfGas(mir::gas::OutOfGas)
            )),
            TezosXRuntimeError::OutOfGas
        ));
        // Nested TcError OOG goes through `TcError::is_out_of_gas`.
        assert!(matches!(
            classify_interpret_error(InterpretError::TcError(TcError::CostOverflow(
                CostOverflow
            ))),
            TezosXRuntimeError::OutOfGas
        ));
        // So does gas exhaustion while manipulating lazy storage.
        assert!(matches!(
            classify_interpret_error(InterpretError::LazyStorageError(
                mir::ast::big_map::LazyStorageError::OutOfGasError(mir::gas::OutOfGas)
            )),
            TezosXRuntimeError::OutOfGas
        ));
    }

    #[test]
    fn classify_interpret_error_nested_tc_non_oog_is_bad_request() {
        assert!(matches!(
            classify_interpret_error(InterpretError::TcError(TcError::FailNotInTail)),
            TezosXRuntimeError::BadRequest(_)
        ));
    }

    #[test]
    fn classify_interpret_error_internal_error_is_bad_request() {
        use mir::interpreter::InterpretInvariant;
        // `InterpretError::InternalError` is the interpreter-side parallel
        // of `TcError::InternalError`: it surfaces invariant violations
        // unreachable for typechecked input. It must route to BadRequest
        // (catchable revert), matching how `TcError::InternalError`
        // already does — never silently to OutOfGas.
        for inv in [
            InterpretInvariant::EmptyValueStackPop,
            InterpretInvariant::TypeMismatchOnPop { expected: "V::Foo" },
            InterpretInvariant::TypeMismatchOnTop { expected: "V::Foo" },
            InterpretInvariant::TypeMismatch { expected: "V::Foo" },
            InterpretInvariant::UnreachableState,
            InterpretInvariant::ExpectedPairResult,
            InterpretInvariant::ExpectedListOperation,
            InterpretInvariant::ExpectedOperationElement,
        ] {
            assert!(matches!(
                classify_interpret_error(InterpretError::InternalError(inv)),
                TezosXRuntimeError::BadRequest(_)
            ));
        }
    }

    /// `EnshrinedViewDispatchError::InvalidDestination` carries caller-
    /// supplied data (the destination URL the Michelson program passed)
    /// — caller-controllable malformed input must route to
    /// [`TezosXRuntimeError::BadRequest`] (4xx, catchable revert) so the
    /// caller can recover. The other three `EnshrinedViewDispatchError`
    /// variants (`AliasResolution`, `DispatchSetup`,
    /// `UnclassifiableResponse`) represent kernel-side brokenness
    /// reachable from a MIR `VIEW staticcall_evm` and must route to
    /// [`TezosXRuntimeError::Custom`], which the gateway maps to a 5xx
    /// blueprint-abort. Pin every routing so a future arm reorder or
    /// guard typo cannot silently flip them; the inline `match` over
    /// every variant is exhaustive, so a future 5th variant fails to
    /// compile until its expected routing is decided here.
    #[test]
    fn classify_interpret_error_enshrined_view_dispatch_routing() {
        use EnshrinedViewDispatchError::*;
        let cases = [
            InvalidDestination {
                destination: "not-a-url".to_owned(),
            },
            AliasResolution,
            DispatchSetup,
            UnclassifiableResponse { status: 599 },
        ];
        for case in cases {
            // Exhaustive match: a future variant must add its routing
            // decision here AND to `cases` above, or this test fails to
            // compile.
            let expected_is_bad_request = match &case {
                InvalidDestination { .. } => true,
                AliasResolution | DispatchSetup | UnclassifiableResponse { .. } => false,
            };
            let actual = classify_interpret_error(InterpretError::EnshrinedViewDispatch(
                case.clone(),
            ));
            if expected_is_bad_request {
                assert!(
                    matches!(actual, TezosXRuntimeError::BadRequest(_)),
                    "expected BadRequest for {case:?}, got {actual:?}",
                );
            } else {
                assert!(
                    matches!(actual, TezosXRuntimeError::Custom(_)),
                    "expected Custom for {case:?}, got {actual:?}",
                );
            }
        }
    }

    /// An unreadable stored code or keyring is kernel-internal → `Custom` (5xx).
    #[test]
    fn classify_interpret_error_view_lookup_is_custom_unless_out_of_gas() {
        assert!(matches!(
            classify_interpret_error(InterpretError::ViewLookupError(
                LookupViewError::HostError("unreadable".into())
            )),
            TezosXRuntimeError::Custom(_)
        ));
        assert!(matches!(
            classify_interpret_error(InterpretError::ViewLookupError(
                LookupViewError::OutOfGas(OutOfGas)
            )),
            TezosXRuntimeError::OutOfGas
        ));
    }

    /// Registry storage I/O failures are kernel-internal → `Custom` (5xx).
    #[test]
    fn classify_interpret_error_address_registry_is_custom() {
        use mir::context::AddressRegistryError;
        assert!(matches!(
            classify_interpret_error(InterpretError::AddressRegistryError(
                AddressRegistryError::MissingCounter
            )),
            TezosXRuntimeError::Custom(_)
        ));
    }
}
