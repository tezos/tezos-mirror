// SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>
//
// SPDX-License-Identifier: MIT

use mir::ast::{
    annotations::FieldAnnotation, Address, AddressHash, BinWriter, ByteReprTrait, Emit,
    Operation, OperationInfo, Or, RcTypedValue, TransferTokens, TypedValue,
};
use mir::ast::{PublicKeyHash, Type};
use mir::typechecker::{typecheck_value, AllowForgedLazyStorageId};
use mir::{
    ast::{Entrypoint, Micheline},
    context::CtxTrait,
    gas::OutOfGas,
};
use num_bigint::BigUint;
use num_traits::ToPrimitive;
#[cfg(test)]
use num_traits::Zero;
use primitive_types::U256;
use sha3::{Digest, Keccak256};
use std::collections::HashMap;
use tezos_crypto_rs::hash::ContractKt1Hash;
use tezos_evm_runtime::runtime_keyspaces::RuntimeKeyspaces;
use tezos_protocol::contract::Contract;
use tezos_smart_rollup_keyspace::{KeyError, KeySpace, KeySpaceError, KeySpaceLoader};
use tezos_tezlink::block::AppliedOperation;
use tezos_tezlink::operation_result::{
    ApplyOperationError, ContentResult, InternalOperationSum, TransferError,
    UpgraderError,
};
use tezosx_interfaces::TezosXRuntimeError;
use tezosx_interfaces::{
    canonicalize_native_address,
    headers::{format_tez_from_mutez, parse_mutez_opt, MutezHeaderError},
    resolve_routing, translate_original_source, AliasInfo, Classification,
    CrossRuntimeContext, Gas, Milligas, Registry, RoutingDecision, RuntimeId,
    ALIAS_LOOKUP_COST, ERR_FORBIDDEN_TEZOS_HEADER, ERR_SAME_RUNTIME_NAC, X_TEZOS_AMOUNT,
    X_TEZOS_BLOCK_NUMBER, X_TEZOS_CRAC_ID, X_TEZOS_GAS_CONSUMED, X_TEZOS_GAS_LIMIT,
    X_TEZOS_SENDER, X_TEZOS_SOURCE, X_TEZOS_SOURCE_RUNTIME, X_TEZOS_STORAGE_COST,
    X_TEZOS_TIMESTAMP,
};
use tezosx_journal::TezosXJournal;
use tezosx_types::{Mutez, StorageReadErrorKind};

use crate::account_storage::TezosAccount;
use crate::context::OriginReadError;
use crate::mir_ctx::{
    HasContractAccount, HasCracChainDepth, HasCrossRuntime, HasDelegatedStorageCost,
    HasOperationGas, HasOriginLookup, HasSourcePublicKey,
};

/// Errors from CRAC-capable operations. The two variants have fundamentally
/// different semantics and must be handled at different levels.
#[derive(Debug)]
pub enum CracError {
    /// Operation-level failure (4xx, bad input, etc.), revert this operation only.
    Operation(TransferError),
    /// The target runtime is broken (5xx), abort the entire block.
    BlockAbort(String),
}

impl std::fmt::Display for CracError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            CracError::Operation(e) => write!(f, "{e}"),
            CracError::BlockAbort(msg) => write!(f, "block abort: {msg}"),
        }
    }
}

impl From<TransferError> for CracError {
    fn from(e: TransferError) -> Self {
        match e {
            // Kernel-internal failures (storage corruption / host I/O /
            // encoding bugs in the storage layer) bypass the
            // CracError::Operation channel and signal a block revert
            // directly, matching the Boundary-2 (gateway HTTP) classifier.
            //
            // The same construction sites are reached from both the
            // regular Tezos pipeline and the cross-runtime gateway path;
            // master's blanket Operation wrap silently downgraded the
            // regular-pipeline outcome to op-level. Routing them here as
            // BlockAbort makes both paths agree, and matches how the EVM
            // execution path lifts the same class of failures into its
            // own outer EVMError channel (revm/src/lib.rs:362+,
            // apply.rs:716-721).
            //
            // KeySpace carries the failed account read or write. Context
            // carries an invalid key, or a deposit receiver of the wrong
            // kind, which no CRAC transfer produces. None of these causes is
            // recoverable user input.
            // A non-existent originated destination is caught upstream by the
            // `dest_account.exists(tez_accounts)` guard in `transfer` and
            // surfaces as the user-level TransferError::ContractDoesNotExist
            // instead, so a missing code here can only come from a
            // kernel-internal cause.
            TransferError::KeySpace(_) | TransferError::Context(_) => {
                CracError::BlockAbort(format!("internal error during transfer: {e}"))
            }
            // Peer-runtime brokenness surfaced via MIR `VIEW
            // staticcall_evm` (alias resolution, dispatch-request build,
            // unclassifiable peer response) — same EVM-runtime breakage
            // would surface as `CracError::BlockAbort` on the gateway-HTTP
            // entrypoint path; the view path must agree.
            TransferError::EnshrinedViewDispatchAbort(_) => {
                CracError::BlockAbort(format!("enshrined view dispatch: {e}"))
            }
            TransferError::AddressRegistryAbort(_) => {
                CracError::BlockAbort(format!("address registry: {e}"))
            }
            TransferError::UnexpectedTokenFailure(_) => {
                CracError::BlockAbort(format!("token module: {e}"))
            }
            _ => CracError::Operation(e),
        }
    }
}

impl From<KeySpaceError<StorageReadErrorKind>> for CracError {
    fn from(e: KeySpaceError<StorageReadErrorKind>) -> Self {
        TransferError::KeySpace(e).into()
    }
}

impl From<KeySpaceError> for CracError {
    fn from(e: KeySpaceError) -> Self {
        TransferError::from(e).into()
    }
}

impl From<KeyError> for CracError {
    fn from(e: KeyError) -> Self {
        TransferError::from(e).into()
    }
}

#[derive(Debug, Clone, Copy, PartialEq)]
pub enum EnshrinedContracts {
    TezosXGateway,
    /// Upgrades the implicit account which calls it to a stateful account.
    Upgrader,
}

// KT18oDJJKXMKhfE1bSuAPGp92pYcwVDiqsPw
const GATEWAY_ADDRESS: [u8; 20] = [
    2, 90, 121, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 1,
];

// KT1UpgradeToStatefuLAccountNow2YZN5k, as on L1.
const UPGRADER_ADDRESS: [u8; 20] = [
    222, 4, 104, 72, 233, 21, 138, 239, 166, 128, 115, 205, 50, 174, 129, 139, 29, 196,
    224, 69,
];

// Should be as transparent/cheap as possible for none-native contract (the
// direct path)
impl EnshrinedContracts {
    /// Returns the 22-byte `AddressHash` binary encoding for this contract:
    /// `[0x01][20-byte KT1 hash][0x00]`.
    pub fn address_hash_bytes(&self) -> [u8; 22] {
        let raw: &[u8; 20] = match self {
            Self::TezosXGateway => &GATEWAY_ADDRESS,
            Self::Upgrader => &UPGRADER_ADDRESS,
        };
        let mut bytes = [0u8; 22];
        bytes[0] = 0x01;
        bytes[1..21].copy_from_slice(raw);
        // bytes[21] stays 0x00
        bytes
    }
}

pub fn from_kt1(kt1: &ContractKt1Hash) -> Option<EnshrinedContracts> {
    let bytes = kt1.to_bytes().ok()?;
    if bytes.as_slice() == GATEWAY_ADDRESS {
        Some(EnshrinedContracts::TezosXGateway)
    } else if bytes.as_slice() == UPGRADER_ADDRESS {
        Some(EnshrinedContracts::Upgrader)
    } else {
        None
    }
}

pub fn is_enshrined(kt1: &ContractKt1Hash) -> bool {
    from_kt1(kt1).is_some()
}

/// Whether `kt1` is an enshrined contract behind a disabled feature flag:
/// it does not exist then.
pub(crate) fn is_disabled(
    kt1: &ContractKt1Hash,
    stateful_accounts_enabled: bool,
) -> bool {
    match from_kt1(kt1) {
        Some(EnshrinedContracts::Upgrader) => !stateful_accounts_enabled,
        Some(EnshrinedContracts::TezosXGateway) | None => false,
    }
}

/// Destructure an owned [`TypedValue`] by moving its payload(s) out.
///
/// [`TypedValue`] implements an iterative `Drop` (see `mir::ast`), so its
/// payloads can no longer be moved out by pattern match (`E0509`). This binds
/// the scrutinee to a temporary, matches it by `&mut`, and moves the payload(s)
/// out with [`std::mem::take`], leaving the cheap `Default` placeholder behind
/// for the temporary's drop. On a variant mismatch it evaluates `$err`, which
/// is an early `return Err(..)` at every call site.
macro_rules! take_payload {
    ($scrut:expr, $($variant:ident)::+ ( $($field:ident),+ ), $err:expr $(,)?) => {{
        let mut tv = $scrut;
        let $($variant)::+($($field),+) = &mut tv else { $err };
        ($(::std::mem::take($field)),+)
    }};
}

/// Typecheck a Micheline value against the expected type for the given
/// enshrined contract entrypoint. Returns the typed value, or an error
/// if the entrypoint is unknown or the value doesn't match the type.
fn typecheck_entrypoint_value<'a>(
    contract: EnshrinedContracts,
    entrypoint: &Entrypoint,
    value: &Micheline<'a>,
    ctx: &mut impl CtxTrait<'a>,
) -> Result<TypedValue<'a>, TransferError> {
    let entrypoints = get_enshrined_contract_entrypoint(contract).ok_or_else(|| {
        TransferError::GatewayError("Failed to build entrypoint map".into())
    })?;
    let Some(ty) = entrypoints.get(entrypoint) else {
        return Err(match contract {
            EnshrinedContracts::TezosXGateway => {
                TransferError::GatewayError(format!("Unknown entrypoint: {entrypoint}"))
            }
            EnshrinedContracts::Upgrader => TransferError::Upgrader(
                UpgraderError::NoSuchEntrypoint(entrypoint.clone()),
            ),
        });
    };
    // Enshrined-contract parameters are externally supplied, so forged
    // lazy-storage ids must be rejected.
    typecheck_value(value, ctx, ty, AllowForgedLazyStorageId::No).map_err(|e| {
        match contract {
            EnshrinedContracts::TezosXGateway => {
                TransferError::GatewayError(format!("Invalid parameters: {e}"))
            }
            EnshrinedContracts::Upgrader if e.is_out_of_gas() => {
                TransferError::OutOfGas(OutOfGas)
            }
            EnshrinedContracts::Upgrader => {
                TransferError::Upgrader(UpgraderError::BadContractParameter(
                    Contract::Originated(ContractKt1Hash::from(UPGRADER_ADDRESS)),
                ))
            }
        }
    })
}

pub(crate) fn execute_enshrined_contract<'a, 'host, Host>(
    contract: EnshrinedContracts,
    entrypoint: &Entrypoint,
    value: Micheline<'a>,
    ctx: &mut (impl CtxTrait<'a>
              + HasContractAccount
              + HasOperationGas
              + HasSourcePublicKey
              + HasOriginLookup
              + HasCrossRuntime<'host, Host>
              + HasCracChainDepth
              + HasDelegatedStorageCost),
) -> Result<Vec<OperationInfo<'a>>, CracError>
where
    Host: KeySpaceLoader + 'host,
{
    let typed = typecheck_entrypoint_value(contract, entrypoint, &value, ctx)?;
    match contract {
        EnshrinedContracts::TezosXGateway => {
            if entrypoint.as_str() == Some("call_evm") {
                charge_gateway_base_cost(ctx)?;
                let (dest, method_sig, abi_params, callback) =
                    extract_call_params(typed)?;
                // Per-byte surcharge: calldata (selector+params) going
                // out; response body is charged after it's returned.
                charge_gateway_payload(ctx, 4 + abi_params.len())?;
                ctx.operation_gas()
                    .cast_and_consume_milligas(SELECTOR_COMPUTATION_MILLIGAS)
                    .map_err(TransferError::OutOfGas)?;
                let selector = compute_selector(&method_sig);
                let mut calldata = Vec::with_capacity(4 + abi_params.len());
                calldata.extend_from_slice(&selector);
                calldata.extend_from_slice(&abi_params);
                let request = build_ethereum_request(&dest, &calldata)?;
                let response_body = dispatch_crac_call(ctx, request)?;
                charge_gateway_payload(ctx, response_body.len())?;
                dispatch_callback(ctx, callback, response_body).map_err(Into::into)
            } else if entrypoint.as_str() == Some("call") {
                charge_gateway_base_cost(ctx)?;
                let (request, callback) = extract_http_call_request(typed)?;
                // Per-byte surcharge: outgoing HTTP body.
                charge_gateway_payload(ctx, request.body().len())?;
                let num_user_headers = request.headers().len() as u64;
                ctx.operation_gas()
                    .cast_and_consume_milligas(
                        num_user_headers * HEADER_VALIDATION_PER_HEADER_MILLIGAS,
                    )
                    .map_err(TransferError::OutOfGas)?;
                let body = dispatch_crac_call(ctx, request)?;
                charge_gateway_payload(ctx, body.len())?;
                dispatch_callback(ctx, callback, body).map_err(Into::into)
            } else if entrypoint.as_str() == Some("collect_result") {
                // %collect_result lets a Michelson adapter deposit a
                // result payload on the current dispatch slot so the
                // kernel can later surface it as the HTTP response body
                // to the EVM gateway, giving EVM callers a synchronous
                // return value.  Unlike the other gateway entrypoints
                // it does not trigger an HTTP round-trip, so
                // `charge_gateway_base_cost` does not apply.
                //
                // Reject any non-zero amount. %collect_result is not a
                // CRAC and has no recipient: allowing tez through it
                // would create a hidden fund side-channel and break EVM
                // sub-call semantics, where the return path carries
                // only bytes. Adapters that need to refund tez must do
                // so via an explicit CRAC (%call / %call_evm).
                if ctx.amount() != 0 {
                    return Err(TransferError::GatewayError(
                        "collect_result: amount must be 0".into(),
                    )
                    .into());
                }
                let payload = take_payload!(
                    typed,
                    TypedValue::Bytes(payload),
                    return Err(TransferError::GatewayError(
                        "Expected bytes for collect_result entrypoint".into(),
                    )
                    .into())
                );
                // Pre-charge store + result surfacing + forward. Result
                // surfacing and forward happen after `TezlinkOperationGas`
                // has already reported its consumption, so they must be
                // paid here at deposit time.
                ctx.operation_gas()
                    .cast_and_consume_milligas(collect_result_size_cost(payload.len()))
                    .map_err(TransferError::OutOfGas)?;
                // Only the dispatch slot's owner — the contract whose
                // code this `serve` invocation is running — may write
                // the slot. A native callee reached from the owner's
                // own execution presents a different `SENDER` here, and
                // its `%collect_result` is rejected, reverting the whole
                // operation. Silently continuing would let the operation
                // apply an effect it was never meant to have — a callee's
                // bytes surfaced as the caller's result, or a griefed
                // deposit; reverting on anything suspicious is clearer
                // and safer than papering over it.
                //
                // A missing slot altogether (called outside `serve`)
                // is a distinct, unreachable-in-production kernel
                // invariant violation and is left to surface through
                // `set_dispatch_result`'s `NoSlot` error below, same
                // as before this check existed.
                let sender = ctx.sender();
                let mut sender_bytes = Vec::new();
                sender.to_bytes(&mut sender_bytes);
                if ctx.journal().michelson.has_dispatch_slot()
                    && ctx.journal().michelson.dispatch_slot_owner()
                        != Some(sender_bytes.as_slice())
                {
                    return Err(TransferError::GatewayError(
                        "collect_result: sender is not the dispatch slot owner".into(),
                    )
                    .into());
                }
                ctx.journal()
                    .michelson
                    .set_dispatch_result(payload)
                    .map_err(|e| {
                        TransferError::GatewayError(format!("collect_result: {e}"))
                    })?;
                Ok(vec![])
            } else if entrypoint.as_str() == Some("materialize_alias") {
                materialize_alias(ctx, typed).map_err(Into::into)
            } else {
                Err(TransferError::GatewayError(format!(
                    "Unknown entrypoint: {entrypoint}"
                ))
                .into())
            }
        }
        // `%upgrade` is its only entrypoint: the typecheck refused the others.
        EnshrinedContracts::Upgrader => {
            upgrade(ctx).map_err(|e| TransferError::Upgrader(e).into())
        }
    }
}

/// `%upgrade`: checks that the implicit account which calls the upgrader
/// calls it directly, without tez.
fn upgrade<'a>(
    ctx: &mut impl CtxTrait<'a>,
) -> Result<Vec<OperationInfo<'a>>, UpgraderError> {
    let amount = ctx.amount();
    if amount != 0 {
        return Err(UpgraderError::NonZeroAmount { amount });
    }
    let source = ctx.source();
    let sender = ctx.sender();
    // This refuses every NAC too: its source is the null account, never its
    // sender.
    if sender != AddressHash::Implicit(source.clone()) {
        return Err(UpgraderError::NotDirectCall { sender, source });
    }
    // TODO: https://linear.app/tezos/issue/ENG-790
    // Install the keyring of the account and its rescue key.
    Err(UpgraderError::NotImplemented)
}

// ── Gateway gas constants (milligas) ─────────────────────────────────

/// Fixed overhead for all gateway entrypoints (value extraction, HTTP
/// construction, header injection, gas conversion, response parsing).
/// Micheline typechecking is metered separately by the MIR typechecker.
const TEZOSX_GATEWAY_BASE_COST_MILLIGAS: Milligas = Milligas::new(100_000);

/// Per 32-byte-word surcharge on the flat base cost, charged at
/// Tezos-as-caller gateway entrypoints (`%call`, `%call_evm`, ...) for the
/// boundary work performed when bytes cross the CRAC: outgoing-body
/// marshalling and incoming-response ingest (`Vec::to_vec`, header-map
/// allocation, callback/selector assembly, ...).
///
/// Tezos milligas mirror of the EVM-side `RUNTIME_GATEWAY_PER_WORD_COST`,
/// converted via `EVM_GAS_TO_MILLIGAS`. Charged over `ceil(bytes / 32)`
/// words ([`charge_gateway_payload`]) exactly like the EVM precompile, so
/// the same payload costs the same on either side of the CRAC.
pub(crate) const TEZOSX_GATEWAY_PER_WORD_MILLIGAS: Milligas = Milligas::new(
    tezosx_constants::RUNTIME_GATEWAY_PER_WORD_COST
        * tezosx_constants::EVM_GAS_TO_MILLIGAS,
);

/// Per-byte gas charged on attacker-controlled bytes that are persisted
/// verbatim into the failed CRAC receipt (BSON sink) — the rendered
/// `FAILWITH` payload, internal-op error bodies, and 4xx response bodies.
///
/// This is a Tezos-specific **DoS bound**, deliberately *not* the EVM-parity
/// gateway crossing rate ([`TEZOSX_GATEWAY_PER_WORD_MILLIGAS`]). It is the
/// meter that forces an oversized persisted body to `OutOfGas` (so the
/// receipt falls back to a small bounded message) under a tight user gas
/// budget — see `test_crac_failwith_receipt_is_gas_bounded`. Lowering it to
/// the ~per-word crossing rate would let a large payload persist ~145× more
/// cheaply, weakening that bound, so it is kept at the original per-byte rate
/// and charged per byte (not per word) to bound every persisted byte.
///
/// TODO(L2-1165): replace with a benchmarked value.
pub(crate) const PERSISTED_ERROR_PER_BYTE_MILLIGAS: Milligas = Milligas::new(300);

/// Surcharge when amount > 0 (balance reset after value transfer).
/// Tezos milligas mirror of the EVM-side `VALUE_TRANSFER_SURCHARGE`
/// (an SSTORE non-zero→zero) converted via `EVM_GAS_TO_MILLIGAS`.
const VALUE_TRANSFER_SURCHARGE_MILLIGAS: Milligas = Milligas::new(
    tezosx_constants::VALUE_TRANSFER_SURCHARGE * tezosx_constants::EVM_GAS_TO_MILLIGAS,
);

/// Per user-supplied header validation in %call: byte-level prefix
/// check against forbidden X-Tezos-* headers plus the subsequent
/// `HeaderMap` insertion (hash + bucket insert + potential rehash).
const HEADER_VALIDATION_PER_HEADER_MILLIGAS: Milligas = Milligas::new(10_000);

/// Keccak256 selector computation in %call_evm.
const SELECTOR_COMPUTATION_MILLIGAS: Milligas = Milligas::new(2_000);

/// Callback TRANSFER_TOKENS dispatch (~100 Micheline Bytes assembly
/// + ~120 operation allocation).
const CALLBACK_DISPATCH_MILLIGAS: Milligas = Milligas::new(220);

/// Size-independent portion of the %collect_result triptych:
/// - `100` mgas — frame-slot store
/// - `260` mgas — result surfacing
/// - `100` mgas — HTTP response-body forward
///
/// Pre-charged at deposit time because result surfacing and forward
/// happen after `TezlinkOperationGas` has already reported its
/// consumption, so they would otherwise ride for free.
const COLLECT_RESULT_SIZE_BASE_MILLIGAS: u64 = 460;

/// Full size-dependent cost of the %collect_result deposit triptych —
/// store into frame slot + result surfacing + forward into HTTP
/// response body: `(100 + size/2) + (260 + size/2) + (100 + size/2)
/// = 460 + 1.5 * size`.
///
/// The third term (response-body forward) is a conservative
/// over-count — the real forward is a `Vec<u8>` move into
/// `Response::builder().body(...)`, not a copy. Kept in as margin
/// until a bench pass validates the constants.
///
/// TODO(L2-1224): replace the three components with benchmarked
/// values from `octez-snoop`. The current split is a back-of-envelope
/// model and may overcharge by a wide factor if the journal-frame
/// path is closer to a memcpy than to a durable write.
fn collect_result_size_cost(payload_len: usize) -> Milligas {
    Milligas::new(
        COLLECT_RESULT_SIZE_BASE_MILLIGAS + ((payload_len as u64).saturating_mul(3) >> 1),
    )
}

/// Charge the fixed per-call overhead for gateway entrypoints that
/// cross into another runtime (HTTP request construction, header
/// injection, response parsing).
///
/// Not charged on the synthetic read-only views (`originOf`,
/// `resolveAddress`): they do no HTTP round-trip and no header injection,
/// and the MIR typechecker already meters input validation on the view's
/// parameter type — that's the work the EVM precompile's
/// `ORIGIN_OF_BASE_COST` / `RESOLVE_ADDRESS_BASE_COST` prices on the EVM
/// side (ABI selector matching + decode). Charging a flat constant on
/// the Michelson side would double-count it.
pub(crate) fn charge_gateway_base_cost(
    ctx: &mut impl HasOperationGas,
) -> Result<(), TransferError> {
    ctx.operation_gas()
        .cast_and_consume_milligas(TEZOSX_GATEWAY_BASE_COST_MILLIGAS)
        .map_err(TransferError::OutOfGas)
}

/// Charge `TEZOSX_GATEWAY_PER_WORD_MILLIGAS * ceil(bytes / 32)` for a chunk
/// of gateway payload (outgoing body or response body). Complements the
/// flat `charge_gateway_base_cost` with a size-proportional component, and
/// mirrors the EVM precompile's per-word `charge_payload` exactly so the
/// same payload costs the same on either side of the CRAC.
pub(crate) fn charge_gateway_payload(
    ctx: &mut impl HasOperationGas,
    bytes: usize,
) -> Result<(), TransferError> {
    charge_gateway_payload_gas(ctx.operation_gas(), bytes)
}

/// [`charge_gateway_payload`] against a raw [`TezlinkOperationGas`], for
/// call sites that hold the gas accumulator directly rather than through a
/// [`HasOperationGas`] context (e.g. [`classify_and_charge_crac_response`]).
fn charge_gateway_payload_gas(
    operation_gas: &mut crate::gas::TezlinkOperationGas,
    bytes: usize,
) -> Result<(), TransferError> {
    let words = (bytes as u64).div_ceil(32);
    let cost = TEZOSX_GATEWAY_PER_WORD_MILLIGAS * words;
    if cost.is_zero() {
        return Ok(());
    }
    operation_gas
        .cast_and_consume_milligas(cost)
        .map_err(TransferError::OutOfGas)
}

/// Charge the persisted-error DoS bound ([`PERSISTED_ERROR_PER_BYTE_MILLIGAS`]
/// per byte) over `bytes` of attacker-controlled content that will be rendered
/// verbatim into the failed CRAC receipt. Distinct from
/// [`charge_gateway_payload`]: this is a size bound on persisted metadata, not
/// the EVM-parity cost of a payload crossing.
fn charge_persisted_bytes(
    operation_gas: &mut crate::gas::TezlinkOperationGas,
    bytes: usize,
) -> Result<(), TransferError> {
    let cost = PERSISTED_ERROR_PER_BYTE_MILLIGAS * bytes as u64;
    if cost.is_zero() {
        return Ok(());
    }
    operation_gas
        .cast_and_consume_milligas(cost)
        .map_err(TransferError::OutOfGas)
}

/// Meter the persisted form of a [`TransferError`] against the operation gas
/// budget and return a [`CracError`] suitable for building a failed CRAC
/// receipt.
///
/// The error is persisted **once** in the receipt `build_failed_crac_receipt`
/// produces, on the synthetic alias(E_1)→target failed-transfer internal op
/// so indexers see the attempted call.  The top-level operation result carries
/// an empty error vector (`status: failed`, no payload).
///
/// The persisted copy is the encoding of
/// `ApplyOperationError::Transfer(error)`, whose size is
/// [`TransferError::persisted_len`].  This helper charges
/// [`PERSISTED_ERROR_PER_BYTE_MILLIGAS`] per persisted byte — the dedicated
/// persisted-error DoS rate, *not* the EVM-parity gateway crossing rate — so
/// the gas bound tracks the size actually persisted.
///
/// ## Security: this is the operative DoS bound on the persisted body
///
/// Under a tight user gas budget this charge is what forces an oversized
/// persisted body to `OutOfGas` — the failure path then replaces it with the
/// small `OutOfGas` message below, so a large attacker-controlled `FAILWITH`
/// payload cannot leak verbatim into the receipt
/// (`test_crac_failwith_receipt_is_gas_bounded`). It is therefore kept at the
/// per-byte rate rather than the ~145× cheaper EVM per-word crossing rate;
/// the two were the same constant before L2-1726 and are now deliberately
/// decoupled. The rendering of a deep or structurally-shared `FAILWITH`
/// payload is a separate concern: `FAILWITH` unparses and encodes it to
/// binary Micheline under gas, and its error text is bounded.
///
/// On success the **original** error is returned wrapped in
/// [`CracError::Operation`] so the receipt body is unchanged.  On gas
/// exhaustion the error is replaced with
/// [`TransferError::OutOfGas`] — the failed CRAC receipt is still
/// produced (small), preserving the invariant that a failed CRAC receipt is
/// always produced with a bounded body.
pub(crate) fn charge_persisted_error(
    operation_gas: &mut crate::gas::TezlinkOperationGas,
    error: TransferError,
) -> CracError {
    // The failed CRAC receipt persists this error once, on the synthetic
    // alias(E_1)→target failed-transfer entry.
    match charge_persisted_bytes(operation_gas, error.persisted_len()) {
        Ok(()) => CracError::Operation(error),
        Err(_oog) => CracError::Operation(TransferError::OutOfGas(mir::gas::OutOfGas)),
    }
}

/// Meter the persisted error bodies in `internal_receipts` that will land in
/// the failed CRAC receipt BSON sink, charging the persisted-error per-byte
/// rate over the encoded `ApplyOperationError` bodies of each
/// `ContentResult::Failed` entry ([`ApplyOperationError::persisted_len`]).
///
/// This closes the bypass by which an attacker-controlled internal-op
/// FAILWITH payload routes unmetered into the persisted receipt.
///
/// On gas exhaustion the oversized `Failed` body is replaced with
/// `Failed(ApplyOperationError::OutOfGas(...).into())` so the internal-op
/// entry survives with a bounded body, and the failed CRAC receipt is still
/// produced (the internal-op entry is always preserved even on OOG).
/// `Applied`, `Skipped`, and `BackTracked` entries are left untouched.
pub(crate) fn charge_internal_receipt_bodies(
    operation_gas: &mut crate::gas::TezlinkOperationGas,
    receipts: &mut [InternalOperationSum],
) {
    macro_rules! meter_failed {
        ($r:expr) => {
            if let ContentResult::Failed(ref errors) = $r.result {
                let len: usize = errors.errors.iter().map(|e| e.persisted_len()).sum();
                if charge_persisted_bytes(operation_gas, len).is_err() {
                    $r.result = ContentResult::Failed(
                        ApplyOperationError::OutOfGas(mir::gas::OutOfGas).into(),
                    );
                }
            }
        };
    }
    for receipt in receipts.iter_mut() {
        match receipt {
            InternalOperationSum::Transfer(r) => meter_failed!(r),
            InternalOperationSum::Origination(r) => meter_failed!(r),
            InternalOperationSum::Event(r) => meter_failed!(r),
        }
    }
}

/// If `destination` is `Some`, deduct gas and return a `TRANSFER_TOKENS`
/// operation that sends `response_body` as `bytes` to the callback contract.
/// If `None`, return an empty operation list (no callback requested).
fn dispatch_callback<'a>(
    ctx: &mut (impl CtxTrait<'a> + HasOperationGas),
    destination: Option<Address>,
    response_body: Vec<u8>,
) -> Result<Vec<OperationInfo<'a>>, TransferError> {
    let Some(destination) = destination else {
        return Ok(vec![]);
    };
    ctx.operation_gas()
        .cast_and_consume_milligas(CALLBACK_DISPATCH_MILLIGAS)
        .map_err(TransferError::OutOfGas)?;
    // The callback is an internal operation like any other: allocate its
    // counter through the same per-block cap check.
    let counter = mir::interpreter::fresh_operation_counter(ctx).map_err(|e| {
        TransferError::from(mir::interpreter::ContractInterpretError::InterpretError(e))
    })?;
    Ok(vec![OperationInfo {
        operation: Operation::TransferTokens(TransferTokens {
            param: RcTypedValue::new(TypedValue::Bytes(response_body)),
            destination_address: destination,
            // The callback only delivers the response body.
            // Any value transfers from the EVM side happen as
            // separate operations mediated by the EVM alias
            // and the EVM gateway.
            amount: 0,
        }),
        counter,
    }])
}

/// Extract an `Option<Address>` from a typechecked `option (contract bytes)` value.
fn extract_callback(
    typed: TypedValue<'_>,
    entrypoint_name: &str,
) -> Result<Option<Address>, TransferError> {
    let mut typed = typed;
    match &mut typed {
        TypedValue::Option(Some(rc)) => {
            let rc = std::mem::take(rc);
            let addr = take_payload!(
                rc.unwrap_or_clone(),
                TypedValue::Contract(addr),
                return Err(TransferError::GatewayError(format!(
                    "{entrypoint_name}: expected contract in callback option"
                )))
            );
            Ok(Some(addr))
        }
        TypedValue::Option(None) => Ok(None),
        _ => Err(TransferError::GatewayError(format!(
            "{entrypoint_name}: expected option for callback"
        ))),
    }
}

/// Tag used by the synthetic CRAC begin event built in
/// `tezosx-tezos-runtime/src/lib.rs::build_(failed_)crac_receipt`.
/// Imported by the receipt builder so both producer and consumer
/// agree on the tag.
pub const SYNTHETIC_CRAC_EVENT_TAG: &str = "cross_runtime_call";

/// Tag used by the synthetic CRAC end event built in
/// `tezosx-tezos-runtime/src/lib.rs::build_(failed_)crac_receipt`.
/// Imported by the receipt builder so both producer and consumer
/// agree on the tag.
pub const SYNTHETIC_CRAC_END_EVENT_TAG: &str = "cross_runtime_call_end";

/// Returns the tag string of a synthetic CRAC frame marker, or `None` if
/// `iop` is not one.
///
/// Returns `Some(SYNTHETIC_CRAC_EVENT_TAG)` for begin markers and
/// `Some(SYNTHETIC_CRAC_END_EVENT_TAG)` for end markers; `None` for
/// everything else.
///
/// User-issued Michelson `EMIT` ops also reify as
/// `InternalOperationSum::Event`, but the kernel stamps the synthetic
/// markers with the null implicit sender (`crate::NULL_PKH`) — user EMITs
/// always carry the executing contract's originated (KT1) sender via
/// `sender_account.contract()`.  A Michelson contract cannot impersonate
/// the null implicit sender.
///
/// The null sender alone is NOT sufficient: bridge deposit events also
/// carry the null sender with tag `"deposit"`, so the tag conjunction is
/// load-bearing — deposit-style null-sender events return `None` because
/// of the tag conjunct.
pub fn synthetic_crac_marker_tag(iop: &InternalOperationSum) -> Option<&str> {
    use tezos_protocol::contract::Contract;
    match iop {
        InternalOperationSum::Event(e) => {
            let sender_is_null = matches!(
                &e.sender,
                Contract::Implicit(pkh) if pkh.to_b58check() == crate::NULL_PKH
            );
            if !sender_is_null {
                return None;
            }
            e.content.tag.as_ref().and_then(|t| match t.as_str() {
                Some(SYNTHETIC_CRAC_EVENT_TAG) => Some(SYNTHETIC_CRAC_EVENT_TAG),
                Some(SYNTHETIC_CRAC_END_EVENT_TAG) => Some(SYNTHETIC_CRAC_END_EVENT_TAG),
                _ => None,
            })
        }
        _ => None,
    }
}

/// Drain re-entrant CRAC receipts that accumulated since the per-list
/// watermarks and splice their internal ops into the caller's flat list.
///
/// After each internal operation that may have triggered a cross-runtime
/// call (e.g. a gateway call that re-entered Michelson), this function
/// drains the CRAC receipts that were pushed since the watermarks —
/// across all three lists (pending, failed, backtracked) — and returns
/// all their internal operation results in execution order, preserving
/// DFS order for nested frames.
///
/// Draining all three lists matters because a re-entrant inner CRAC
/// can land in any of them depending on its outcome and the EVM frame
/// catch behavior:
///   - Applied inner: pushed to `pending_crac_receipts`.
///   - Failed inner caught by an upstream EVM frame: pushed to
///     `failed_crac_receipts`, must still nest under its outer parent
///     in the receipt rather than reach the top-level merge with a
///     smaller seq than the outer (would invert DFS order).
///   - Applied inner whose enclosing EVM frame later reverted but was
///     caught above: migrated to `backtracked_crac_receipts` by
///     `revert_frame`; same nesting requirement.
///
/// Receipts are sorted by their shared sequence number before splicing
/// so cross-list interleavings of inner CRACs at the same depth come
/// out in execution order.
///
/// Frame markers (begin/end events) are preserved: each inner frame
/// is self-bracketed so indexers can identify nested frames without
/// any special treatment at the drain site.  User-issued `EMIT` ops
/// were always preserved and continue to be.
pub(crate) fn drain_reentrant_crac_ops(
    journal: &mut TezosXJournal,
    pending_watermark: usize,
    failed_watermark: usize,
    backtracked_watermark: usize,
) -> Vec<InternalOperationSum> {
    use tezos_tezlink::operation_result::{OperationDataAndMetadata, OperationResultSum};
    let mut receipts: Vec<(u64, AppliedOperation)> = Vec::new();
    // Clamp: a watermark outlives its list once the EVM frame stack is
    // unbalanced (`run_transaction` leaks a checkpoint, !22693), and draining
    // past the end traps the kernel.
    let michelson = &mut journal.michelson;
    let len = michelson.pending_crac_receipts.len();
    receipts.extend(
        michelson
            .pending_crac_receipts
            .drain(pending_watermark.min(len)..),
    );
    let len = michelson.failed_crac_receipts.len();
    receipts.extend(
        michelson
            .failed_crac_receipts
            .drain(failed_watermark.min(len)..),
    );
    let len = michelson.backtracked_crac_receipts.len();
    receipts.extend(
        michelson
            .backtracked_crac_receipts
            .drain(backtracked_watermark.min(len)..),
    );
    receipts.sort_by_key(|(seq, _)| *seq);

    let mut ops = Vec::new();
    for (_, receipt) in receipts {
        let OperationDataAndMetadata::OperationWithMetadata(batch) =
            receipt.op_and_receipt;
        for op in batch.operations {
            if let OperationResultSum::Transfer(result) = op.receipt {
                ops.extend(result.internal_operation_results);
            }
        }
    }
    ops
}

/// Longest parameter `%materialize_alias` accepts, in bytes. The longest
/// valid one, an uncompressed EVM public key in hexadecimal with its `0x04`
/// prefix, takes 132 bytes.
const MATERIALIZE_ALIAS_MAX_PARAMETER_LEN: usize = 256;

/// Tag of the event `%materialize_alias` emits when it creates an alias.
pub const ALIAS_MATERIALIZED_EVENT_TAG: &str = "alias_materialized";

/// `%materialize_alias`: materialize the Michelson alias of `native_address`,
/// an account native to `native_runtime` (the runtime host name, e.g.
/// "ethereum"), as described in RFC-26049.
///
/// The address must be provably native, so that the alias of an alias is
/// never materialized. `native_public_key` is the account's public key in its
/// runtime's format; when given, it is verified against the address.
///
/// Idempotent: an existing alias is left untouched. A new one is announced by
/// an `%alias_materialized` event holding
/// `(native_runtime, (native_address, alias))`.
fn materialize_alias<'a, 'host, Host>(
    ctx: &mut (impl CtxTrait<'a>
              + HasOperationGas
              + HasCrossRuntime<'host, Host>
              + HasDelegatedStorageCost),
    typed: TypedValue<'a>,
) -> Result<Vec<OperationInfo<'a>>, TransferError>
where
    Host: KeySpaceLoader + 'host,
{
    let to_transfer_error = |e: TezosXRuntimeError| match e {
        TezosXRuntimeError::OutOfGas => TransferError::OutOfGas(OutOfGas),
        e => TransferError::GatewayError(format!("materialize_alias: {e}")),
    };
    // Nothing receives the tez: it would be lost.
    if ctx.amount() != 0 {
        return Err(TransferError::GatewayError(
            "materialize_alias: amount must be 0".into(),
        ));
    }
    let (native_runtime, native_address, native_public_key) =
        extract_materialize_alias_params(typed)?;
    // No per-word payload cost: the parameters are a runtime name, an address
    // and a public key, whose valid values are short, and longer ones are
    // rejected before any work on them.
    charge_gateway_base_cost(ctx)?;
    if [
        native_runtime.len(),
        native_address.len(),
        native_public_key.as_ref().map_or(0, String::len),
    ]
    .into_iter()
    .any(|len| len > MATERIALIZE_ALIAS_MAX_PARAMETER_LEN)
    {
        return Err(TransferError::GatewayError(
            "materialize_alias: parameter too long".into(),
        ));
    }

    let runtime = RuntimeId::from_host(&native_runtime).ok_or_else(|| {
        TransferError::GatewayError("materialize_alias: unknown native runtime".into())
    })?;
    // A Michelson account has no Michelson alias.
    if runtime == RuntimeId::Tezos {
        return Err(TransferError::GatewayError(ERR_SAME_RUNTIME_NAC.into()));
    }
    let native_address = canonicalize_native_address(runtime, &native_address);

    // Refuse to materialize the alias of an alias. What the check consumed is
    // charged even when it fails.
    with_milligas_budget(ctx, |ctx, budget| {
        let (rk, _, registry) = ctx.cross_runtime_split();
        registry.check_is_native_address(
            rk,
            runtime,
            &native_address,
            native_public_key.as_deref(),
            budget,
        )
    })?
    .map_err(to_transfer_error)?;

    // Without a public key, the alias stores empty bytes.
    let native_public_key = match native_public_key {
        Some(public_key) => {
            let (_, _, registry) = ctx.cross_runtime_split();
            registry
                .public_key_from_string(&public_key, runtime)
                .map_err(to_transfer_error)?
        }
        None => Vec::new(),
    };

    let context = cross_runtime_ctx_from_ctx(ctx)?;
    // The lookup and the materialization are charged even when they fail.
    let materialized = with_milligas_budget(ctx, |ctx, budget| {
        budget.consume(ALIAS_LOOKUP_COST)?;
        let (rk, journal, registry) = ctx.cross_runtime_split();
        let alias = registry.compute_alias(&AliasInfo {
            runtime: RuntimeId::Tezos,
            native_address: native_address.clone(),
        })?;
        if registry.alias_exists(rk, journal, RuntimeId::Tezos, &alias)? {
            return Ok(None);
        }
        // The alias is materialized under a world-state snapshot, which no
        // EVM frame releases here.
        let savepoints = journal.michelson.savepoint_count();
        let resolution = registry.ensure_alias(
            rk,
            journal,
            AliasInfo {
                runtime,
                native_address: native_address.clone(),
            },
            Some(&native_public_key),
            RuntimeId::Tezos,
            context,
            *budget,
        );
        // Released on success; on failure, the state is restored from them,
        // without relying on a rollback of the enclosing operation.
        if resolution.is_ok() {
            journal
                .michelson
                .release_savepoints_from(rk, savepoints)
                .map_err(|e| TezosXRuntimeError::Snapshot(e.to_string()))?;
        } else {
            journal
                .michelson
                .revert_savepoints_from(rk, savepoints)
                .map_err(|e| TezosXRuntimeError::Snapshot(e.to_string()))?;
        }
        let (alias, resolution) = match resolution {
            Ok(resolution) => resolution,
            // Running out of gas means the creation used the whole budget.
            Err(TezosXRuntimeError::OutOfGas) => {
                budget.consume(*budget)?;
                return Err(TezosXRuntimeError::OutOfGas);
            }
            Err(e) => return Err(e),
        };
        budget.consume(*budget - resolution.gas_remaining)?;
        Ok(Some((alias, resolution.delegated_storage_cost)))
    })?
    .map_err(to_transfer_error)?;
    let Some((alias, delegated_storage_cost)) = materialized else {
        return Ok(vec![]);
    };
    if let Some(v) = delegated_storage_cost {
        ctx.add_delegated_storage_cost(v)
            .map_err(|e| TransferError::StorageFeesConversion(e.to_string()))?;
    }

    let kt1 = ContractKt1Hash::from_base58_check(&alias).map_err(|e| {
        TransferError::GatewayError(format!(
            "materialize_alias: invalid alias {alias}: {e}"
        ))
    })?;
    let value = TypedValue::new_pair(
        TypedValue::String(native_runtime),
        TypedValue::new_pair(
            TypedValue::String(native_address),
            TypedValue::Address(Address {
                hash: AddressHash::Kt1(kt1),
                entrypoint: Entrypoint::default(),
            }),
        ),
    );
    let counter = ctx.operation_counter();
    Ok(vec![OperationInfo {
        operation: Operation::Emit(Emit {
            tag: Some(FieldAnnotation::from_str_unchecked(
                ALIAS_MATERIALIZED_EVENT_TAG,
            )),
            value: RcTypedValue::new(value),
            arg_ty: Or::Left(Type::new_pair(
                Type::String,
                Type::new_pair(Type::String, Type::Address),
            )),
        }),
        counter,
    }])
}

/// Run `f` with a cross-runtime [`Gas`] budget holding the operation's
/// remaining milligas, then charge the operation for what `f` consumed from
/// it. Counterpart of the EVM gateway's `with_revm_gas_budget`.
///
/// The charge happens whatever `f` returns, so the work done before a failure
/// is still paid for: `f`'s result, error included, is returned for the caller
/// to handle.
fn with_milligas_budget<C: HasOperationGas, T>(
    ctx: &mut C,
    f: impl FnOnce(&mut C, &mut Gas) -> T,
) -> Result<T, TransferError> {
    let budget = Gas::new(
        ctx.operation_gas()
            .remaining
            .milligas()
            .ok_or(TransferError::OutOfGas(OutOfGas))?
            .into(),
        RuntimeId::Tezos,
    );
    let mut remaining = budget;
    let result = f(ctx, &mut remaining);
    ctx.operation_gas()
        .cast_and_consume_milligas(budget - remaining)
        .map_err(TransferError::OutOfGas)?;
    Ok(result)
}

/// Extract (native_runtime, native_address, native_public_key) from a typed
/// Pair(String, Pair(String, Option(String))) value.
fn extract_materialize_alias_params(
    typed: TypedValue<'_>,
) -> Result<(String, String, Option<String>), TransferError> {
    let malformed = || {
        TransferError::GatewayError(
            "materialize_alias: expected pair (native_runtime, (native_address, native_public_key))"
                .into(),
        )
    };
    let (runtime, rest) = take_payload!(
        typed,
        TypedValue::Pair(runtime, rest),
        return Err(malformed())
    );
    let runtime = take_payload!(
        runtime.unwrap_or_clone(),
        TypedValue::String(runtime),
        return Err(malformed())
    );
    let (address, public_key) = take_payload!(
        rest.unwrap_or_clone(),
        TypedValue::Pair(address, public_key),
        return Err(malformed())
    );
    let address = take_payload!(
        address.unwrap_or_clone(),
        TypedValue::String(address),
        return Err(malformed())
    );
    let mut public_key = public_key.unwrap_or_clone();
    let public_key = match &mut public_key {
        TypedValue::Option(None) => None,
        TypedValue::Option(Some(rc)) => Some(take_payload!(
            std::mem::take(rc).unwrap_or_clone(),
            TypedValue::String(public_key),
            return Err(malformed())
        )),
        _ => return Err(malformed()),
    };
    Ok((runtime, address, public_key))
}

/// Extract (destination, method_signature, abi_parameters, callback) from a typed
/// Pair(String, Pair(String, Pair(Bytes, Option(Contract(Bytes))))) value.
fn extract_call_params(
    typed: TypedValue<'_>,
) -> Result<(String, String, Vec<u8>, Option<Address>), TransferError> {
    let (dest_rc, inner_rc) = take_payload!(
        typed,
        TypedValue::Pair(dest_rc, inner_rc),
        return Err(TransferError::GatewayError(
            "call: expected pair (destination, (method_sig, (abi_params, callback)))"
                .into(),
        ))
    );
    let dest = take_payload!(
        dest_rc.unwrap_or_clone(),
        TypedValue::String(dest),
        return Err(TransferError::GatewayError(
            "call: expected string for destination".into(),
        ))
    );
    let (sig_rc, inner2_rc) = take_payload!(
        inner_rc.unwrap_or_clone(),
        TypedValue::Pair(sig_rc, inner2_rc),
        return Err(TransferError::GatewayError(
            "call: expected pair (method_sig, (abi_params, callback))".into(),
        ))
    );
    let method_sig = take_payload!(
        sig_rc.unwrap_or_clone(),
        TypedValue::String(method_sig),
        return Err(TransferError::GatewayError(
            "call: expected string for method signature".into(),
        ))
    );
    let (params_rc, callback_rc) = take_payload!(
        inner2_rc.unwrap_or_clone(),
        TypedValue::Pair(params_rc, callback_rc),
        return Err(TransferError::GatewayError(
            "call: expected pair (abi_params, callback)".into(),
        ))
    );
    let abi_params = take_payload!(
        params_rc.unwrap_or_clone(),
        TypedValue::Bytes(abi_params),
        return Err(TransferError::GatewayError(
            "call: expected bytes for ABI parameters".into(),
        ))
    );
    let callback = extract_callback(callback_rc.unwrap_or_clone(), "call_evm")?;
    Ok((dest, method_sig, abi_params, callback))
}

/// Build an `http::Request<Vec<u8>>` and optional callback from a typed
/// Pair(String, Pair(List(Pair(String, String)), Pair(Bytes, Pair(Nat, Option(Contract(Bytes)))))) value.
///
/// Method mapping: 0 = GET, 1 = POST. Other values default to POST.
fn extract_http_call_request(
    typed: TypedValue<'_>,
) -> Result<(http::Request<Vec<u8>>, Option<Address>), TransferError> {
    let (url_rc, inner_rc) = take_payload!(
        typed,
        TypedValue::Pair(url_rc, inner_rc),
        return Err(TransferError::GatewayError(
            "http_call: expected pair (url, (headers, (body, (method, callback))))"
                .into(),
        ))
    );
    let url = take_payload!(
        url_rc.unwrap_or_clone(),
        TypedValue::String(url),
        return Err(TransferError::GatewayError(
            "http_call: expected string for URL".into(),
        ))
    );
    let (headers_rc, body_method_rc) = take_payload!(
        inner_rc.unwrap_or_clone(),
        TypedValue::Pair(headers_rc, body_method_rc),
        return Err(TransferError::GatewayError(
            "http_call: expected pair (headers, (body, (method, callback)))".into(),
        ))
    );
    let headers_list = take_payload!(
        headers_rc.unwrap_or_clone(),
        TypedValue::List(headers_list),
        return Err(TransferError::GatewayError(
            "http_call: expected list for headers".into(),
        ))
    );
    // User-supplied headers are not supported: the runtimes never read them.
    //
    // TODO: L2-2216
    // Re-opening headers requires a bounded decode first, and the EVM gateway
    // must stay in step.
    if headers_list.len() != 0 {
        return Err(TransferError::GatewayError(
            "http_call: user-supplied headers are not supported".into(),
        ));
    }
    let headers: Vec<(String, String)> = Vec::new();
    let (body_rc, method_callback_rc) = take_payload!(
        body_method_rc.unwrap_or_clone(),
        TypedValue::Pair(body_rc, method_callback_rc),
        return Err(TransferError::GatewayError(
            "http_call: expected pair (body, (method, callback))".into(),
        ))
    );
    let body = take_payload!(
        body_rc.unwrap_or_clone(),
        TypedValue::Bytes(body),
        return Err(TransferError::GatewayError(
            "http_call: expected bytes for body".into(),
        ))
    );
    let (method_rc, callback_rc) = take_payload!(
        method_callback_rc.unwrap_or_clone(),
        TypedValue::Pair(method_rc, callback_rc),
        return Err(TransferError::GatewayError(
            "http_call: expected pair (method, callback)".into(),
        ))
    );
    let method = take_payload!(
        method_rc.unwrap_or_clone(),
        TypedValue::Nat(method),
        return Err(TransferError::GatewayError(
            "http_call: expected nat for method".into(),
        ))
    );
    let callback = extract_callback(callback_rc.unwrap_or_clone(), "call")?;
    let request = build_http_request(&url, &headers, &body, method)?;
    Ok((request, callback))
}

/// Build an `http::Request<Vec<u8>>` from extracted parameters.
fn build_http_request(
    url: &str,
    headers: &[(String, String)],
    body: &[u8],
    method: BigUint,
) -> Result<http::Request<Vec<u8>>, TransferError> {
    let http_method = match method.to_u64() {
        Some(0) => http::Method::GET,
        Some(1) => http::Method::POST,
        _ => http::Method::POST,
    };

    let mut builder = http::Request::builder().method(http_method).uri(url);
    for (name, value) in headers {
        // Zero-alloc case-insensitive prefix check (avoid the
        // `to_ascii_lowercase()` `String` allocation per header).
        let bytes = name.as_bytes();
        if bytes.len() >= 8 && bytes[..8].eq_ignore_ascii_case(b"x-tezos-") {
            return Err(TransferError::GatewayError(format!(
                "{ERR_FORBIDDEN_TEZOS_HEADER}: {name}"
            )));
        }
        builder = builder.header(name.as_str(), value.as_str());
    }

    builder.body(body.to_vec()).map_err(|e| {
        TransferError::GatewayError(format!(
            "http_call: failed to build HTTP request: {e}"
        ))
    })
}

/// Inject trusted X-Tezos-* context headers into `headers`, overwriting any
/// existing values with the same name.
///
/// `amount_mutez` is in mutez (10^-6 TEZ). It is formatted as a canonical
/// TEZ decimal string in the header (see L2-969).
/// `timestamp` is a Unix timestamp in seconds (must be non-negative).
#[allow(clippy::too_many_arguments)]
fn inject_context_headers_raw(
    headers: &mut http::HeaderMap,
    sender_alias: &str,
    source_alias: &str,
    source_runtime: RuntimeId,
    amount_mutez: Mutez,
    gas_limit: Gas,
    timestamp: u64,
    block_number: u32,
    crac_id: &str,
    crac_depth: u32,
) -> Result<(), TransferError> {
    let parse_value = |v: &str| -> Result<http::HeaderValue, TransferError> {
        v.parse().map_err(|e| {
            TransferError::GatewayError(format!("invalid header value: {e}"))
        })
    };
    headers.insert(X_TEZOS_SENDER, parse_value(sender_alias)?);
    headers.insert(X_TEZOS_SOURCE, parse_value(source_alias)?);
    // Numeric `RuntimeId` tag, same encoding as the `originOf` /
    // `resolveAddress` ABI.
    headers.insert(
        X_TEZOS_SOURCE_RUNTIME,
        parse_value(&u8::from(source_runtime).to_string())?,
    );
    headers.insert(
        X_TEZOS_AMOUNT,
        parse_value(&format_tez_from_mutez(amount_mutez))?,
    );
    headers.insert(X_TEZOS_GAS_LIMIT, parse_value(&gas_limit.to_string())?);
    headers.insert(X_TEZOS_TIMESTAMP, parse_value(&format!("{timestamp}"))?);
    headers.insert(
        X_TEZOS_BLOCK_NUMBER,
        parse_value(&format!("{block_number}"))?,
    );
    headers.insert(X_TEZOS_CRAC_ID, parse_value(crac_id)?);
    headers.insert(
        tezosx_interfaces::X_TEZOS_CRAC_DEPTH,
        parse_value(&format!("{crac_depth}"))?,
    );
    Ok(())
}

/// Map a failed alias creation to the error of the gateway call.
///
/// An alias creation that runs out of gas used the whole budget it was given:
/// the call is charged for it, not only for the lookups done before, so that
/// the failed attempt can't be repeated for cheap.
fn alias_creation_error(
    operation_gas: &mut crate::gas::TezlinkOperationGas,
    budget: Gas,
    error: TezosXRuntimeError,
) -> TransferError {
    match error {
        TezosXRuntimeError::OutOfGas => TransferError::OutOfGas(
            operation_gas
                .cast_and_consume_milligas(budget)
                .err()
                .unwrap_or(OutOfGas),
        ),
        _ => TransferError::GatewayError(error.to_string()),
    }
}

/// Inject trusted X-Tezos-* context headers derived from `ctx` into `request`.
///
/// The target runtime is derived from the request URI host (e.g. `"ethereum"`,
/// `"tezos"`). Gas is converted from Tezos milligas to the target runtime's
/// units before being written to `X-Tezos-Gas-Limit`.
fn inject_context_headers<'a, 'host, Host>(
    mut request: http::Request<Vec<u8>>,
    ctx: &mut (impl CtxTrait<'a>
              + HasOperationGas
              + HasSourcePublicKey
              + HasOriginLookup
              + HasCrossRuntime<'host, Host>
              + HasCracChainDepth
              + HasDelegatedStorageCost),
) -> Result<http::Request<Vec<u8>>, TransferError>
where
    Host: KeySpaceLoader + 'host,
{
    let target_host = request.uri().host().map(str::to_string);
    let target_runtime = target_host
        .as_deref()
        .and_then(RuntimeId::from_host)
        .ok_or_else(|| {
            TransferError::GatewayError(
                "http_call: unknown or missing target runtime in URL host".into(),
            )
        })?;
    // A NAC back into this runtime is refused, for both methods. The
    // callee would run against the very journal state this operation is
    // building, so the inbound error path's `discard_tx` desyncs our
    // checkpoints and a later revert silently no-ops. Callers wanting a
    // Michelson target already have internal operations, which backtrack
    // properly, and `VIEW` for the synchronous read a GET would have
    // served. Checked before the sender-alias short-circuit below so no
    // alias gas is charged for a call that cannot proceed; `%call_evm`
    // hardcodes the `ethereum` host and can never reach this.
    if target_runtime == RuntimeId::Tezos {
        return Err(TransferError::GatewayError(ERR_SAME_RUNTIME_NAC.into()));
    }
    let source_public_key = ctx.source_public_key().to_vec();
    let sender = ctx.sender();
    // Propagate the originator end-to-end so `tx.origin` stays invariant
    // across runtime hops. When this execution services an inbound CRAC,
    // forward the carried originator alias (`alias(E_0)`); otherwise (a
    // top-level Michelson tx) fall back to the operation source. The
    // originator alias resolves back through `RoutingDecision::RoundTrip`
    // to the real address on the target side, so an
    // `EVM -> Michelson -> EVM` round-trip preserves the EOA origin
    // instead of collapsing onto this runtime's null source (L2-1363).
    // Mirrors the EVM side's `origin = hdrs.source.unwrap_or(hdrs.sender)`.
    let source = match ctx.crac_origin() {
        Some(Contract::Originated(kt1)) => AddressHash::Kt1(kt1),
        Some(Contract::Implicit(pkh)) => AddressHash::Implicit(pkh),
        None => AddressHash::from(ctx.source()),
    };
    let amount_mutez = Mutez::try_from(ctx.amount())
        .map_err(|_| TransferError::GatewayError("Negative amount".into()))?;
    let block_number = ctx.level();
    let timestamp = ctx.now();
    let block_number_u32 = block_number
        .to_u32()
        .ok_or_else(|| TransferError::GatewayError("Block number out of range".into()))?;
    let timestamp_u64 = timestamp
        .to_i64()
        .ok_or_else(|| TransferError::GatewayError("Timestamp out of range".into()))
        .and_then(|t| {
            u64::try_from(t)
                .map_err(|_| TransferError::GatewayError("Negative timestamp".into()))
        })?;
    let context = cross_runtime_ctx_from_ctx(ctx)?;

    // Alias gas is accounted in two phases:
    //
    // Phase 1 (upfront): charge ALIAS_LOOKUP_COST for the durable
    //   origin read that classifies the source. Always paid.
    //
    // Phase 2 (generation): forward remaining gas (converted to target
    //   runtime units) to the target runtime's ensure_alias, which
    //   consumes gas internally. Idempotent: a second call on the same
    //   source short-circuits and reports zero consumed.

    // --- sender alias ---
    ctx.operation_gas()
        .cast_and_consume_milligas(ALIAS_LOOKUP_COST)
        .map_err(TransferError::OutOfGas)?;
    // When sender == source (the common case for implicit account
    // transfers), pass the source pubkey so the alias is created with
    // the credential attached.
    let sender_is_source = sender == source;
    // Each alias resolution also yields the address's *native* runtime —
    // `RoundTrip` resolves to an account native to the target runtime,
    // `Transitive` to the runtime recorded in its alias info, and `Native`
    // to Tezos (this runtime). The source's native runtime is forwarded as
    // `X-Tezos-Source-Runtime` so the EVM side reports a self-consistent
    // `(sourceRuntime, sourceAddress)` tuple.
    let (sender_alias, sender_runtime) = 'sender: {
        if target_runtime == RuntimeId::Tezos {
            // Short-circuit for Tezos target: the alias is the sender's
            // base58-encoded address. This covers both implicit and
            // originated accounts since both fit the same pattern.
            break 'sender (sender.to_base58_check(), RuntimeId::Tezos);
        }
        let alias_info = match read_and_resolve_routing(ctx, &sender, target_runtime)? {
            RoutingDecision::RoundTrip(target) => break 'sender (target, target_runtime),
            RoutingDecision::Transitive(info) => info,
            RoutingDecision::Native => AliasInfo {
                runtime: RuntimeId::Tezos,
                native_address: sender.to_base58_check(),
            },
        };
        let sender_runtime = alias_info.runtime;
        let remaining_milligas = ctx.gas().milligas().ok_or(OutOfGas)? as u64;
        // Caps what alias generation may spend; the target converts it into
        // its own unit. `Gas - Gas` below measures the difference in that
        // same unit, so the sub-unit rounding the conversion lent out is
        // billed back instead of being credited to the caller.
        let target_budget = Gas::new(remaining_milligas, RuntimeId::Tezos);
        let sender_pubkey: Option<&[u8]> = if sender_is_source {
            Some(&source_public_key)
        } else {
            None
        };
        let sender_resolution = {
            let (rk, journal, registry) = ctx.cross_runtime_split();
            registry.ensure_alias(
                rk,
                journal,
                alias_info,
                sender_pubkey,
                target_runtime,
                context.clone(),
                target_budget,
            )
        };
        let (sender_alias, sender_resolution) = sender_resolution
            .map_err(|e| alias_creation_error(ctx.operation_gas(), target_budget, e))?;
        if let Some(v) = sender_resolution.delegated_storage_cost {
            ctx.add_delegated_storage_cost(v)
                .map_err(|e| TransferError::StorageFeesConversion(e.to_string()))?;
        }
        ctx.operation_gas()
            .cast_and_consume_milligas(target_budget - sender_resolution.gas_remaining)
            .map_err(TransferError::OutOfGas)?;
        (sender_alias, sender_runtime)
    };

    // --- source alias ---
    // Fast path: when sender == source (a user's implicit account calling
    // the gateway directly), reuse the resolved alias and skip the second
    // origin read. This saves one ALIAS_LOOKUP_COST charge.
    let (source_alias, source_runtime) = if sender_is_source {
        (sender_alias.clone(), sender_runtime)
    } else {
        ctx.operation_gas()
            .cast_and_consume_milligas(ALIAS_LOOKUP_COST)
            .map_err(TransferError::OutOfGas)?;
        'source: {
            if target_runtime == RuntimeId::Tezos {
                // Short-circuit for Tezos target: the alias is the source's
                // base58-encoded address.
                break 'source (source.to_base58_check(), RuntimeId::Tezos);
            }

            let alias_info = match read_and_resolve_routing(ctx, &source, target_runtime)?
            {
                RoutingDecision::RoundTrip(target) => {
                    break 'source (target, target_runtime)
                }
                RoutingDecision::Transitive(info) => info,
                RoutingDecision::Native => AliasInfo {
                    runtime: RuntimeId::Tezos,
                    native_address: source.to_base58_check(),
                },
            };
            let source_runtime = alias_info.runtime;
            let remaining_milligas = ctx.gas().milligas().ok_or(OutOfGas)? as u64;
            let target_budget = Gas::new(remaining_milligas, RuntimeId::Tezos);
            let source_resolution = {
                let (rk, journal, registry) = ctx.cross_runtime_split();
                registry.ensure_alias(
                    rk,
                    journal,
                    alias_info,
                    Some(&source_public_key),
                    target_runtime,
                    context,
                    target_budget,
                )
            };
            let (source_alias, source_resolution) = source_resolution.map_err(|e| {
                alias_creation_error(ctx.operation_gas(), target_budget, e)
            })?;
            if let Some(v) = source_resolution.delegated_storage_cost {
                ctx.add_delegated_storage_cost(v)
                    .map_err(|e| TransferError::StorageFeesConversion(e.to_string()))?;
            }
            ctx.operation_gas()
                .cast_and_consume_milligas(
                    target_budget - source_resolution.gas_remaining,
                )
                .map_err(TransferError::OutOfGas)?;
            (source_alias, source_runtime)
        }
    };
    // Use the current remaining gas (not the pre-alias tezos_gas_limit) so
    // the forwarded limit reflects gas already consumed by alias
    // resolution. `Gas` carries the unit onto the wire from here.
    let remaining_after_aliases = ctx.gas().milligas().ok_or(OutOfGas)? as u64;
    let gas_limit = Gas::new(remaining_after_aliases, RuntimeId::Tezos);
    let crac_depth = ctx.crac_chain_depth().saturating_add(1);
    let crac_id_str = ctx.journal().crac_id().to_string();
    inject_context_headers_raw(
        request.headers_mut(),
        &sender_alias,
        &source_alias,
        source_runtime,
        amount_mutez,
        gas_limit,
        timestamp_u64,
        block_number_u32,
        &crac_id_str,
        crac_depth,
    )?;
    Ok(request)
}

/// Resolve a source address to its target-runtime alias without writing
/// to storage (the read-only counterpart of `inject_context_headers`).
///
/// Returns the resolved alias together with the source address's *native*
/// runtime — the value the state-mutating path forwards as
/// `X-Tezos-Source-Runtime`. `RoundTrip` resolves to an account native to
/// the target runtime, `Transitive` to the runtime recorded in its alias
/// info, and `Native` (or a Tezos target) to Tezos (this runtime).
fn tezosx_resolve_source_alias_readonly(
    ctx: &impl HasOriginLookup,
    registry: &impl Registry<Journal = tezosx_journal::TezosXJournal>,
    source: &AddressHash,
    target_runtime: RuntimeId,
) -> Result<(String, RuntimeId), TransferError> {
    if target_runtime == RuntimeId::Tezos {
        // Short-circuit for Tezos target: the alias is the source's
        // base58check address. This avoids the durable read and alias
        // computation for the common case of a Tezos contract calling
        // the Tezos gateway.
        return Ok((source.to_base58_check(), RuntimeId::Tezos));
    }

    let (native_address, source_runtime) =
        match read_and_resolve_routing(ctx, source, target_runtime)? {
            RoutingDecision::RoundTrip(target) => return Ok((target, target_runtime)),
            RoutingDecision::Transitive(info) => (info.native_address, info.runtime),
            RoutingDecision::Native => (source.to_base58_check(), RuntimeId::Tezos),
        };
    // Deterministic fallback: reproduce the alias that the target
    // runtime's `ensure_alias` would compute (and persist on the
    // state-mutating path), but skip the storage writes.
    //
    // Each branch duplicates the deterministic name-derivation
    // step from the corresponding runtime's `ensure_alias` — the
    // canonical implementation — and must stay in sync with it.
    // If either formula changes, this read-only path must change
    // too.
    let alias = registry
        .compute_alias(&AliasInfo {
            runtime: target_runtime,
            native_address,
        })
        .map_err(|e| {
            TransferError::GatewayError(format!("Alias computation failed: {e}"))
        })?;
    Ok((alias, source_runtime))
}

/// Compute the 4-byte Keccak256 function selector from a method signature.
fn compute_selector(method_signature: &str) -> [u8; 4] {
    let hash = Keccak256::digest(method_signature.as_bytes());
    [hash[0], hash[1], hash[2], hash[3]]
}

/// Read the source's classification record and delegate to the shared
/// `resolve_routing` helper. Only the durable read can fail.
fn read_and_resolve_routing(
    ctx: &impl HasOriginLookup,
    address: &AddressHash,
    target_runtime: RuntimeId,
) -> Result<RoutingDecision, TransferError> {
    let origin = ctx
        .read_origin_for_address(address)
        .map_err(|e| TransferError::GatewayError(format!("read origin failed: {e}")))?;
    Ok(resolve_routing(origin, target_runtime))
}

/// Build a `CrossRuntimeContext` from the current execution context.
fn cross_runtime_ctx_from_ctx<'a>(
    ctx: &mut impl CtxTrait<'a>,
) -> Result<CrossRuntimeContext, TransferError> {
    Ok(CrossRuntimeContext {
        timestamp: bigint_to_u256(&ctx.now())?,
        block_number: biguint_to_u256(ctx.level())?,
    })
}

/// Build an HTTP POST request targeting the Ethereum runtime at `dest`
/// with `data` as the body.
fn build_ethereum_request(
    dest: &str,
    data: &[u8],
) -> Result<http::Request<Vec<u8>>, TransferError> {
    let url = format!("http://ethereum/{dest}");
    http::Request::builder()
        .method(http::Method::POST)
        .uri(&url)
        .body(data.to_vec())
        .map_err(|e| {
            TransferError::GatewayError(format!("Failed to build HTTP request: {e}"))
        })
}

/// Dispatch a CRAC call: inject context headers, serve the request,
/// classify the response, and debit the gateway balance.
///
/// `serve` is invoked synchronously from inside the gateway entrypoint,
/// which is what makes a CRAC sub-tree execute depth-first within the
/// caller's frame — matching the shape of an intra-runtime synchronous
/// call (EVM `CALL`) or a DFS-expanded `TRANSFER_TOKENS` (Michelson since
/// Florence). The target is always the *other* runtime: a NAC back into
/// the caller's own runtime is refused (see `ERR_SAME_RUNTIME_NAC`).
fn dispatch_crac_call<'a, 'host, Host>(
    ctx: &mut (impl CtxTrait<'a>
              + HasContractAccount
              + HasOperationGas
              + HasSourcePublicKey
              + HasOriginLookup
              + HasCrossRuntime<'host, Host>
              + HasCracChainDepth
              + HasDelegatedStorageCost),
    request: http::Request<Vec<u8>>,
) -> Result<Vec<u8>, CracError>
where
    Host: KeySpaceLoader + 'host,
{
    if ctx.amount() < 0 {
        return Err(TransferError::GatewayError("Negative amount".into()).into());
    }

    // Reject an over-large caller header set as a 400 Bad Request, routed
    // through the same 4xx path as a target-returned client error (a catchable
    // operation-level revert). This is done before `inject_context_headers`,
    // whose panicking `HeaderMap::insert` would otherwise overflow the vendored
    // `http` crate's capacity and trap the kernel.
    if request.headers().len() > tezosx_constants::MAX_HTTP_CALL_HEADERS {
        let response = http::Response::builder()
            .status(http::StatusCode::BAD_REQUEST)
            .body(
                format!(
                    "too many headers ({} > {})",
                    request.headers().len(),
                    tezosx_constants::MAX_HTTP_CALL_HEADERS
                )
                .into_bytes(),
            )
            .map_err(|e| TransferError::GatewayError(e.to_string()))?;
        return classify_and_charge_crac_response(response, ctx);
    }

    let request = inject_context_headers(request, ctx)?;

    // Hand the frame's internal-operation counter to the journal, so that a
    // nested Michelson frame resumes from it rather than from a stale value,
    // then take back the value the nested frames reached. Otherwise the
    // nested frames reuse the counters of this frame and miss its entries
    // when checking the per-block internal-operation cap. The journal
    // counter never goes back, hence the `max`.
    let counter = *ctx.internal_operation_counter_mut();
    let (response, counter_after) = {
        let (rk, journal, registry) = ctx.cross_runtime_split();
        let journal_counter = journal.michelson.internal_operation_counter();
        journal
            .michelson
            .set_internal_operation_counter(journal_counter.max(counter));
        let response = registry.serve(rk, journal, request);
        (response, journal.michelson.internal_operation_counter())
    };
    *ctx.internal_operation_counter_mut() = counter.max(counter_after);
    let response_body = classify_and_charge_crac_response(response, ctx)?;

    // Debit the gateway: after a successful call, the gateway
    // forwarded the funds to EVM so its balance should be reset to 0.
    // Skip both the durable write and the value-transfer surcharge
    // when the balance is already zero — no state change will occur.
    let account = ctx.contract_account().clone();
    let current = {
        let (rk, _, _) = ctx.cross_runtime_split();
        account.balance(rk.tez_accounts())?
    };
    if current != Mutez::ZERO {
        ctx.operation_gas()
            .cast_and_consume_milligas(VALUE_TRANSFER_SURCHARGE_MILLIGAS)
            .map_err(TransferError::OutOfGas)?;
        let (rk, _, _) = ctx.cross_runtime_split();
        // TODO: https://linear.app/tezos/issue/ENG-25
        //   Take the call's amount off the gateway through the token module.
        #[allow(clippy::disallowed_methods)]
        account.set_balance(rk.tez_accounts_mut(), &Mutez::ZERO)?;
    }
    Ok(response_body)
}

// ── originOf / resolveAddress gas constants (milligas) ───────────────────

/// Per-hop cost for the alias-derivation path in `resolveAddress`
/// (BLAKE2b-160 + base58check / hex encoding).
///
/// Tezos milligas mirror of the EVM-side `DERIVE_ALIAS_STRING_COST`
/// (× `EVM_GAS_TO_MILLIGAS`). Same notional cost on both runtimes so a
/// contract pays the same amount for the same derivation regardless of
/// which side it calls from. Like its EVM peer, conservative against the
/// actual hashing + encoding work — the value mirrors the EVM-side
/// category pin rather than measured derivation cost.
const DERIVE_ALIAS_MILLIGAS: Milligas = Milligas::new(
    tezosx_constants::DERIVE_ALIAS_STRING_COST * tezosx_constants::EVM_GAS_TO_MILLIGAS,
);

// ── Resolution constants (Michelson nat encoding) ────────────────────────

/// The target alias is already materialized (its `/origin` record matches).
/// Encodes as nat 0 on the `resolveAddress` return.
const RESOLUTION_RECORDED_NAT: u64 = 0;

/// The target alias was derived but not yet written to storage.
/// Encodes as nat 1 on the `resolveAddress` return.
const RESOLUTION_DERIVED_NAT: u64 = 1;

/// Classify the origin of `addr_str` in `source_runtime` via
/// [`Registry::read_origin`], charging the gas that `read_origin` consumed.
///
/// Passes the available milligas budget (converted to `source_runtime`'s
/// native unit) to `read_origin`. The returned `consumed` value — which
/// covers the primary alias lookup and, for EVM sources, the code-presence
/// back-stop when it fires — is converted back to milligas and charged
/// to `operation_gas`. Callers do not pre-charge anything.
fn classify_origin_for_view<Host, R>(
    rk: &RuntimeKeyspaces<'_, Host>,
    registry: &R,
    operation_gas: &mut crate::gas::TezlinkOperationGas,
    source_runtime: RuntimeId,
    addr_str: &str,
) -> Result<Classification, mir::interpreter::InterpretError>
where
    Host: KeySpaceLoader,
    R: tezosx_interfaces::Registry<Journal = tezosx_journal::TezosXJournal>,
{
    // The remaining milligas is the budget; `Gas` carries the unit across
    // the boundary, so `read_origin` needs no conversion here.
    let remaining_milligas = operation_gas
        .remaining
        .milligas()
        .ok_or(mir::interpreter::InterpretError::OutOfGas)?
        as u64;
    let budget = Gas::new(remaining_milligas, RuntimeId::Tezos);

    let (classification, consumed) = registry
        .read_origin(rk, source_runtime, addr_str, budget)
        .map_err(|err| match err {
            TezosXRuntimeError::OutOfGas => mir::interpreter::InterpretError::OutOfGas,
            TezosXRuntimeError::RuntimeNotFound(_)
            | TezosXRuntimeError::ConversionError(_)
            | TezosXRuntimeError::Storage(_)
            | TezosXRuntimeError::Custom(_)
            | TezosXRuntimeError::BadRequest(_)
            | TezosXRuntimeError::NotFound(_)
            | TezosXRuntimeError::MethodNotAllowed(_)
            | TezosXRuntimeError::HeaderError(_)
            | TezosXRuntimeError::CheckNativeAddressError(_)
            | TezosXRuntimeError::Key(_)
            | TezosXRuntimeError::KeySpace(_)
            | TezosXRuntimeError::Snapshot(_) => {
                mir::interpreter::EnshrinedViewDispatchError::AliasResolution.into()
            }
        })?;

    // Charge what read_origin consumed (alias lookup + back-stop when it fired).
    let consumed_milligas = Milligas::from(consumed);
    if !consumed_milligas.is_zero() {
        operation_gas
            .cast_and_consume_milligas(consumed_milligas)
            .map_err(|_| mir::interpreter::InterpretError::OutOfGas)?;
    }

    Ok(classification)
}

/// Derive the target alias for a Native or foreign-target Alias source
/// and encode the Michelson `option (pair nat string)` result.
///
/// Charges `DERIVE_ALIAS_MILLIGAS` for the derivation and (transparently
/// via `classify_origin_for_view`) the inverse alias lookup on the
/// destination side. The `Recorded` upgrade fires when the destination
/// already has an Alias record pointing back to `source_runtime` with
/// the same `basis`; otherwise the result is `Derived`.
fn derive_alias_for_view<'a, Host, R>(
    rk: &RuntimeKeyspaces<'_, Host>,
    registry: &R,
    operation_gas: &mut crate::gas::TezlinkOperationGas,
    source_runtime: RuntimeId,
    target_runtime: RuntimeId,
    basis: String,
) -> Result<TypedValue<'a>, mir::interpreter::InterpretError>
where
    Host: KeySpaceLoader,
    R: tezosx_interfaces::Registry<Journal = tezosx_journal::TezosXJournal>,
{
    operation_gas
        .cast_and_consume_milligas(DERIVE_ALIAS_MILLIGAS)
        .map_err(|_| mir::interpreter::InterpretError::OutOfGas)?;
    let derived = registry
        .compute_alias(&tezosx_interfaces::AliasInfo {
            runtime: target_runtime,
            native_address: basis.clone(),
        })
        .map_err(|_| mir::interpreter::EnshrinedViewDispatchError::AliasResolution)?;

    let inverse_class =
        classify_origin_for_view(rk, registry, operation_gas, target_runtime, &derived)?;

    let resolution_nat: u64 = match inverse_class {
        Classification::Alias(info_back)
            if info_back.runtime == source_runtime
                && info_back.native_address == basis =>
        {
            RESOLUTION_RECORDED_NAT
        }
        _ => RESOLUTION_DERIVED_NAT,
    };

    Ok(TypedValue::new_option(Some(TypedValue::new_pair(
        TypedValue::Nat(resolution_nat.into()),
        TypedValue::String(derived),
    ))))
}

/// Kernel-side logic for the `originOf` synthetic Michelson view on the
/// TezosXGateway.
///
/// Input: `(addr_str, source_runtime_nat)` — the caller's parsed Michelson
/// pair. Gas is consumed from `operation_gas`.
///
/// Returns a [`TypedValue`] of type `or unit (or nat (pair nat string))`:
/// - Unknown → `Left Unit`
/// - Native  → `Right (Left <source_runtime as nat>)`
/// - Alias   → `Right (Right (Pair (<home_runtime as nat>, <native_str>)))`
///
/// On an invalid runtime ID (`source_runtime` does not map to a known
/// [`RuntimeId`]), returns `Err(InterpretError::FailedWith { .. })` carrying
/// the binary Micheline of `(Pair "INVALID_RUNTIME_ID" received_nat)` and of
/// its type `pair string nat`.
pub fn dispatch_origin_of_get<'a, Host, R>(
    rk: &RuntimeKeyspaces<'_, Host>,
    operation_gas: &mut crate::gas::TezlinkOperationGas,
    registry: &R,
    addr_str: &str,
    source_runtime_nat: &num_bigint::BigUint,
) -> Result<TypedValue<'a>, mir::interpreter::InterpretError>
where
    Host: KeySpaceLoader,
    R: tezosx_interfaces::Registry<Journal = tezosx_journal::TezosXJournal>,
{
    // ── Runtime ID validation ────────────────────────────────────────────
    let source_runtime =
        runtime_id_from_nat(&mut operation_gas.remaining, source_runtime_nat)?;

    // ── Origin lookup (back-stop included inside classify_origin_for_view) ──
    let classification =
        classify_origin_for_view(rk, registry, operation_gas, source_runtime, addr_str)?;

    // ── Encode result as `or unit (or nat (pair nat string))` ────────────
    encode_origin_of(classification, source_runtime)
}

/// Kernel-side logic for the `resolveAddress` synthetic Michelson view.
///
/// Input: `(addr_str, source_runtime_nat, target_runtime_nat)`.
///
/// Returns a [`TypedValue`] of type `option (pair nat string)`:
/// - Unknown source  → `None`
/// - Resolved target → `Some (Pair <resolution_nat> <translated_addr>)`
///   where `resolution_nat` is 0 (Recorded) or 1 (Derived).
pub fn dispatch_resolve_address_get<'a, Host, R>(
    rk: &RuntimeKeyspaces<'_, Host>,
    operation_gas: &mut crate::gas::TezlinkOperationGas,
    registry: &R,
    addr_str: &str,
    source_runtime_nat: &num_bigint::BigUint,
    target_runtime_nat: &num_bigint::BigUint,
) -> Result<TypedValue<'a>, mir::interpreter::InterpretError>
where
    Host: KeySpaceLoader,
    R: tezosx_interfaces::Registry<Journal = tezosx_journal::TezosXJournal>,
{
    // Reusing `EnshrinedViewDispatchError::AliasResolution` for all three
    // registry call sites (source read, compute, destination read). A more
    // granular variant would help traces, but each of these is a kernel-side
    // infra error caused by the same class of problem (registry can't dispatch
    // or storage layer failure), and the contract-facing semantics are
    // identical (operation reverts with 400). Splitting can land later if
    // observability needs it.

    // ── Runtime ID validation ────────────────────────────────────────────
    let source_runtime =
        runtime_id_from_nat(&mut operation_gas.remaining, source_runtime_nat)?;
    let target_runtime =
        runtime_id_from_nat(&mut operation_gas.remaining, target_runtime_nat)?;

    // ── Same-source short-circuit ────────────────────────────────────────
    // No storage reads needed.  A malformed address still returns None.
    if source_runtime == target_runtime {
        let valid = registry
            .address_from_string(addr_str, source_runtime)
            .is_ok();
        if !valid {
            return Ok(TypedValue::new_option(None));
        }
        return Ok(TypedValue::new_option(Some(TypedValue::new_pair(
            TypedValue::Nat(RESOLUTION_RECORDED_NAT.into()),
            TypedValue::String(addr_str.to_owned()),
        ))));
    }

    // ── Origin lookup (back-stop included inside classify_origin_for_view) ──
    let classification =
        classify_origin_for_view(rk, registry, operation_gas, source_runtime, addr_str)?;

    // ── Routing ─────────────────────────────────────────────────────────
    // Exhaustive over all three `Classification` arms so the compiler
    // enforces coverage rather than a catch-all + inner `unreachable!`.
    let result = match classification {
        Classification::Unknown => {
            // Unknown — cannot translate.
            TypedValue::new_option(None)
        }
        Classification::Alias(info) if info.runtime == target_runtime => {
            // Direct recorded lookup — target address is already in the record.
            TypedValue::new_option(Some(TypedValue::new_pair(
                TypedValue::Nat(RESOLUTION_RECORDED_NAT.into()),
                TypedValue::String(info.native_address),
            )))
        }
        Classification::Native => {
            // Canonicalize so alias derivation is casing-insensitive on the
            // EVM side; the same helper backs the EVM peer in
            // `revm/src/precompiles/runtime_gateway.rs` and the journal's
            // native-source path.
            let basis = canonicalize_native_address(source_runtime, addr_str);
            derive_alias_for_view(
                rk,
                registry,
                operation_gas,
                source_runtime,
                target_runtime,
                basis,
            )?
        }
        Classification::Alias(info) => {
            // Foreign-target Alias: source's Alias points to a runtime that
            // is not the requested target. Vacuous in the 2-runtime MVP —
            // the only Alias the source can have points to `target_runtime`,
            // which the direct-lookup arm above already handled. Kept so
            // the derivation surface is correct in 3+ runtime futures.
            derive_alias_for_view(
                rk,
                registry,
                operation_gas,
                source_runtime,
                target_runtime,
                info.native_address,
            )?
        }
    };

    Ok(result)
}

/// Convert a Michelson nat to a [`RuntimeId`], returning
/// `Err(InterpretError::FailedWith { .. })` with a structured Michelson
/// payload if the nat does not map to a known runtime.
///
/// The FAILWITH payload is `(Pair "INVALID_RUNTIME_ID" received_nat)`,
/// causing the caller's operation to revert with that value on-stack —
/// standard Michelson FAILWITH semantics.
fn runtime_id_from_nat(
    gas: &mut mir::gas::Gas,
    nat: &num_bigint::BigUint,
) -> Result<RuntimeId, mir::interpreter::InterpretError> {
    use num_traits::ToPrimitive as _;
    let raw = nat
        .to_u64()
        .and_then(|n| u8::try_from(n).ok())
        .ok_or_else(|| make_invalid_runtime_id_error(gas, nat))?;
    RuntimeId::try_from(raw).map_err(|_| make_invalid_runtime_id_error(gas, nat))
}

/// Build the `InterpretError::FailedWith` payload for an unrecognised
/// runtime ID nat.  The Michelson type of the payload is
/// `pair string nat`, consistent with how the EVM precompile's
/// `InvalidRuntimeId(uint8)` error is displayed to callers. The payload and
/// its type are unparsed and encoded at the expense of `gas`, as the
/// interpreter does for `FAILWITH`.
fn make_invalid_runtime_id_error(
    gas: &mut mir::gas::Gas,
    received: &num_bigint::BigUint,
) -> mir::interpreter::InterpretError {
    use mir::ast::{IntoMicheline, Type};
    use mir::interpreter::{InterpretError, MichelineBytes};
    let failed_with =
        |gas: &mut mir::gas::Gas| -> Result<InterpretError, InterpretError> {
            let arena = typed_arena::Arena::new();
            let value = TypedValue::new_pair(
                TypedValue::String("INVALID_RUNTIME_ID".to_owned()),
                TypedValue::Nat(received.clone()),
            );
            let with = value
                .into_micheline_optimized_legacy(&arena, gas)?
                .encode(gas)??;
            let ty = Type::new_pair(Type::String, Type::Nat);
            let ty = (&ty)
                .into_micheline_optimized_legacy(&arena, gas)?
                .encode(gas)??;
            Ok(InterpretError::FailedWith {
                ty: MichelineBytes(ty),
                with: MichelineBytes(with),
            })
        };
    match failed_with(gas) {
        Ok(error) | Err(error) => error,
    }
}

/// Encode an origin classification as the Michelson type
/// `or unit (or nat (pair nat string))`.
///
/// Fallible on the alias arm: `AliasInfo::into_native_address_string`
/// enforces the UTF-8 invariant; failure surfaces as
/// [`EnshrinedViewDispatchError::AliasResolution`].
fn encode_origin_of<'a>(
    classification: Classification,
    source_runtime: RuntimeId,
) -> Result<TypedValue<'a>, mir::interpreter::InterpretError> {
    use mir::ast::or::Or;
    Ok(match classification {
        Classification::Unknown => {
            // Unknown → Left Unit
            TypedValue::new_or(Or::Left(TypedValue::Unit))
        }
        Classification::Native => {
            // Native → Right (Left <source_runtime as nat>)
            let runtime_nat = TypedValue::Nat((u8::from(source_runtime) as u64).into());
            TypedValue::new_or(Or::Right(TypedValue::new_or(Or::Left(runtime_nat))))
        }
        Classification::Alias(info) => {
            // Alias → Right (Right (Pair (<home_runtime as nat>, <native_str>)))
            let home_nat = TypedValue::Nat((u8::from(info.runtime) as u64).into());
            let native_str = TypedValue::String(info.native_address);
            TypedValue::new_or(Or::Right(TypedValue::new_or(Or::Right(
                TypedValue::new_pair(home_nat, native_str),
            ))))
        }
    })
}

/// HTTP `429 TOO_MANY_REQUESTS` is the cross-runtime out-of-gas
/// sentinel: the EVM runtime's `build_response` maps
/// `HaltReason::OutOfGas` (and its own `TezosXRuntimeError::OutOfGas`)
/// to `429` *specifically* so the dispatching Michelson side can tell
/// gas exhaustion apart from the other 4xx outcomes it would otherwise
/// fold into a generic operation failure or `Ok(None)` (L2-1457). Both
/// the state-mutating call path ([`classify_and_charge_crac_response`])
/// and the read-only view path ([`dispatch_staticcall_evm_get`]) must
/// surface it as an out-of-gas failure so a forwarded-gas exhaustion is
/// never confused with an absent view or a plain contract rejection.
fn is_cross_runtime_oog(status: http::StatusCode) -> bool {
    status == http::StatusCode::TOO_MANY_REQUESTS
}

/// Read-only counterpart to [`dispatch_crac_call`], shaped for the
/// view-side bridge that backs the gateway's `staticcall_evm`
/// synthetic view: build a `GET http://ethereum/<destination>`,
/// inject the same `X-Tezos-*` context headers `dispatch_crac_call`
/// would, fire `registry.serve`, charge `X-Tezos-Gas-Consumed` back
/// to `operation_gas`, and classify the response.
///
/// `X-Tezos-Sender` (→ the callee's `msg.sender`) is always the
/// immediate Michelson caller's alias (`calling_kt1`), resolved with one
/// durable origin read.
///
/// `X-Tezos-Source` (→ the callee's `tx.origin`) and its
/// `X-Tezos-Source-Runtime` are the transitive top-level originator and
/// its native runtime. When this view services an inbound cross-runtime
/// call, the EVM gateway that entered it already captured the
/// originator's complete native `(runtime, address)` identity on the
/// shared journal ([`TezosXJournal::original_source`]); we forward that
/// directly. A nested `EVM → callMichelsonView → VIEW → staticcall_evm →
/// EVM` round-trip therefore preserves the outer EVM originator without
/// consulting any durable alias/origin record — correct even when that
/// originator's alias was never materialized. For a top-level Michelson
/// view (no captured originator) the source is the operation source,
/// resolved here as its own durable origin read.
///
/// Metering: the sender always costs one `ALIAS_LOOKUP_COST`. The
/// source costs a second one only in the top-level-view case, where it is
/// resolved here; reading the captured originator from the shared journal
/// performs no durable read and is free.
///
/// - **2xx** → `Ok(Some(body))`.
/// - **429** → `Err(InterpretError::OutOfGas)`: the cross-runtime
///   out-of-gas sentinel (see [`is_cross_runtime_oog`]) must fail
///   closed rather than be confused with an absent view, otherwise an
///   EVM target that exhausts the forwarded view gas drives the
///   Michelson caller down the `IF_NONE` branch.
/// - **other 4xx** → `Ok(None)`, mirroring the standard MIR view
///   dispatch's "view not found" outcome so the Michelson caller can
///   `IF_NONE`.
/// - **5xx / 1xx / 3xx** →
///   `Err(EnshrinedViewDispatchError::UnclassifiableResponse)`. The
///   EVM runtime's `serve()` only ever emits 200/400/429/500-class
///   statuses today, so 1xx/3xx are unreachable; the typed variant
///   surfaces the status code if that ever changes.
///
/// Internal failures (alias resolution, request-build) surface as typed
/// [`EnshrinedViewDispatchError`](mir::interpreter::EnshrinedViewDispatchError)
/// variants; the caller (`view.rs::classify_interpret_error`) routes
/// them to `TezosXRuntimeError::Custom` (→ 500) so they don't
/// masquerade as caller-side `BadRequest`s.
///
/// The inner EVM gas limit is derived from `operation_gas.remaining`
/// at call time, so it scales with the outer view's remaining
/// budget rather than a hardcoded magic.
#[allow(clippy::too_many_arguments)]
pub fn dispatch_staticcall_evm_get<Host, R>(
    rk: &mut RuntimeKeyspaces<'_, Host>,
    operation_gas: &mut crate::gas::TezlinkOperationGas,
    registry: &R,
    journal: &mut TezosXJournal,
    calling_kt1: &ContractKt1Hash,
    source: &PublicKeyHash,
    crac_id: &str,
    timestamp: &str,
    block_number: &str,
    crac_chain_depth: u32,
    destination: &str,
    calldata: &[u8],
) -> Result<Option<Vec<u8>>, mir::interpreter::InterpretError>
where
    Host: KeySpaceLoader,
    R: Registry<Journal = tezosx_journal::TezosXJournal>,
{
    // Minimal `HasOriginLookup` adapter for the read-only alias
    // resolution path. It needs only the accounts keyspace, with no operation
    // gas and no source public key. It is local, so the helper has no extra
    // preconditions on its callers.
    struct ViewOriginLookup<'a, KS> {
        tez_accounts: &'a KS,
    }
    impl<KS: KeySpace> HasOriginLookup for ViewOriginLookup<'_, KS> {
        fn read_origin_for_address(
            &self,
            address: &AddressHash,
        ) -> Result<Option<tezosx_interfaces::Origin>, OriginReadError> {
            crate::context::read_origin_for_address(self.tez_accounts, address)
        }
    }

    // The captured top-level originator, shared by both runtimes (set by
    // the EVM gateway that entered this view, if any). Read it up front so
    // it does not collide with the mutable journal borrow taken to dispatch
    // the request below.
    let original_source = journal.original_source().cloned();

    // `X-Tezos-Sender` → the inner EVM callee's `msg.sender`: always the
    // immediate Michelson caller's alias. This is a durable origin read,
    // metered like the state-mutating `inject_context_headers` meters its
    // reads (`ALIAS_LOOKUP_COST`); the read-only path skips only the
    // alias *generation* (write) cost. The target is always Ethereum here,
    // so the read always happens (no Tezos short-circuit to skip).
    let lookup = ViewOriginLookup {
        tez_accounts: rk.tez_accounts(),
    };
    operation_gas
        .cast_and_consume_milligas(ALIAS_LOOKUP_COST)
        .map_err(|_| mir::interpreter::InterpretError::OutOfGas)?;
    let (sender_addr_hex, _sender_runtime) = tezosx_resolve_source_alias_readonly(
        &lookup,
        registry,
        &AddressHash::Kt1(calling_kt1.clone()),
        RuntimeId::Ethereum,
    )
    .map_err(|_| mir::interpreter::EnshrinedViewDispatchError::AliasResolution)?;

    // `X-Tezos-Source` → the inner EVM callee's `tx.origin`: the transitive
    // top-level originator. When this view services an inbound
    // cross-runtime call, the entering EVM gateway captured the
    // originator's complete native `(runtime, address)` identity on the
    // shared journal, so forward it directly — no durable read, and
    // correct even when the originator's durable alias was never
    // materialized. Otherwise (a top-level Michelson view) the originator
    // is the operation source, resolved here as its own durable origin read.
    let (source_addr_hex, source_runtime) = match original_source {
        // Translate the captured originator's native address into its EVM
        // representation (identity when Ethereum-native, a pure
        // `compute_alias` otherwise) — no durable read, matching the
        // free-of-charge metering below.
        Some(src) => (
            translate_original_source(registry, &src, RuntimeId::Ethereum).map_err(
                |_| mir::interpreter::EnshrinedViewDispatchError::AliasResolution,
            )?,
            src.runtime(),
        ),
        None => {
            operation_gas
                .cast_and_consume_milligas(ALIAS_LOOKUP_COST)
                .map_err(|_| mir::interpreter::InterpretError::OutOfGas)?;
            tezosx_resolve_source_alias_readonly(
                &lookup,
                registry,
                &AddressHash::Implicit(source.clone()),
                RuntimeId::Ethereum,
            )
            .map_err(|_| mir::interpreter::EnshrinedViewDispatchError::AliasResolution)?
        }
    };

    // Inner EVM gas budget derived from the view's remaining milligas.
    // Out-of-gas surfaces as `OutOfGas`, never a silent zero — that would
    // mask exhaustion as a "view target said no" 4xx.
    let remaining_milligas = operation_gas
        .remaining
        .milligas()
        .ok_or(mir::interpreter::InterpretError::OutOfGas)?
        as u64;
    let gas_limit = Gas::new(remaining_milligas, RuntimeId::Tezos);

    // Parse the URI up-front so a caller-supplied bad destination
    // surfaces as `InvalidDestination` (→ 400) rather than getting
    // lumped into the kernel-side `DispatchSetup` (→ 500). Michelson
    // `string` allows characters that `http::Uri` rejects
    // (e.g. spaces), so this path is reachable from caller input.
    let url = format!("http://ethereum/{destination}");
    let uri: http::Uri = url.parse().map_err(|_| {
        mir::interpreter::EnshrinedViewDispatchError::InvalidDestination {
            destination: destination.to_string(),
        }
    })?;
    let crac_depth = crac_chain_depth.saturating_add(1);
    let request = http::Request::builder()
        .method(http::Method::GET)
        .uri(uri)
        .header(tezosx_interfaces::X_TEZOS_SENDER, sender_addr_hex.as_str())
        // `source_addr_hex` is the captured top-level originator when one
        // exists, else the operation source (see its derivation above).
        // This keeps the immediate caller (`X-Tezos-Sender`) distinct from
        // the transitive originator (`X-Tezos-Source`) so `tx.origin`
        // survives a nested cross-runtime round-trip.
        .header(tezosx_interfaces::X_TEZOS_SOURCE, source_addr_hex.as_str())
        // Native runtime of `X-Tezos-Source`, so the EVM side reports a
        // self-consistent `(sourceRuntime, sourceAddress)` tuple instead
        // of defaulting absent → Tezos, matching the state-mutating
        // header injection.
        .header(
            tezosx_interfaces::X_TEZOS_SOURCE_RUNTIME,
            u8::from(source_runtime).to_string(),
        )
        .header(tezosx_interfaces::X_TEZOS_AMOUNT, "0")
        .header(tezosx_interfaces::X_TEZOS_GAS_LIMIT, gas_limit.to_string())
        .header(tezosx_interfaces::X_TEZOS_TIMESTAMP, timestamp)
        .header(tezosx_interfaces::X_TEZOS_BLOCK_NUMBER, block_number)
        .header(tezosx_interfaces::X_TEZOS_CRAC_ID, crac_id)
        .header(
            tezosx_interfaces::X_TEZOS_CRAC_DEPTH,
            crac_depth.to_string(),
        )
        .body(calldata.to_vec())
        .map_err(|_| mir::interpreter::EnshrinedViewDispatchError::DispatchSetup)?;

    let response = registry.serve(rk, journal, request);
    let status = response.status().as_u16();

    // Charge the inner EVM execution cost back to the operation gas —
    // `X-Tezos-Gas-Consumed` is mandatory on 2xx and best-effort on
    // 4xx; mirrors `classify_and_charge_crac_response`.
    if let Some(consumed_milligas) = extract_gas_consumed(&response) {
        operation_gas
            .cast_and_consume_milligas(consumed_milligas)
            .map_err(|_| mir::interpreter::InterpretError::OutOfGas)?;
    }

    if (200..300).contains(&status) {
        Ok(Some(response.into_body()))
    } else if is_cross_runtime_oog(response.status()) {
        Err(mir::interpreter::InterpretError::OutOfGas)
    } else if (400..500).contains(&status) {
        Ok(None)
    } else {
        Err(
            mir::interpreter::EnshrinedViewDispatchError::UnclassifiableResponse {
                status,
            }
            .into(),
        )
    }
}

fn bigint_to_u256(value: &num_bigint::BigInt) -> Result<U256, TransferError> {
    let (_, bytes) = value.to_bytes_le();
    if bytes.len() > 32 {
        return Err(TransferError::GatewayError(
            "Failed to convert to U256".into(),
        ));
    }
    Ok(U256::from_little_endian(&bytes))
}

fn biguint_to_u256(value: num_bigint::BigUint) -> Result<U256, TransferError> {
    let bytes = value.to_bytes_le();
    if bytes.len() > 32 {
        return Err(TransferError::GatewayError(
            "Failed to convert to U256".into(),
        ));
    }
    Ok(U256::from_little_endian(&bytes))
}

/// Classify a CRAC HTTP response and charge gas.
///
/// Gas is charged on a best-effort basis for all statuses, on block
/// aborts the block is reverted anyway, so a missing header is harmless.
/// On 2xx the header is mandatory.
///
/// `429` is the cross-runtime out-of-gas sentinel (see
/// [`is_cross_runtime_oog`]) and maps to a catchable
/// `CracError::Operation(TransferError::OutOfGas)` rather than the
/// generic client-error envelope, so a forwarded-gas exhaustion stays
/// a typed out-of-gas failure (L2-1457). Every other 4xx is a generic
/// operation-level failure; 5xx aborts the block.
fn classify_and_charge_crac_response(
    response: http::Response<Vec<u8>>,
    ctx: &mut (impl HasOperationGas + HasDelegatedStorageCost),
) -> Result<Vec<u8>, CracError> {
    let callee_gas = extract_gas_consumed(&response);

    if let Some(milligas) = callee_gas {
        ctx.operation_gas()
            .cast_and_consume_milligas(milligas)
            .map_err(TransferError::OutOfGas)?;
    }

    if response.status().is_success() {
        if callee_gas.is_none() {
            return Err(TransferError::GatewayError(
                "http_call: missing or invalid X-Tezos-Gas-Consumed header in response"
                    .into(),
            )
            .into());
        }
        let storage_cost = parse_mutez_opt(response.headers(), X_TEZOS_STORAGE_COST)
            .map_err(|e| match e {
                MutezHeaderError::OutOfDomain(e) => CracError::Operation(
                    TransferError::StorageFeesConversion(e.to_string()),
                ),
                MutezHeaderError::Malformed(e) => {
                    CracError::Operation(TransferError::GatewayError(e.to_string()))
                }
            })?;
        if let Some(v) = storage_cost {
            ctx.add_delegated_storage_cost(v).map_err(|e| {
                CracError::Operation(TransferError::StorageFeesConversion(e.to_string()))
            })?;
        }
        Ok(response.into_body())
    } else if is_cross_runtime_oog(response.status()) {
        Err(CracError::Operation(TransferError::OutOfGas(OutOfGas)))
    } else if response.status().is_client_error() {
        // Charge for the attacker-controlled 4xx body the way it is
        // persisted in the failed CRAC receipt: `from_utf8_lossy` can
        // expand invalid bytes, so charge for the decoded length, not the
        // raw body length. Gas then bounds the persisted metadata just
        // like any FAILWITH payload.
        let status = response.status();
        let body = String::from_utf8_lossy(response.body()).into_owned();
        charge_persisted_bytes(ctx.operation_gas(), body.len())?;
        Err(CracError::Operation(TransferError::GatewayError(format!(
            "Cross-runtime call failed with status {status}: {body}"
        ))))
    } else {
        Err(CracError::BlockAbort(format!(
            "Cross-runtime call returned status {}: {}",
            response.status(),
            String::from_utf8_lossy(response.body())
        )))
    }
}

/// Extract the gas consumed from an HTTP response's `X-Tezos-Gas-Consumed`
/// header. The value carries its own unit, so the caller can hand it
/// straight to the operation gas meter.
fn extract_gas_consumed(response: &http::Response<Vec<u8>>) -> Option<Gas> {
    response
        .headers()
        .get(X_TEZOS_GAS_CONSUMED)
        .and_then(|v| v.to_str().ok())
        .and_then(|s| s.parse::<Gas>().ok())
}

pub(crate) fn get_enshrined_contract_entrypoint(
    contract: EnshrinedContracts,
) -> Option<HashMap<Entrypoint, Type>> {
    match contract {
        EnshrinedContracts::TezosXGateway => {
            let mut entrypoints = HashMap::new();
            // %call_evm: pair string (pair string (pair bytes (option (contract bytes))))
            //   (destination, (method_signature, (abi_parameters, callback)))
            entrypoints.insert(
                Entrypoint::try_from("call_evm").ok()?,
                Type::new_pair(
                    Type::String,
                    Type::new_pair(
                        Type::String,
                        Type::new_pair(
                            Type::Bytes,
                            Type::new_option(Type::new_contract(Type::Bytes)),
                        ),
                    ),
                ),
            );
            // %call: pair string (pair (list (pair string string)) (pair bytes (pair nat (option (contract bytes)))))
            //   (url, (headers, (body, (method, callback))))
            entrypoints.insert(
                Entrypoint::try_from("call").ok()?,
                Type::new_pair(
                    Type::String,
                    Type::new_pair(
                        Type::new_list(Type::new_pair(Type::String, Type::String)),
                        Type::new_pair(
                            Type::Bytes,
                            Type::new_pair(
                                Type::Nat,
                                Type::new_option(Type::new_contract(Type::Bytes)),
                            ),
                        ),
                    ),
                ),
            );
            // %collect_result: bytes
            //   Raw bytes payload to return to the EVM caller via the
            //   current dispatch slot; deposited by
            //   `set_dispatch_result` in the entrypoint handler and
            //   surfaced by `serve` as the HTTP response body.
            entrypoints.insert(Entrypoint::try_from("collect_result").ok()?, Type::Bytes);
            // %materialize_alias: pair string (pair string (option string))
            //   (native_runtime, (native_address, native_public_key))
            //   Materialize the Michelson alias of an account native to
            //   another runtime (RFC-26049).
            entrypoints.insert(
                Entrypoint::try_from("materialize_alias").ok()?,
                Type::new_pair(
                    Type::String,
                    Type::new_pair(Type::String, Type::new_option(Type::String)),
                ),
            );
            Some(entrypoints)
        }
        // %upgrade: pair key (pair signature signature)
        //   (rescue key, (proof of possession, acknowledgment))
        EnshrinedContracts::Upgrader => Some(HashMap::from([(
            Entrypoint::try_from("upgrade").ok()?,
            Type::new_pair(Type::Key, Type::new_pair(Type::Signature, Type::Signature)),
        )])),
    }
}

#[cfg(test)]
pub(crate) mod tests {
    use tezosx_journal::TezosXHashes;

    use mir::ast::{AddressHash, Micheline};
    use mir::gas::Gas;
    use mir::lexer::Prim;
    use num_bigint::BigInt;
    use tezos_crypto_rs::hash::{ContractKt1Hash, HashTrait};
    use tezos_evm_runtime::runtime::MockKernelHost;
    use tezos_evm_runtime::runtime_keyspaces::MockRuntimeKeyspaces;
    use tezos_tezlink::operation_result::{ContentResult, InternalOperationSum};
    use tezosx_interfaces::{Origin, RuntimeId};
    use tezosx_journal::{DispatchSlotError, OriginalSource, TezosXJournal};

    use super::*;
    use crate::mir_ctx::mock::MockCtx;
    use crate::test_utils::MockRegistry;

    // Regression (L2-1952): a permissionless `%call` on the enshrined gateway
    // could wedge the kernel. The caller-supplied `HeaderMap` was filled through
    // the *fallible* `Builder::header` path up to the `http` crate's usable
    // capacity (¾ · MAX_SIZE = 24576); the kernel then injected its `X-Tezos-*`
    // headers through the *panicking* `HeaderMap::insert`, overflowing it -> WASM
    // trap. `dispatch_crac_call` now rejects header counts above
    // `MAX_HTTP_CALL_HEADERS` as a 400 Bad Request, before that injection.
    #[test]
    fn crac_gateway_dispatch_rejects_too_many_headers_as_400() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let registry = MockRegistry::new("KT1_mock_alias".to_string());
        let source = AddressHash::from_bytes(&[
            0x00, 0x00, 0x6b, 0x82, 0x19, 0x8e, 0xb6, 0x4a, 0x5f, 0x10, 0x19, 0x24, 0x42,
            0x40, 0xe0, 0x7c, 0xb2, 0x85, 0x22, 0x76, 0xa0, 0x05,
        ])
        .unwrap();
        let mut journal = TezosXJournal::new(
            CracId::new(1, 0),
            TezosXHashes::zero(),
            tezos_ethereum::block::BlockConstants::dummy(),
        );
        let mut ctx = MockCtx::new(&mut rk, &mut journal, &registry, source, 0);

        // `build_http_request` accepts an over-cap header set (fallible fill);
        // the count cap lives in `dispatch_crac_call`, before header injection.
        let names: Vec<String> = (0..tezosx_constants::MAX_HTTP_CALL_HEADERS + 1)
            .map(|i| format!("h{i}"))
            .collect();
        let headers: Vec<(String, String)> =
            names.iter().map(|n| (n.clone(), "v".to_string())).collect();
        let request =
            build_http_request("http://ethereum/0x00", &headers, &[], 1u32.into())
                .expect("build_http_request accepts the headers (no cap there)");

        let err = dispatch_crac_call(&mut ctx, request)
            .expect_err("too many headers must be rejected before injection");
        let msg = err.to_string();
        assert!(msg.contains("400"), "expected a 400 error, got: {msg}");
        assert!(
            msg.contains("too many headers"),
            "expected 'too many headers', got: {msg}"
        );
    }

    const GATEWAY_KT1: &str = "KT18oDJJKXMKhfE1bSuAPGp92pYcwVDiqsPw";

    use tezosx_journal::CracId;

    /// The journal stores the dispatch-slot owner as opaque bytes (the
    /// canonical `AddressHash::to_bytes` encoding) rather than a typed
    /// `AddressHash`, so it doesn't need to depend on the Michelson
    /// interpreter crate. Test helper mirroring the encoding done at
    /// the owner-set call site.
    fn address_hash_bytes(address: &AddressHash) -> Vec<u8> {
        let mut bytes = Vec::new();
        address.to_bytes(&mut bytes);
        bytes
    }

    /// Build a CRAC event internal operation (test helper).
    fn make_crac_event(
        gateway_kt1: &ContractKt1Hash,
        crac_id: &CracId,
    ) -> InternalOperationSum {
        use mir::ast::annotations::NO_ANNS;
        use mir::lexer;
        use tezos_protocol::contract::Contract;
        use tezos_tezlink::operation_result::{
            EventContent, EventSuccess, InternalContentWithMetadata,
        };

        let ty = Micheline::App(lexer::Prim::string, &[], NO_ANNS)
            .encode(&mut Gas::default())
            .unwrap()
            .unwrap();
        let payload = Micheline::from(crac_id.to_string())
            .encode(&mut Gas::default())
            .unwrap()
            .unwrap();

        InternalOperationSum::Event(InternalContentWithMetadata {
            content: EventContent {
                tag: Some(mir::ast::Entrypoint::from_string_unchecked(
                    "cross_runtime_call".into(),
                )),
                payload: Some(payload.into()),
                ty: ty.into(),
            },
            sender: Contract::Originated(gateway_kt1.clone()),
            nonce: 0,
            result: ContentResult::Applied(EventSuccess {
                consumed_milligas: tezos_data_encoding::types::Narith(0u64.into()),
            }),
        })
    }

    #[test]
    fn test_gateway() {
        let contract = ContractKt1Hash::try_from_bytes(&GATEWAY_ADDRESS).unwrap();
        assert![is_enshrined(&contract)];
        assert![contract.to_base58_check().as_str() == GATEWAY_KT1];
        assert![from_kt1(&contract) == Some(EnshrinedContracts::TezosXGateway)];
    }

    /// The Tezos-side gateway milligas surcharges must equal their canonical
    /// EVM-side base cost (`tezosx_constants`, the single source both runtimes
    /// derive from) converted by `EVM_GAS_TO_MILLIGAS`. Regression guard for
    /// L2-1726: these were stale `×100`-era literals after the coefficient
    /// dropped to 22, over-charging a Tezos-originated CRAC. Referencing the
    /// shared base constants (not a re-typed literal) means the test fails if
    /// a milligas mirror is ever hardcoded again or an EVM base cost is bumped
    /// without the Michelson side following.
    #[test]
    fn test_gateway_milligas_surcharges_mirror_evm() {
        let coeff = tezosx_constants::EVM_GAS_TO_MILLIGAS;
        assert_eq!(
            VALUE_TRANSFER_SURCHARGE_MILLIGAS,
            Milligas::new(tezosx_constants::VALUE_TRANSFER_SURCHARGE * coeff)
        );
        assert_eq!(
            DERIVE_ALIAS_MILLIGAS,
            Milligas::new(tezosx_constants::DERIVE_ALIAS_STRING_COST * coeff)
        );
        assert_eq!(
            TEZOSX_GATEWAY_PER_WORD_MILLIGAS,
            Milligas::new(tezosx_constants::RUNTIME_GATEWAY_PER_WORD_COST * coeff)
        );
    }

    #[test]
    fn test_compute_selector() {
        // keccak256("transfer(address,uint256)") starts with 0xa9059cbb
        let selector = compute_selector("transfer(address,uint256)");
        assert_eq!(selector, [0xa9, 0x05, 0x9c, 0xbb]);
    }

    #[test]
    fn test_dispatch_crac_call_passes_calldata() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let registry = MockRegistry::new("KT1_mock_alias".to_string());

        let source = AddressHash::from_bytes(&[
            0x00, 0x00, 0x6b, 0x82, 0x19, 0x8e, 0xb6, 0x4a, 0x5f, 0x10, 0x19, 0x24, 0x42,
            0x40, 0xe0, 0x7c, 0xb2, 0x85, 0x22, 0x76, 0xa0, 0x05,
        ])
        .unwrap();
        let dest = "0x1234567890123456789012345678901234567890";
        let method_sig = "transfer(address,uint256)";
        let abi_params = vec![0xAA, 0xBB, 0xCC, 0xDD];
        let amount = 500i64;

        let selector = compute_selector(method_sig);
        let mut calldata = Vec::with_capacity(4 + abi_params.len());
        calldata.extend_from_slice(&selector);
        calldata.extend_from_slice(&abi_params);

        let mut journal = TezosXJournal::new(
            CracId::new(1, 0),
            TezosXHashes::zero(),
            tezos_ethereum::block::BlockConstants::dummy(),
        );
        let mut ctx = MockCtx::new(&mut rk, &mut journal, &registry, source, amount);
        let result = dispatch_crac_call(
            &mut ctx,
            build_ethereum_request(dest, &calldata).unwrap(),
        );
        assert!(result.is_ok());

        let serve_calls = registry.serve_calls.borrow();
        assert_eq!(serve_calls.len(), 1);
        assert_eq!(
            serve_calls[0].uri().to_string(),
            format!("http://ethereum/{dest}")
        );
        assert_eq!(serve_calls[0].body(), &calldata);
        assert_eq!(
            serve_calls[0].headers().get(X_TEZOS_SENDER).unwrap(),
            "KT1_mock_alias"
        );
        assert_eq!(
            serve_calls[0].headers().get(X_TEZOS_SOURCE).unwrap(),
            "KT1_mock_alias"
        );
        assert_eq!(
            serve_calls[0].headers().get(X_TEZOS_AMOUNT).unwrap(),
            "0.0005"
        );
    }

    /// L2-1363: when servicing an inbound CRAC, the gateway forwards the
    /// carried originator alias (`crac_origin`) as the outbound source —
    /// not this runtime's null operation source — so `tx.origin` stays
    /// invariant across an `EVM -> Michelson -> EVM` round-trip. Here the
    /// mock has no classification record, so the originator resolves
    /// `Native` and we assert the source-side `ensure_alias` call carries
    /// the originator KT1's own address (rather than `MockCtx::source()`,
    /// the null `tz1KqTp...`). In production that originator alias is an
    /// EVM alias and resolves back to the EOA via
    /// `RoutingDecision::RoundTrip` (see
    /// `routing_returns_round_trip_for_matching_alias` and the
    /// TezosX-context classification tests). Reverting the fix forwards
    /// the null operation source, failing the assertion.
    #[test]
    fn test_dispatch_crac_call_forwards_crac_origin_as_source() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let registry = MockRegistry::new("KT1_mock_alias".to_string());

        // Immediate caller (sender), distinct from the originator.
        let sender = AddressHash::Kt1(ContractKt1Hash::from([0xAA; 20]));
        // Originator alias carried on the inbound CRAC (`alias(E_0)`): a KT1.
        let crac_origin_kt1 = ContractKt1Hash::from([0x42; 20]);

        let mut journal = TezosXJournal::new(
            CracId::new(1, 0),
            TezosXHashes::zero(),
            tezos_ethereum::block::BlockConstants::dummy(),
        );
        let mut ctx = MockCtx::new(&mut rk, &mut journal, &registry, sender, 0);
        ctx.crac_origin = Some(tezos_protocol::contract::Contract::Originated(
            crac_origin_kt1.clone(),
        ));

        let dest = "0x1234567890123456789012345678901234567890";
        dispatch_crac_call(&mut ctx, build_ethereum_request(dest, &[]).unwrap()).unwrap();

        let expected_source = AddressHash::Kt1(crac_origin_kt1.clone()).to_base58_check();
        let native_addrs: Vec<String> = registry
            .ensure_alias_calls
            .borrow()
            .iter()
            .map(|(info, _)| info.native_address.clone())
            .collect();
        assert!(
            native_addrs.contains(&expected_source),
            "source alias must be derived from crac_origin {expected_source}, got {native_addrs:?}"
        );
        assert!(
            !native_addrs.iter().any(|a| a.starts_with("tz1KqTp")),
            "the null operation source must not be forwarded when crac_origin is set: {native_addrs:?}"
        );
    }

    #[test]
    fn test_tezosx_transfer_creates_alias_when_absent() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let registry = MockRegistry::new("KT1_mock_alias".to_string());

        // tz1VSUr8wwNhLAzempoch5d6hLRiTh8Cjcjb as AddressHash
        let source = AddressHash::from_bytes(&[
            0x00, 0x00, 0x6b, 0x82, 0x19, 0x8e, 0xb6, 0x4a, 0x5f, 0x10, 0x19, 0x24, 0x42,
            0x40, 0xe0, 0x7c, 0xb2, 0x85, 0x22, 0x76, 0xa0, 0x05,
        ])
        .unwrap();
        let dest = "0x1234567890123456789012345678901234567890";
        let amount = 1000u64;

        let mut journal = TezosXJournal::new(
            CracId::new(1, 0),
            TezosXHashes::zero(),
            tezos_ethereum::block::BlockConstants::dummy(),
        );
        let mut ctx =
            MockCtx::new(&mut rk, &mut journal, &registry, source, amount as i64);
        let result =
            dispatch_crac_call(&mut ctx, build_ethereum_request(dest, &[]).unwrap());
        assert!(result.is_ok());

        // Verify ensure_alias was called for both sender and source
        let alias_calls = registry.ensure_alias_calls.borrow();
        assert_eq!(alias_calls.len(), 2);
        assert_eq!(alias_calls[0].1, RuntimeId::Ethereum);
        assert_eq!(alias_calls[1].1, RuntimeId::Ethereum);

        // Verify serve was called with correct URL and headers
        let serve_calls = registry.serve_calls.borrow();
        assert_eq!(serve_calls.len(), 1);
        assert_eq!(
            serve_calls[0].uri().to_string(),
            format!("http://ethereum/{dest}")
        );
        assert_eq!(serve_calls[0].method(), http::Method::POST);
    }

    #[test]
    fn test_tezosx_transfer_calls_ensure_alias_per_transfer() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let registry = MockRegistry::new("KT1_mock_alias".to_string());

        let source = AddressHash::from_bytes(&[
            0x00, 0x00, 0x6b, 0x82, 0x19, 0x8e, 0xb6, 0x4a, 0x5f, 0x10, 0x19, 0x24, 0x42,
            0x40, 0xe0, 0x7c, 0xb2, 0x85, 0x22, 0x76, 0xa0, 0x05,
        ])
        .unwrap();
        let dest = "0x1234567890123456789012345678901234567890";
        let amount = 1000i64;

        let mut journal = TezosXJournal::new(
            CracId::new(1, 0),
            TezosXHashes::zero(),
            tezos_ethereum::block::BlockConstants::dummy(),
        );
        let mut ctx = MockCtx::new(&mut rk, &mut journal, &registry, source, amount);

        // First transfer creates aliases (sender + source)
        let result1 =
            dispatch_crac_call(&mut ctx, build_ethereum_request(dest, &[]).unwrap());
        assert!(result1.is_ok());

        // Second transfer calls ensure_alias again. Dedup is the
        // responsibility of ensure_alias itself (Branch 1: returns
        // early when the alias account is already classified) — it
        // is no longer the resolver's concern.
        let result2 =
            dispatch_crac_call(&mut ctx, build_ethereum_request(dest, &[]).unwrap());
        assert!(result2.is_ok());

        let alias_calls = registry.ensure_alias_calls.borrow();
        assert_eq!(alias_calls.len(), 4);

        let serve_calls = registry.serve_calls.borrow();
        assert_eq!(serve_calls.len(), 2);
    }

    #[test]
    fn test_alias_generation_consumes_gas() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let registry = MockRegistry::new("KT1_mock_alias".to_string());

        let source = AddressHash::from_bytes(&[
            0x00, 0x00, 0x6b, 0x82, 0x19, 0x8e, 0xb6, 0x4a, 0x5f, 0x10, 0x19, 0x24, 0x42,
            0x40, 0xe0, 0x7c, 0xb2, 0x85, 0x22, 0x76, 0xa0, 0x05,
        ])
        .unwrap();
        let dest = "0x1234567890123456789012345678901234567890";
        let amount = 500i64;

        let mut journal = TezosXJournal::mock(RuntimeId::Ethereum);
        let mut ctx = MockCtx::new(&mut rk, &mut journal, &registry, source, amount);

        let gas_before = ctx.operation_gas().remaining.milligas().unwrap();
        let result =
            dispatch_crac_call(&mut ctx, build_ethereum_request(dest, &[]).unwrap());
        assert!(result.is_ok());
        let gas_after = ctx.operation_gas().remaining.milligas().unwrap();

        // Gas should have been consumed for alias generation (2 aliases).
        // Each new alias costs EVM_ALIAS_GENERATION_MILLIGAS.
        assert!(gas_before > gas_after);
        let consumed = u64::from(gas_before - gas_after);
        // At minimum, 2 alias resolutions were charged
        assert!(
            consumed >= u64::from(2 * Milligas::from(ALIAS_LOOKUP_COST)),
            "Expected at least {} milligas consumed for 2 alias generations, got {}",
            u64::from(2 * Milligas::from(ALIAS_LOOKUP_COST)),
            consumed
        );
    }

    // An alias creation that runs out of gas used the whole budget it was
    // given: the call is charged for it, not only for the lookups done
    // before, so that the failed attempt can't be repeated for cheap.
    // `calls_before_out_of_gas` picks the sender alias (0) or the source
    // alias (1), which resolve one after the other.
    fn dispatch_with_alias_creation_out_of_gas(calls_before_out_of_gas: usize) {
        let mut host = MockKernelHost::default();
        let registry = MockRegistry::new("KT1_mock_alias".to_string())
            .with_alias_creation_out_of_gas_after(calls_before_out_of_gas);

        let source = AddressHash::from_bytes(&[
            0x00, 0x00, 0x6b, 0x82, 0x19, 0x8e, 0xb6, 0x4a, 0x5f, 0x10, 0x19, 0x24, 0x42,
            0x40, 0xe0, 0x7c, 0xb2, 0x85, 0x22, 0x76, 0xa0, 0x05,
        ])
        .unwrap();
        let dest = "0x1234567890123456789012345678901234567890";

        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let mut journal = TezosXJournal::mock(RuntimeId::Ethereum);
        let mut ctx = MockCtx::new(&mut rk, &mut journal, &registry, source, 500);

        let err =
            dispatch_crac_call(&mut ctx, build_ethereum_request(dest, &[]).unwrap())
                .unwrap_err();
        assert!(
            matches!(err, CracError::Operation(TransferError::OutOfGas(_))),
            "{err}"
        );
        assert_eq!(ctx.operation_gas().remaining.milligas(), Some(0));
        assert_eq!(
            registry.ensure_alias_calls.borrow().len(),
            calls_before_out_of_gas
        );
    }

    #[test]
    fn test_sender_alias_out_of_gas_is_charged_the_whole_budget() {
        dispatch_with_alias_creation_out_of_gas(0)
    }

    #[test]
    fn test_source_alias_out_of_gas_is_charged_the_whole_budget() {
        dispatch_with_alias_creation_out_of_gas(1)
    }

    #[test]
    fn test_alias_lookup_cost_caps_per_transfer() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let registry = MockRegistry::new("KT1_mock_alias".to_string());

        let source = AddressHash::from_bytes(&[
            0x00, 0x00, 0x6b, 0x82, 0x19, 0x8e, 0xb6, 0x4a, 0x5f, 0x10, 0x19, 0x24, 0x42,
            0x40, 0xe0, 0x7c, 0xb2, 0x85, 0x22, 0x76, 0xa0, 0x05,
        ])
        .unwrap();
        let dest = "0x1234567890123456789012345678901234567890";
        let amount = 500i64;

        let mut journal = TezosXJournal::mock(RuntimeId::Ethereum);
        let mut ctx = MockCtx::new(&mut rk, &mut journal, &registry, source, amount);

        let result1 =
            dispatch_crac_call(&mut ctx, build_ethereum_request(dest, &[]).unwrap());
        assert!(result1.is_ok());
        let gas_after_first = ctx.operation_gas().remaining.milligas().unwrap();

        // Second call: ensure_alias is invoked again but its idempotent
        // Branch 1 returns gas_remaining unchanged. The fixed cost
        // bounds the per-transfer overhead.
        let result2 =
            dispatch_crac_call(&mut ctx, build_ethereum_request(dest, &[]).unwrap());
        assert!(result2.is_ok());
        let gas_after_second = ctx.operation_gas().remaining.milligas().unwrap();

        let second_call_cost = u64::from(gas_after_first - gas_after_second);
        let expected_max = u64::from(
            2 * Milligas::from(ALIAS_LOOKUP_COST) + VALUE_TRANSFER_SURCHARGE_MILLIGAS,
        );
        assert!(
            second_call_cost <= expected_max,
            "Second call consumed {second_call_cost} milligas, expected at most \
             {expected_max} (two alias lookups plus value transfer surcharge)",
        );
    }

    /// Helper to build a Micheline call value:
    /// Pair(String(url), Pair(Seq(headers), Pair(Bytes(body), Int(method))))
    pub(crate) fn build_http_call_micheline<'a>(
        arena: &'a typed_arena::Arena<Micheline<'a>>,
        url: &str,
        headers: &[(&str, &str)],
        body: &[u8],
        method: i64,
    ) -> Micheline<'a> {
        let mut gas = Gas::default();
        let header_pairs: Vec<Micheline<'a>> = headers
            .iter()
            .map(|(name, value)| {
                Micheline::prim2(
                    arena,
                    Prim::Pair,
                    name.to_string().into(),
                    value.to_string().into(),
                    &mut gas,
                )
                .unwrap()
            })
            .collect();
        // Finished `Vec`; see Note: alloc_extend.
        #[allow(clippy::disallowed_methods)]
        let headers_seq = Micheline::Seq(arena.alloc_extend(header_pairs));
        let method_callback = Micheline::prim2(
            arena,
            Prim::Pair,
            num_bigint::BigInt::from(method).into(),
            Micheline::prim0(Prim::None, &mut gas).unwrap(),
            &mut gas,
        )
        .unwrap();
        let body_method_callback = Micheline::prim2(
            arena,
            Prim::Pair,
            body.to_vec().into(),
            method_callback,
            &mut gas,
        )
        .unwrap();
        let inner_pair = Micheline::prim2(
            arena,
            Prim::Pair,
            headers_seq,
            body_method_callback,
            &mut gas,
        )
        .unwrap();
        Micheline::prim2(
            arena,
            Prim::Pair,
            url.to_string().into(),
            inner_pair,
            &mut gas,
        )
        .unwrap()
    }

    /// Typecheck a Micheline call value into a TypedValue.
    ///
    /// Owns its own journal/registry — typechecking only needs the
    /// trait bounds, not the values, so they're scoped to this call
    /// and dropped before the result returns.
    fn typecheck_call<'a>(
        value: &Micheline<'a>,
        rk: &mut MockRuntimeKeyspaces<'_>,
    ) -> Result<TypedValue<'a>, TransferError> {
        let source = AddressHash::Kt1(ContractKt1Hash::from([0u8; 20]));
        let mut journal = TezosXJournal::new(
            CracId::new(1, 0),
            TezosXHashes::zero(),
            tezos_ethereum::block::BlockConstants::dummy(),
        );
        let registry = MockRegistry::new("KT1_mock_alias".to_string());
        let mut ctx = MockCtx::new(rk, &mut journal, &registry, source, 0);
        typecheck_entrypoint_value(
            EnshrinedContracts::TezosXGateway,
            &Entrypoint::try_from("call").unwrap(),
            value,
            &mut ctx,
        )
    }

    #[test]
    fn test_http_call_parses_valid_parameters() {
        let arena = typed_arena::Arena::new();
        let value = build_http_call_micheline(
            &arena,
            "http://michelson/KT1abc/transfer",
            &[],
            &[0x01, 0x02],
            1,
        );
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let typed = typecheck_call(&value, &mut rk).unwrap();
        let (request, _) = extract_http_call_request(typed).unwrap();
        assert_eq!(request.uri(), "http://michelson/KT1abc/transfer");
        assert_eq!(request.method(), http::Method::POST);
        assert!(request.headers().is_empty());
        assert_eq!(request.body(), &vec![0x01, 0x02]);
    }

    #[test]
    fn test_http_call_empty_headers() {
        let arena = typed_arena::Arena::new();
        let value =
            build_http_call_micheline(&arena, "http://michelson/KT1abc", &[], &[], 0);
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let typed = typecheck_call(&value, &mut rk).unwrap();
        let (request, _) = extract_http_call_request(typed).unwrap();
        assert_eq!(request.uri(), "http://michelson/KT1abc");
        assert_eq!(request.method(), http::Method::GET);
        assert!(request.headers().is_empty());
        assert!(request.body().is_empty());
    }

    #[test]
    fn test_http_call_rejects_user_supplied_headers() {
        let arena = typed_arena::Arena::new();
        let value = build_http_call_micheline(
            &arena,
            "http://michelson/KT1abc",
            &[("Content-Type", "application/micheline")],
            &[0xDE, 0xAD],
            1,
        );
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let typed = typecheck_call(&value, &mut rk).unwrap();
        let err = extract_http_call_request(typed).unwrap_err();
        assert!(
            err.to_string().contains("headers are not supported"),
            "unexpected error: {err}"
        );
    }

    #[test]
    fn test_http_call_malformed_parameters() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let result = typecheck_call(
            &Micheline::String("not a valid http_call".to_string()),
            &mut rk,
        );
        assert!(result.is_err());
    }

    #[test]
    fn test_inject_context_headers_raw_sets_values() {
        let mut headers = http::HeaderMap::new();
        let crac_id = CracId::new(0, 5).to_string();
        inject_context_headers_raw(
            &mut headers,
            "sender_alias",
            "source_alias",
            RuntimeId::Tezos,
            Mutez::try_from(42u64).unwrap(), // 42 mutez = 0.000042 TEZ
            tezosx_interfaces::Gas::new(1000, RuntimeId::Tezos),
            1700000000u64,
            5,
            &crac_id,
            0,
        )
        .unwrap();
        assert_eq!(headers.get("X-Tezos-Sender").unwrap(), "sender_alias");
        assert_eq!(headers.get("X-Tezos-Source").unwrap(), "source_alias");
        assert_eq!(
            headers.get("X-Tezos-Source-Runtime").unwrap(),
            u8::from(RuntimeId::Tezos).to_string().as_str()
        );
        assert_eq!(headers.get("X-Tezos-Amount").unwrap(), "0.000042");
        assert_eq!(headers.get("X-Tezos-Gas-Limit").unwrap(), "1000");
        assert_eq!(headers.get("X-Tezos-Timestamp").unwrap(), "1700000000");
        assert_eq!(headers.get("X-Tezos-Block-Number").unwrap(), "5");
        assert_eq!(headers.get("X-Tezos-Cross-Runtime-Call-Id").unwrap(), "0-5");
    }

    /// Non-zero `crac_depth` materialises on the outgoing header.
    /// Receiving runtimes parse it into `TransactionOrigin::call_depth`
    /// (EVM) or `OperationCtx::crac_chain_depth` (Michelson); seeing
    /// the value round-trip through the header is the wire-level
    /// guarantee.
    #[test]
    fn test_inject_context_headers_raw_writes_nonzero_crac_depth() {
        let mut headers = http::HeaderMap::new();
        let crac_id = CracId::new(0, 0).to_string();
        inject_context_headers_raw(
            &mut headers,
            "sender_alias",
            "source_alias",
            RuntimeId::Tezos,
            Mutez::ZERO,
            tezosx_interfaces::Gas::new(0, RuntimeId::Tezos),
            0,
            0,
            &crac_id,
            7,
        )
        .unwrap();
        assert_eq!(
            headers.get("X-Tezos-Cross-Runtime-Call-Depth").unwrap(),
            "7"
        );
    }

    #[test]
    fn test_inject_context_headers_raw_overwrites_existing() {
        let mut headers = http::HeaderMap::new();
        headers.insert(
            http::header::HeaderName::from_static("x-tezos-sender"),
            "old-value".parse().unwrap(),
        );
        let crac_id = CracId::new(0, 0).to_string();
        inject_context_headers_raw(
            &mut headers,
            "new_alias",
            "source_alias",
            RuntimeId::Tezos,
            Mutez::ZERO,
            tezosx_interfaces::Gas::new(0, RuntimeId::Tezos),
            0u64,
            0,
            &crac_id,
            0,
        )
        .unwrap();
        assert_eq!(headers.get("X-Tezos-Sender").unwrap(), "new_alias");
    }

    #[test]
    fn test_build_http_request_rejects_x_tezos_headers() {
        let headers = vec![("X-Tezos-Sender".to_string(), "attacker".to_string())];
        let err =
            build_http_request("http://michelson/KT1abc", &headers, &[], 0u32.into())
                .unwrap_err();
        assert!(
            err.to_string().contains("X-Tezos-"),
            "error should mention the header name: {err}"
        );
    }

    #[test]
    fn test_build_http_request_rejects_x_tezos_headers_case_insensitive() {
        let headers = vec![("x-tezos-amount".to_string(), "999".to_string())];
        assert!(build_http_request(
            "http://michelson/KT1abc",
            &headers,
            &[],
            0u32.into()
        )
        .is_err());
    }

    // --- Cross-runtime call: amount edge cases ---

    #[test]
    fn test_cross_runtime_call_zero_amount() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let registry = MockRegistry::new("KT1_mock_alias".to_string());

        let source = AddressHash::from_bytes(&[
            0x00, 0x00, 0x6b, 0x82, 0x19, 0x8e, 0xb6, 0x4a, 0x5f, 0x10, 0x19, 0x24, 0x42,
            0x40, 0xe0, 0x7c, 0xb2, 0x85, 0x22, 0x76, 0xa0, 0x05,
        ])
        .unwrap();
        let dest = "0x1234567890123456789012345678901234567890";
        let amount = 0i64;

        let mut journal = TezosXJournal::new(
            CracId::new(1, 0),
            TezosXHashes::zero(),
            tezos_ethereum::block::BlockConstants::dummy(),
        );
        let mut ctx = MockCtx::new(&mut rk, &mut journal, &registry, source, amount);
        let result =
            dispatch_crac_call(&mut ctx, build_ethereum_request(dest, &[]).unwrap());
        assert!(result.is_ok());

        let serve_calls = registry.serve_calls.borrow();
        assert_eq!(serve_calls.len(), 1);
        assert_eq!(serve_calls[0].headers().get(X_TEZOS_AMOUNT).unwrap(), "0");
    }

    #[test]
    fn test_cross_runtime_call_negative_amount_rejected() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let registry = MockRegistry::new("KT1_mock_alias".to_string());

        let source = AddressHash::from_bytes(&[
            0x00, 0x00, 0x6b, 0x82, 0x19, 0x8e, 0xb6, 0x4a, 0x5f, 0x10, 0x19, 0x24, 0x42,
            0x40, 0xe0, 0x7c, 0xb2, 0x85, 0x22, 0x76, 0xa0, 0x05,
        ])
        .unwrap();
        let dest = "0x1234567890123456789012345678901234567890";
        let amount = -1i64;

        let mut journal = TezosXJournal::new(
            CracId::new(1, 0),
            TezosXHashes::zero(),
            tezos_ethereum::block::BlockConstants::dummy(),
        );
        let mut ctx = MockCtx::new(&mut rk, &mut journal, &registry, source, amount);
        let result =
            dispatch_crac_call(&mut ctx, build_ethereum_request(dest, &[]).unwrap());
        assert!(result.is_err());
        let err = result.unwrap_err();
        assert!(
            err.to_string().contains("Negative amount"),
            "error should mention negative amount: {err}"
        );
    }

    // ── CRAC ID and event tests ─────────────────────────────────────────

    /// Outgoing CRAC via the generic %call entrypoint: the gateway
    /// dispatches the call to the EVM runtime.  CRAC events are emitted
    /// by the incoming receipt builder, not by the gateway itself.
    #[test]
    fn test_outgoing_crac_via_call_entrypoint() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let generated_alias = "KT1_mock_alias".to_string();
        let registry = MockRegistry::new(generated_alias);

        let source = AddressHash::from_bytes(&[
            0x00, 0x00, 0x6b, 0x82, 0x19, 0x8e, 0xb6, 0x4a, 0x5f, 0x10, 0x19, 0x24, 0x42,
            0x40, 0xe0, 0x7c, 0xb2, 0x85, 0x22, 0x76, 0xa0, 0x05,
        ])
        .unwrap();
        let dest = "0x1234567890123456789012345678901234567890";
        let amount = 100_000_000i64; // 100 tez in mutez

        let mut journal = TezosXJournal::new(
            CracId::new(1, 0),
            TezosXHashes::zero(),
            tezos_ethereum::block::BlockConstants::dummy(),
        );
        let mut ctx = MockCtx::new(&mut rk, &mut journal, &registry, source, amount);

        let entrypoint = Entrypoint::try_from("call").unwrap();
        let arena = typed_arena::Arena::new();
        let value = build_http_call_micheline(
            &arena,
            &format!("http://ethereum/{dest}"),
            &[],
            &[],
            1,
        );

        let result = execute_enshrined_contract(
            EnshrinedContracts::TezosXGateway,
            &entrypoint,
            value,
            &mut ctx,
        );
        assert!(
            result.is_ok(),
            "execute_enshrined_contract failed: {result:?}"
        );

        // Gateway does not emit CRAC events itself; they are produced
        // by the incoming receipt builder on the receiving runtime.
        let internal_ops = result.unwrap();
        assert!(
            internal_ops.is_empty(),
            "gateway should not emit internal ops"
        );
    }

    /// Same-runtime NAC via %call: a `http://tezos/...` target is refused
    /// before the call is dispatched. Michelson has no way to catch this, so
    /// the refusal backtracks the whole manager operation.
    ///
    /// Driven for both methods — GET (view) and POST (entrypoint) — because
    /// the guard sits ahead of the method split and must not let either
    /// through. This is the end-to-end coverage for the GET arm: the tezt
    /// counterpart only drives POST, since the Michelson bridge script
    /// hardcodes the method.
    #[test]
    fn test_same_runtime_nac_via_call_entrypoint_is_refused() {
        for method in [0i64, 1i64] {
            let mut host = MockKernelHost::default();
            let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
            let registry = MockRegistry::new("KT1_mock_alias".to_string());

            let source = AddressHash::from_bytes(&[
                0x00, 0x00, 0x6b, 0x82, 0x19, 0x8e, 0xb6, 0x4a, 0x5f, 0x10, 0x19, 0x24,
                0x42, 0x40, 0xe0, 0x7c, 0xb2, 0x85, 0x22, 0x76, 0xa0, 0x05,
            ])
            .unwrap();
            let dest = "KT1BEqzn5Wx8uJrZNvuS9DVHmLvG9td3fDLi";

            let mut journal = TezosXJournal::new(
                CracId::new(1, 0),
                TezosXHashes::zero(),
                tezos_ethereum::block::BlockConstants::dummy(),
            );
            let mut ctx =
                MockCtx::new(&mut rk, &mut journal, &registry, source, 100_000_000);

            let entrypoint = Entrypoint::try_from("call").unwrap();
            let arena = typed_arena::Arena::new();
            let value = build_http_call_micheline(
                &arena,
                &format!("http://tezos/{dest}/run"),
                &[],
                &[],
                method,
            );

            let result = execute_enshrined_contract(
                EnshrinedContracts::TezosXGateway,
                &entrypoint,
                value,
                &mut ctx,
            );
            let err = match result {
                Ok(ops) => panic!(
                    "method {method}: a Michelson target must be refused, \
                     but the call was dispatched and returned {ops:?}"
                ),
                Err(err) => err,
            };
            assert!(
                err.to_string().contains(ERR_SAME_RUNTIME_NAC),
                "method {method}: error should be the same-runtime refusal: {err}"
            );
        }
    }

    /// The legacy %default (simple transfer) entrypoint was removed:
    /// dispatching it must fail with an unknown-entrypoint error.
    #[test]
    fn test_default_entrypoint_is_rejected() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let registry = MockRegistry::new("KT1_mock_alias".to_string());

        let source = AddressHash::from_bytes(&[
            0x00, 0x00, 0x6b, 0x82, 0x19, 0x8e, 0xb6, 0x4a, 0x5f, 0x10, 0x19, 0x24, 0x42,
            0x40, 0xe0, 0x7c, 0xb2, 0x85, 0x22, 0x76, 0xa0, 0x05,
        ])
        .unwrap();

        let mut journal = TezosXJournal::new(
            CracId::new(1, 0),
            TezosXHashes::zero(),
            tezos_ethereum::block::BlockConstants::dummy(),
        );
        let mut ctx = MockCtx::new(&mut rk, &mut journal, &registry, source, 100_000_000);

        let result = execute_enshrined_contract(
            EnshrinedContracts::TezosXGateway,
            &Entrypoint::default(),
            Micheline::String("0x1234567890123456789012345678901234567890".into()),
            &mut ctx,
        );
        assert!(result.is_err());
        let err = result.unwrap_err();
        assert!(
            err.to_string().contains("Unknown entrypoint"),
            "error should mention unknown entrypoint: {err}"
        );
    }

    /// Outgoing CRAC via "call_evm" entrypoint: same behavior — the
    /// gateway dispatches the call without emitting events.
    #[test]
    fn test_outgoing_crac_via_call_evm_entrypoint() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let generated_alias = "KT1_mock_alias".to_string();
        let registry = MockRegistry::new(generated_alias);

        let source = AddressHash::from_bytes(&[
            0x00, 0x00, 0x6b, 0x82, 0x19, 0x8e, 0xb6, 0x4a, 0x5f, 0x10, 0x19, 0x24, 0x42,
            0x40, 0xe0, 0x7c, 0xb2, 0x85, 0x22, 0x76, 0xa0, 0x05,
        ])
        .unwrap();
        let amount = 50_000_000i64;

        let mut journal = TezosXJournal::new(
            CracId::new(1, 0),
            TezosXHashes::zero(),
            tezos_ethereum::block::BlockConstants::dummy(),
        );
        let mut ctx = MockCtx::new(&mut rk, &mut journal, &registry, source, amount);
        let mut gas = Gas::default();

        let arena = typed_arena::Arena::new();
        let dest = "0x1234567890123456789012345678901234567890";
        let method_sig = "transfer(address,uint256)";
        let abi_params: Vec<u8> = vec![0xAA; 64];

        let value = Micheline::prim2(
            &arena,
            Prim::Pair,
            Micheline::String(dest.to_string()),
            Micheline::prim2(
                &arena,
                Prim::Pair,
                Micheline::String(method_sig.to_string()),
                Micheline::prim2(
                    &arena,
                    Prim::Pair,
                    Micheline::Bytes(abi_params),
                    Micheline::prim0(Prim::None, &mut gas).unwrap(),
                    &mut gas,
                )
                .unwrap(),
                &mut gas,
            )
            .unwrap(),
            &mut gas,
        )
        .unwrap();

        let entrypoint = Entrypoint::try_from("call_evm").unwrap();
        let result = execute_enshrined_contract(
            EnshrinedContracts::TezosXGateway,
            &entrypoint,
            value,
            &mut ctx,
        );
        assert!(result.is_ok(), "call_evm entrypoint failed: {result:?}");

        let internal_ops = result.unwrap();
        assert!(
            internal_ops.is_empty(),
            "gateway should not emit internal ops"
        );
    }

    #[test]
    fn test_cross_runtime_call_non_success_response() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let registry = MockRegistry::new("KT1_mock_alias")
            .with_serve_response(500, b"internal server error".to_vec());

        let source = AddressHash::from_bytes(&[
            0x00, 0x00, 0x6b, 0x82, 0x19, 0x8e, 0xb6, 0x4a, 0x5f, 0x10, 0x19, 0x24, 0x42,
            0x40, 0xe0, 0x7c, 0xb2, 0x85, 0x22, 0x76, 0xa0, 0x05,
        ])
        .unwrap();
        let dest = "0x1234567890123456789012345678901234567890";
        let amount = 100i64;
        let mut journal = TezosXJournal::new(
            CracId::new(1, 0),
            TezosXHashes::zero(),
            tezos_ethereum::block::BlockConstants::dummy(),
        );
        let mut ctx = MockCtx::new(&mut rk, &mut journal, &registry, source, amount);
        let result =
            dispatch_crac_call(&mut ctx, build_ethereum_request(dest, &[]).unwrap());
        assert!(result.is_err());
        let err = result.unwrap_err();
        assert!(
            err.to_string().contains("500"),
            "error should contain status code: {err}"
        );
    }

    #[test]
    fn test_cross_runtime_call_400_response() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let registry = MockRegistry::new("KT1_mock_alias")
            .with_serve_response(400, b"bad request".to_vec());

        let source = AddressHash::from_bytes(&[
            0x00, 0x00, 0x6b, 0x82, 0x19, 0x8e, 0xb6, 0x4a, 0x5f, 0x10, 0x19, 0x24, 0x42,
            0x40, 0xe0, 0x7c, 0xb2, 0x85, 0x22, 0x76, 0xa0, 0x05,
        ])
        .unwrap();
        let dest = "0x1234567890123456789012345678901234567890";

        let mut journal = TezosXJournal::new(
            CracId::new(1, 0),
            TezosXHashes::zero(),
            tezos_ethereum::block::BlockConstants::dummy(),
        );
        let mut ctx = MockCtx::new(&mut rk, &mut journal, &registry, source, 0);
        let result =
            dispatch_crac_call(&mut ctx, build_ethereum_request(dest, &[]).unwrap());
        assert!(result.is_err());
        let err = result.unwrap_err();
        assert!(
            err.to_string().contains("bad request"),
            "error should contain response body: {err}"
        );
    }

    #[test]
    fn test_cross_runtime_call_429_is_out_of_gas() {
        let response = http::Response::builder()
            .status(429)
            .body(b"OOG".to_vec())
            .unwrap();
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let registry = MockRegistry::new("KT1_mock_alias");
        let mut journal = TezosXJournal::new(
            CracId::new(1, 0),
            TezosXHashes::zero(),
            tezos_ethereum::block::BlockConstants::dummy(),
        );
        let mut ctx = MockCtx::new(
            &mut rk,
            &mut journal,
            &registry,
            AddressHash::from_bytes(&[0u8; 22]).unwrap(),
            0,
        );
        ctx.operation_gas =
            crate::gas::TezlinkOperationGas::start_milligas(1_000_000).unwrap();
        let err = classify_and_charge_crac_response(response, &mut ctx).unwrap_err();
        assert!(
            matches!(err, CracError::Operation(TransferError::OutOfGas(OutOfGas))),
            "429 must map to a typed OutOfGas, got {err:?}"
        );
    }

    // The 4xx path charges the per-byte payload surcharge for the
    // response body, symmetrically with the success path, so the
    // attacker-controlled body that lands in the failed CRAC receipt is
    // metered (and thus gas-bounded) rather than copied in for free.
    #[test]
    fn test_cross_runtime_4xx_body_is_charged() {
        let body_len = 1_000;
        let response = http::Response::builder()
            .status(400)
            .body(vec![b'A'; body_len])
            .unwrap();
        // No callee-gas header, so the only charge is the body surcharge:
        // body_len * PERSISTED_ERROR_PER_BYTE_MILLIGAS (persisted-error bound).
        let start = 10_000_000;
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let registry = MockRegistry::new("KT1_mock_alias");
        let mut journal = TezosXJournal::new(
            CracId::new(1, 0),
            TezosXHashes::zero(),
            tezos_ethereum::block::BlockConstants::dummy(),
        );
        let mut ctx = MockCtx::new(
            &mut rk,
            &mut journal,
            &registry,
            AddressHash::from_bytes(&[0u8; 22]).unwrap(),
            0,
        );
        ctx.operation_gas =
            crate::gas::TezlinkOperationGas::start_milligas(start).unwrap();
        let _ = classify_and_charge_crac_response(response, &mut ctx).unwrap_err();
        let expected_charge =
            u64::from((body_len as u64) * PERSISTED_ERROR_PER_BYTE_MILLIGAS);
        let remaining = ctx.operation_gas.remaining.milligas().unwrap() as u64;
        assert_eq!(
            remaining,
            start - expected_charge,
            "4xx body must be charged at the persisted-error per-byte rate"
        );
    }

    // `from_utf8_lossy` expands each invalid byte to U+FFFD (3 bytes), and
    // it is the decoded string — not the raw body — that is persisted in
    // the receipt. The charge must therefore track the decoded length so
    // an all-invalid-bytes body cannot be persisted under-metered.
    #[test]
    fn test_cross_runtime_4xx_charges_decoded_length() {
        let body = vec![0xFF_u8; 100]; // every byte is invalid UTF-8
        let response = http::Response::builder()
            .status(400)
            .body(body.clone())
            .unwrap();
        let start = 10_000_000;
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let registry = MockRegistry::new("KT1_mock_alias");
        let mut journal = TezosXJournal::new(
            CracId::new(1, 0),
            TezosXHashes::zero(),
            tezos_ethereum::block::BlockConstants::dummy(),
        );
        let mut ctx = MockCtx::new(
            &mut rk,
            &mut journal,
            &registry,
            AddressHash::from_bytes(&[0u8; 22]).unwrap(),
            0,
        );
        ctx.operation_gas =
            crate::gas::TezlinkOperationGas::start_milligas(start).unwrap();
        let err = classify_and_charge_crac_response(response, &mut ctx).unwrap_err();
        let CracError::Operation(TransferError::GatewayError(msg)) = err else {
            panic!("4xx must map to a GatewayError, got {err:?}");
        };
        let decoded_len = String::from_utf8_lossy(&body).len();
        assert!(decoded_len > body.len(), "lossy must expand invalid bytes");
        let expected_charge =
            u64::from((decoded_len as u64) * PERSISTED_ERROR_PER_BYTE_MILLIGAS);
        let remaining = ctx.operation_gas.remaining.milligas().unwrap() as u64;
        assert_eq!(
            remaining,
            start - expected_charge,
            "charge must track the decoded (persisted) length, not the raw body"
        );
        // The decoded body is what lands in the persisted error string.
        assert!(
            msg.len() >= decoded_len,
            "decoded body must be present in the error: {msg}"
        );
    }

    /// `inject_context_headers` reads `delegated_storage_cost` on every
    /// `ensure_alias` return and accumulates each `Some(v)` into the
    /// caller frame. With both sender and source resolutions delegating
    /// the same `V`, the accumulator ends at `2 × V` (sender path is
    /// distinct from source path here because sender != source).
    #[test]
    fn test_dispatch_crac_call_accumulates_delegated_alias_storage_cost() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let registry = MockRegistry::new("KT1_mock_alias")
            .with_alias_delegated_storage_cost(Mutez::try_from(777u64).unwrap());
        let source = AddressHash::from_bytes(&[
            0x00, 0x00, 0x6b, 0x82, 0x19, 0x8e, 0xb6, 0x4a, 0x5f, 0x10, 0x19, 0x24, 0x42,
            0x40, 0xe0, 0x7c, 0xb2, 0x85, 0x22, 0x76, 0xa0, 0x05,
        ])
        .unwrap();
        let dest = "0x1234567890123456789012345678901234567890";
        let mut journal = TezosXJournal::new(
            CracId::new(1, 0),
            TezosXHashes::zero(),
            tezos_ethereum::block::BlockConstants::dummy(),
        );
        let mut ctx = MockCtx::new(&mut rk, &mut journal, &registry, source, 0);
        ctx.operation_gas = crate::gas::TezlinkOperationGas::start_milligas(
            tezosx_constants::MICHELSON_MAX_MILLIGAS_PER_OPERATION,
        )
        .unwrap();
        assert_eq!(ctx.delegated_storage_cost(), Mutez::ZERO);
        dispatch_crac_call(&mut ctx, build_ethereum_request(dest, &[]).unwrap())
            .expect("default MockRegistry serve must succeed");
        assert_eq!(
            ctx.delegated_storage_cost(),
            Mutez::try_from(2 * 777u64).unwrap(),
            "both sender and source alias materializations must accumulate"
        );
    }

    /// Symmetric guard: when the target runtime does NOT delegate
    /// (`delegated_storage_cost = None`), the accumulator stays at 0.
    /// Same fixture as the previous test, MockRegistry without the
    /// `with_alias_delegated_storage_cost` builder.
    #[test]
    fn test_dispatch_crac_call_no_accumulation_when_callee_absorbs() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let registry = MockRegistry::new("KT1_mock_alias");
        let source = AddressHash::from_bytes(&[
            0x00, 0x00, 0x6b, 0x82, 0x19, 0x8e, 0xb6, 0x4a, 0x5f, 0x10, 0x19, 0x24, 0x42,
            0x40, 0xe0, 0x7c, 0xb2, 0x85, 0x22, 0x76, 0xa0, 0x05,
        ])
        .unwrap();
        let dest = "0x1234567890123456789012345678901234567890";
        let mut journal = TezosXJournal::new(
            CracId::new(1, 0),
            TezosXHashes::zero(),
            tezos_ethereum::block::BlockConstants::dummy(),
        );
        let mut ctx = MockCtx::new(&mut rk, &mut journal, &registry, source, 0);
        ctx.operation_gas = crate::gas::TezlinkOperationGas::start_milligas(
            tezosx_constants::MICHELSON_MAX_MILLIGAS_PER_OPERATION,
        )
        .unwrap();
        dispatch_crac_call(&mut ctx, build_ethereum_request(dest, &[]).unwrap())
            .expect("default MockRegistry serve must succeed");
        assert_eq!(ctx.delegated_storage_cost(), Mutez::ZERO);
    }

    // The body surcharge on the 4xx path can itself exhaust gas; that must
    // surface as a catchable operation-level out-of-gas, never abort the
    // block, and never persist the oversized body.
    #[test]
    fn test_cross_runtime_4xx_body_charge_can_oog() {
        let response = http::Response::builder()
            .status(400)
            .body(vec![b'A'; 1_000_000])
            .unwrap();
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let registry = MockRegistry::new("KT1_mock_alias");
        let mut journal = TezosXJournal::new(
            CracId::new(1, 0),
            TezosXHashes::zero(),
            tezos_ethereum::block::BlockConstants::dummy(),
        );
        let mut ctx = MockCtx::new(
            &mut rk,
            &mut journal,
            &registry,
            AddressHash::from_bytes(&[0u8; 22]).unwrap(),
            0,
        );
        ctx.operation_gas =
            crate::gas::TezlinkOperationGas::start_milligas(1_000).unwrap();
        let err = classify_and_charge_crac_response(response, &mut ctx).unwrap_err();
        assert!(
            matches!(err, CracError::Operation(TransferError::OutOfGas(OutOfGas))),
            "4xx body charge exhaustion must map to a catchable OutOfGas, got {err:?}"
        );
    }

    // Drive `dispatch_staticcall_evm_get` against a mock EVM peer that
    // returns `status`. Alias resolution falls back to the deterministic
    // native path (empty host → no stored origin), so the test reaches
    // the response classifier with a generous gas budget.
    fn run_staticcall_evm_get(
        status: u16,
    ) -> Result<Option<Vec<u8>>, mir::interpreter::InterpretError> {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let registry = MockRegistry::new("KT1_mock_alias".to_string())
            .with_serve_response(status, b"body".to_vec());
        let mut journal = TezosXJournal::new(
            CracId::new(1, 0),
            TezosXHashes::zero(),
            tezos_ethereum::block::BlockConstants::dummy(),
        );
        let calling_kt1 = ContractKt1Hash::from([0u8; 20]);
        let source =
            PublicKeyHash::from_b58check("tz1KqTpEZ7Yob7QbPE4Hy4Wo8fHG8LhKxZSx").unwrap();
        let mut operation_gas =
            crate::gas::TezlinkOperationGas::start_milligas(100_000_000).unwrap();
        dispatch_staticcall_evm_get(
            &mut rk,
            &mut operation_gas,
            &registry,
            &mut journal,
            &calling_kt1,
            &source,
            "1",
            "0",
            "1",
            0,
            "0x1234567890123456789012345678901234567890",
            &[],
        )
    }

    // The view path is the issue's core: an EVM out-of-gas (429) must fail
    // closed with `OutOfGas` so the Michelson caller cannot mistake gas
    // exhaustion for an absent view via `IF_NONE` (L2-1457).
    #[test]
    fn test_staticcall_evm_429_is_out_of_gas() {
        let result = run_staticcall_evm_get(429);
        assert!(
            matches!(result, Err(mir::interpreter::InterpretError::OutOfGas)),
            "429 must surface as InterpretError::OutOfGas, got {result:?}"
        );
    }

    // A genuine 4xx ("view not found") must still collapse to `Ok(None)`,
    // so the OOG carve-out above does not regress absence detection.
    #[test]
    fn test_staticcall_evm_400_is_none() {
        let result = run_staticcall_evm_get(400);
        assert_eq!(result, Ok(None));
    }

    /// Drive `dispatch_staticcall_evm_get` as `calling_kt1`, optionally
    /// seeding the shared journal with a captured originator
    /// (`original_source`, as the entering EVM gateway would). Runs against
    /// an injective-alias registry (sender- and operation-source-derived
    /// aliases stay distinguishable) whose default `serve` replies 200 with
    /// `X-Tezos-Gas-Consumed: 0` and records the request. Returns the
    /// dispatch result, the milligas consumed, and the injected
    /// `X-Tezos-Sender` / `X-Tezos-Source` / `X-Tezos-Source-Runtime`.
    #[allow(clippy::type_complexity)]
    fn run_staticcall_evm_get_as(
        calling_kt1: &ContractKt1Hash,
        source: &PublicKeyHash,
        original_source: Option<OriginalSource>,
    ) -> (
        Result<Option<Vec<u8>>, mir::interpreter::InterpretError>,
        u64,
        String,
        String,
        String,
    ) {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let registry = MockRegistry::new("unused").with_injective_aliases();
        let mut journal = TezosXJournal::new(
            CracId::new(1, 0),
            TezosXHashes::zero(),
            tezos_ethereum::block::BlockConstants::dummy(),
        );
        if let Some(os) = original_source {
            journal.set_original_source(os);
        }
        let mut operation_gas =
            crate::gas::TezlinkOperationGas::start_milligas(100_000_000).unwrap();
        let gas_before = operation_gas.remaining.milligas().unwrap();

        let result = dispatch_staticcall_evm_get(
            &mut rk,
            &mut operation_gas,
            &registry,
            &mut journal,
            calling_kt1,
            source,
            "1",
            "0",
            "1",
            0,
            "0x1234567890123456789012345678901234567890",
            &[],
        );
        let consumed =
            u64::from(gas_before - operation_gas.remaining.milligas().unwrap());

        let serve_calls = registry.serve_calls.borrow();
        assert_eq!(serve_calls.len(), 1);
        let headers = serve_calls[0].headers();
        let header = |name| {
            headers
                .get(name)
                .expect("header must be injected")
                .to_str()
                .expect("header must be ascii")
                .to_owned()
        };
        (
            result,
            consumed,
            header(X_TEZOS_SENDER),
            header(X_TEZOS_SOURCE),
            header(X_TEZOS_SOURCE_RUNTIME),
        )
    }

    /// When the `staticcall_evm` view services an inbound CRAC, the nested
    /// EVM GET carries the *captured top-level originator* — read verbatim
    /// from the shared journal, where the entering EVM gateway stored its
    /// complete native `(runtime, address)` identity — as `X-Tezos-Source`
    /// (→ the inner callee's `tx.origin`), with its native runtime in
    /// `X-Tezos-Source-Runtime`, while keeping the immediate Michelson
    /// caller as `X-Tezos-Sender` (→ the inner callee's `msg.sender`).
    ///
    /// The originator is taken straight from the journal, so NO durable
    /// origin record is consulted: the result is correct even when the
    /// originator's Michelson alias was never materialized (the empty
    /// `MockKernelHost` here has no records). The test pins that the source
    /// is the captured originator's EVM alias verbatim — not the sender,
    /// and not an alias re-derived from a Michelson alias. Only the sender
    /// costs a durable read; the journal-sourced originator is free.
    #[test]
    fn test_staticcall_evm_forwards_captured_originator_record_independent() {
        let calling_kt1 = ContractKt1Hash::from([0xAA; 20]);
        // The entering EVM gateway captured an Ethereum-native originator
        // E_0: its EVM address is the handle the view forwards as
        // `X-Tezos-Source` (the view targets Ethereum).
        let e0_hex = "0x4242424242424242424242424242424242424242";
        let original_source =
            OriginalSource::new(RuntimeId::Ethereum, e0_hex.to_string());
        // With a captured originator the operation source is irrelevant to
        // `X-Tezos-Source`; any valid PKH works here.
        let op_source =
            PublicKeyHash::from_b58check("tz1KqTpEZ7Yob7QbPE4Hy4Wo8fHG8LhKxZSx").unwrap();

        let (result, consumed, sender, source, source_runtime) =
            run_staticcall_evm_get_as(
                &calling_kt1,
                &op_source,
                Some(original_source.clone()),
            );

        assert_eq!(result, Ok(Some(vec![])));
        // Only the sender is a durable origin read; the captured
        // originator comes from the journal at no read cost. The mock
        // reports zero inner gas, so one ALIAS_LOOKUP_COST is the
        // whole bill.
        assert_eq!(
            consumed,
            u64::from(Milligas::from(ALIAS_LOOKUP_COST)),
            "expected one alias-lookup charge (sender only; originator is journal-sourced)"
        );
        assert_eq!(sender, AddressHash::Kt1(calling_kt1).to_base58_check());
        // Source is the captured originator's native (here EVM) address
        // verbatim — not a re-resolution through a durable record.
        assert_eq!(source, original_source.original_address());
        assert_ne!(
            sender, source,
            "tx.origin (captured originator) must not collapse onto msg.sender (sender)"
        );
        // The captured originator is Ethereum-native, so its runtime tag
        // is Ethereum — preserved across the boundary rather than defaulted
        // to the immediate Tezos sender's runtime.
        assert_eq!(
            source_runtime,
            u8::from(RuntimeId::Ethereum).to_string(),
            "X-Tezos-Source-Runtime must tag the captured originator's native runtime"
        );
    }

    /// With no captured originator on the journal (a top-level Michelson
    /// view), `X-Tezos-Source` resolves the *operation source*
    /// independently of the immediate caller: the inner callee's
    /// `tx.origin` is the account that signed the outer operation, not
    /// `msg.sender`. The source is a distinct durable origin read, so two
    /// alias-lookup charges are billed (sender + operation source). The
    /// test pins that the source does not collapse onto the sender and
    /// that both lookups are charged.
    #[test]
    fn test_staticcall_evm_uses_operation_source_without_captured_originator() {
        let calling_kt1 = ContractKt1Hash::from([0xAA; 20]);
        let op_source =
            PublicKeyHash::from_b58check("tz1KqTpEZ7Yob7QbPE4Hy4Wo8fHG8LhKxZSx").unwrap();

        let (result, consumed, sender, source, source_runtime) =
            run_staticcall_evm_get_as(&calling_kt1, &op_source, None);

        assert_eq!(result, Ok(Some(vec![])));
        // Two distinct origin reads (sender + operation source), one
        // ALIAS_LOOKUP_COST each.
        assert_eq!(
            consumed,
            u64::from(2 * Milligas::from(ALIAS_LOOKUP_COST)),
            "expected two alias-lookup charges (sender + operation source)"
        );
        assert_eq!(sender, AddressHash::Kt1(calling_kt1).to_base58_check());
        assert_eq!(source, AddressHash::Implicit(op_source).to_base58_check());
        assert_ne!(
            sender, source,
            "tx.origin (operation source) must not collapse onto msg.sender (sender)"
        );
        // The operation source is a native implicit account, so its
        // runtime tag is Tezos — and the header must be emitted explicitly.
        assert_eq!(
            source_runtime,
            u8::from(RuntimeId::Tezos).to_string(),
            "X-Tezos-Source-Runtime must be present and tag the source's runtime"
        );
    }

    // --- address_hash_bytes encoding ---

    #[test]
    fn test_address_hash_bytes_gateway() {
        let bytes = EnshrinedContracts::TezosXGateway.address_hash_bytes();
        assert_eq!(bytes[0], 0x01);
        assert_eq!(&bytes[1..21], &GATEWAY_ADDRESS);
        assert_eq!(bytes[21], 0x00);
    }

    // --- bigint_to_u256 / biguint_to_u256 edge cases ---

    #[test]
    fn test_bigint_to_u256_zero() {
        let result = bigint_to_u256(&BigInt::from(0));
        assert!(result.is_ok());
        assert_eq!(result.unwrap(), U256::zero());
    }

    #[test]
    fn test_bigint_to_u256_positive() {
        let result = bigint_to_u256(&BigInt::from(42));
        assert!(result.is_ok());
        assert_eq!(result.unwrap(), U256::from(42));
    }

    #[test]
    fn test_bigint_to_u256_large_value() {
        // U256::MAX = 2^256 - 1
        let max_u256_bytes = [0xFFu8; 32];
        let value =
            num_bigint::BigInt::from_bytes_le(num_bigint::Sign::Plus, &max_u256_bytes);
        let result = bigint_to_u256(&value);
        assert!(result.is_ok());
        assert_eq!(result.unwrap(), U256::MAX);
    }

    #[test]
    fn test_bigint_to_u256_overflow() {
        // Value larger than 32 bytes overflows
        let mut bytes = vec![0xFF; 33];
        bytes[32] = 0x01;
        let value = num_bigint::BigInt::from_bytes_le(num_bigint::Sign::Plus, &bytes);
        let result = bigint_to_u256(&value);
        assert!(result.is_err());
    }

    #[test]
    fn test_biguint_to_u256_zero() {
        let result = biguint_to_u256(num_bigint::BigUint::from(0u32));
        assert!(result.is_ok());
        assert_eq!(result.unwrap(), U256::zero());
    }

    #[test]
    fn test_biguint_to_u256_overflow() {
        let mut bytes = vec![0xFF; 33];
        bytes[32] = 0x01;
        let value = num_bigint::BigUint::from_bytes_le(&bytes);
        let result = biguint_to_u256(value);
        assert!(result.is_err());
    }

    // --- inject_context_headers_raw edge cases ---

    #[test]
    fn test_inject_context_headers_raw_zero_amount() {
        let mut headers = http::HeaderMap::new();
        let crac_id = CracId::new(0, 0).to_string();
        inject_context_headers_raw(
            &mut headers,
            "sender",
            "source",
            RuntimeId::Tezos,
            Mutez::ZERO,
            tezosx_interfaces::Gas::new(0, RuntimeId::Tezos),
            0u64,
            0,
            &crac_id,
            0,
        )
        .unwrap();
        assert_eq!(headers.get("X-Tezos-Amount").unwrap(), "0");
        assert_eq!(headers.get("X-Tezos-Gas-Limit").unwrap(), "0");
        assert_eq!(headers.get("X-Tezos-Timestamp").unwrap(), "0");
        assert_eq!(headers.get("X-Tezos-Block-Number").unwrap(), "0");
    }

    #[test]
    fn test_inject_context_headers_raw_max_values() {
        let mut headers = http::HeaderMap::new();
        let crac_id = CracId::new(0, 0).to_string();
        inject_context_headers_raw(
            &mut headers,
            "sender",
            "source",
            RuntimeId::Tezos,
            Mutez::MAX,
            tezosx_interfaces::Gas::new(u64::MAX, RuntimeId::Tezos),
            u64::MAX,
            u32::MAX,
            &crac_id,
            0,
        )
        .unwrap();
        // `Mutez::MAX` is a very large TEZ amount
        let amount = headers.get("X-Tezos-Amount").unwrap().to_str().unwrap();
        assert!(!amount.is_empty());
        assert_eq!(
            headers.get("X-Tezos-Gas-Limit").unwrap(),
            &u64::MAX.to_string()
        );
        assert_eq!(
            headers.get("X-Tezos-Timestamp").unwrap(),
            &u64::MAX.to_string()
        );
        assert_eq!(
            headers.get("X-Tezos-Block-Number").unwrap(),
            &u32::MAX.to_string()
        );
    }

    // --- Non-enshrined contract detection ---

    #[test]
    fn test_non_enshrined_contract() {
        let non_enshrined = ContractKt1Hash::try_from_bytes(&[0x01; 20]).unwrap();
        assert!(!is_enshrined(&non_enshrined));
        assert_eq!(from_kt1(&non_enshrined), None);
    }

    // --- Gateway entrypoint edge cases ---

    #[test]
    fn test_gateway_unknown_entrypoint() {
        let entrypoints =
            get_enshrined_contract_entrypoint(EnshrinedContracts::TezosXGateway).unwrap();
        let unknown = Entrypoint::try_from("nonexistent").unwrap();
        assert!(!entrypoints.contains_key(&unknown));
    }

    // --- HTTP call method mapping ---

    #[test]
    fn test_http_call_method_0_is_get() {
        let arena = typed_arena::Arena::new();
        let value =
            build_http_call_micheline(&arena, "http://michelson/KT1abc", &[], &[], 0);
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let typed = typecheck_call(&value, &mut rk).unwrap();
        let (request, _) = extract_http_call_request(typed).unwrap();
        assert_eq!(request.method(), http::Method::GET);
    }

    #[test]
    fn test_http_call_method_1_is_post() {
        let arena = typed_arena::Arena::new();
        let value =
            build_http_call_micheline(&arena, "http://michelson/KT1abc", &[], &[], 1);
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let typed = typecheck_call(&value, &mut rk).unwrap();
        let (request, _) = extract_http_call_request(typed).unwrap();
        assert_eq!(request.method(), http::Method::POST);
    }

    #[test]
    fn test_http_call_unknown_method_defaults_to_post() {
        let arena = typed_arena::Arena::new();
        let value =
            build_http_call_micheline(&arena, "http://michelson/KT1abc", &[], &[], 99);
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let typed = typecheck_call(&value, &mut rk).unwrap();
        let (request, _) = extract_http_call_request(typed).unwrap();
        assert_eq!(request.method(), http::Method::POST);
    }

    // --- Amount header formatting in cross-runtime call ---

    #[test]
    fn test_cross_runtime_call_large_amount_header() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let registry = MockRegistry::new("KT1_mock_alias".to_string());

        let source = AddressHash::from_bytes(&[
            0x00, 0x00, 0x6b, 0x82, 0x19, 0x8e, 0xb6, 0x4a, 0x5f, 0x10, 0x19, 0x24, 0x42,
            0x40, 0xe0, 0x7c, 0xb2, 0x85, 0x22, 0x76, 0xa0, 0x05,
        ])
        .unwrap();
        let dest = "0x1234567890123456789012345678901234567890";
        // 1_000_000 mutez = 1 TEZ
        let amount = 1_000_000i64;

        let mut journal = TezosXJournal::new(
            CracId::new(1, 0),
            TezosXHashes::zero(),
            tezos_ethereum::block::BlockConstants::dummy(),
        );
        let mut ctx = MockCtx::new(&mut rk, &mut journal, &registry, source, amount);
        let result =
            dispatch_crac_call(&mut ctx, build_ethereum_request(dest, &[]).unwrap());
        assert!(result.is_ok());

        let serve_calls = registry.serve_calls.borrow();
        assert_eq!(serve_calls[0].headers().get(X_TEZOS_AMOUNT).unwrap(), "1");
    }

    #[test]
    fn test_cross_runtime_call_fractional_amount_header() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let registry = MockRegistry::new("KT1_mock_alias".to_string());

        let source = AddressHash::from_bytes(&[
            0x00, 0x00, 0x6b, 0x82, 0x19, 0x8e, 0xb6, 0x4a, 0x5f, 0x10, 0x19, 0x24, 0x42,
            0x40, 0xe0, 0x7c, 0xb2, 0x85, 0x22, 0x76, 0xa0, 0x05,
        ])
        .unwrap();
        let dest = "0x1234567890123456789012345678901234567890";
        // 1 mutez = 0.000001 TEZ
        let amount = 1i64;

        let mut journal = TezosXJournal::new(
            CracId::new(1, 0),
            TezosXHashes::zero(),
            tezos_ethereum::block::BlockConstants::dummy(),
        );
        let mut ctx = MockCtx::new(&mut rk, &mut journal, &registry, source, amount);
        let result =
            dispatch_crac_call(&mut ctx, build_ethereum_request(dest, &[]).unwrap());
        assert!(result.is_ok());

        let serve_calls = registry.serve_calls.borrow();
        assert_eq!(
            serve_calls[0].headers().get(X_TEZOS_AMOUNT).unwrap(),
            "0.000001"
        );
    }

    // --- Typecheck entrypoint value errors ---

    #[test]
    fn test_typecheck_unknown_entrypoint_returns_error() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let source = AddressHash::Kt1(ContractKt1Hash::from([0u8; 20]));
        let mut journal = TezosXJournal::new(
            CracId::new(1, 0),
            TezosXHashes::zero(),
            tezos_ethereum::block::BlockConstants::dummy(),
        );
        let registry = MockRegistry::new("KT1_mock_alias".to_string());
        let mut ctx = MockCtx::new(&mut rk, &mut journal, &registry, source, 0);
        let value = Micheline::String("hello".to_string());
        let result = typecheck_entrypoint_value(
            EnshrinedContracts::TezosXGateway,
            &Entrypoint::try_from("nonexistent").unwrap(),
            &value,
            &mut ctx,
        );
        assert!(result.is_err());
        let err = result.unwrap_err();
        assert!(
            err.to_string().contains("Unknown entrypoint"),
            "error should mention unknown entrypoint: {err}"
        );
    }

    #[test]
    fn test_typecheck_default_entrypoint_is_unknown() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let source = AddressHash::Kt1(ContractKt1Hash::from([0u8; 20]));
        let mut journal = TezosXJournal::new(
            CracId::new(1, 0),
            TezosXHashes::zero(),
            tezos_ethereum::block::BlockConstants::dummy(),
        );
        let registry = MockRegistry::new("KT1_mock_alias".to_string());
        let mut ctx = MockCtx::new(&mut rk, &mut journal, &registry, source, 0);
        // The legacy %default (simple transfer) entrypoint was removed:
        // it no longer typechecks against any parameter.
        let value = Micheline::String("0xabc".into());
        let result = typecheck_entrypoint_value(
            EnshrinedContracts::TezosXGateway,
            &Entrypoint::default(),
            &value,
            &mut ctx,
        );
        assert!(result.is_err());
        let err = result.unwrap_err();
        assert!(
            err.to_string().contains("Unknown entrypoint"),
            "error should mention unknown entrypoint: {err}"
        );
    }

    // --- %collect_result entrypoint ---

    #[test]
    fn test_gateway_has_collect_result_entrypoint() {
        let entrypoints =
            get_enshrined_contract_entrypoint(EnshrinedContracts::TezosXGateway).unwrap();
        let ep = Entrypoint::try_from("collect_result").unwrap();
        assert!(entrypoints.contains_key(&ep));
        assert_eq!(entrypoints[&ep], Type::Bytes);
    }

    #[test]
    fn test_collect_result_typechecks_bytes() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let source = AddressHash::Kt1(ContractKt1Hash::from([0u8; 20]));
        let mut journal = TezosXJournal::new(
            CracId::new(1, 0),
            TezosXHashes::zero(),
            tezos_ethereum::block::BlockConstants::dummy(),
        );
        let registry = MockRegistry::new("KT1_mock_alias".to_string());
        let mut ctx = MockCtx::new(&mut rk, &mut journal, &registry, source, 0);
        let value = Micheline::Bytes(vec![0xDE, 0xAD, 0xBE, 0xEF]);
        let result = typecheck_entrypoint_value(
            EnshrinedContracts::TezosXGateway,
            &Entrypoint::try_from("collect_result").unwrap(),
            &value,
            &mut ctx,
        );
        assert!(result.is_ok());
    }

    #[test]
    fn test_collect_result_rejects_non_bytes() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let source = AddressHash::Kt1(ContractKt1Hash::from([0u8; 20]));
        let mut journal = TezosXJournal::new(
            CracId::new(1, 0),
            TezosXHashes::zero(),
            tezos_ethereum::block::BlockConstants::dummy(),
        );
        let registry = MockRegistry::new("KT1_mock_alias".to_string());
        let mut ctx = MockCtx::new(&mut rk, &mut journal, &registry, source, 0);
        let value = Micheline::String("not bytes".to_string());
        let result = typecheck_entrypoint_value(
            EnshrinedContracts::TezosXGateway,
            &Entrypoint::try_from("collect_result").unwrap(),
            &value,
            &mut ctx,
        );
        assert!(result.is_err());
    }

    #[test]
    fn test_collect_result_execute_succeeds() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let registry = MockRegistry::new("KT1_mock_alias".to_string());

        let source = AddressHash::from_bytes(&[
            0x00, 0x00, 0x6b, 0x82, 0x19, 0x8e, 0xb6, 0x4a, 0x5f, 0x10, 0x19, 0x24, 0x42,
            0x40, 0xe0, 0x7c, 0xb2, 0x85, 0x22, 0x76, 0xa0, 0x05,
        ])
        .unwrap();

        let mut journal = TezosXJournal::new(
            CracId::new(1, 0),
            TezosXHashes::zero(),
            tezos_ethereum::block::BlockConstants::dummy(),
        );
        // %collect_result writes to the dispatch slot opened by `serve`,
        // owned by the target `serve` is dispatching to. Simulate both
        // here, with the owner matching the caller's own sender so the
        // deposit is authorized.
        journal.michelson.push_dispatch_slot();
        journal
            .michelson
            .set_current_dispatch_owner(address_hash_bytes(&source));
        let mut ctx = MockCtx::new(&mut rk, &mut journal, &registry, source, 0);
        let value = Micheline::Bytes(vec![0xCA, 0xFE]);
        let result = execute_enshrined_contract(
            EnshrinedContracts::TezosXGateway,
            &Entrypoint::try_from("collect_result").unwrap(),
            value,
            &mut ctx,
        );
        assert!(result.is_ok());
        // No serve calls are made: %collect_result only deposits bytes.
        assert!(registry.serve_calls.borrow().is_empty());
        // The payload is now observable on the dispatch slot.
        assert_eq!(
            journal.michelson.take_dispatch_result(),
            Ok(Some(vec![0xCA, 0xFE]))
        );
    }

    #[test]
    fn test_collect_result_execute_empty_bytes() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let registry = MockRegistry::new("KT1_mock_alias".to_string());

        let source = AddressHash::from_bytes(&[
            0x00, 0x00, 0x6b, 0x82, 0x19, 0x8e, 0xb6, 0x4a, 0x5f, 0x10, 0x19, 0x24, 0x42,
            0x40, 0xe0, 0x7c, 0xb2, 0x85, 0x22, 0x76, 0xa0, 0x05,
        ])
        .unwrap();

        let mut journal = TezosXJournal::new(
            CracId::new(1, 0),
            TezosXHashes::zero(),
            tezos_ethereum::block::BlockConstants::dummy(),
        );
        // %collect_result writes to the dispatch slot opened by `serve`,
        // owned by the target `serve` is dispatching to. Simulate both
        // here, with the owner matching the caller's own sender so the
        // deposit is authorized.
        journal.michelson.push_dispatch_slot();
        journal
            .michelson
            .set_current_dispatch_owner(address_hash_bytes(&source));
        let mut ctx = MockCtx::new(&mut rk, &mut journal, &registry, source, 0);
        let value = Micheline::Bytes(vec![]);
        let result = execute_enshrined_contract(
            EnshrinedContracts::TezosXGateway,
            &Entrypoint::try_from("collect_result").unwrap(),
            value,
            &mut ctx,
        );
        assert!(result.is_ok());
        assert_eq!(journal.michelson.take_dispatch_result(), Ok(Some(vec![])));
    }

    #[test]
    fn test_collect_result_execute_without_frame_fails() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let registry = MockRegistry::new("KT1_mock_alias".to_string());

        let source = AddressHash::from_bytes(&[
            0x00, 0x00, 0x6b, 0x82, 0x19, 0x8e, 0xb6, 0x4a, 0x5f, 0x10, 0x19, 0x24, 0x42,
            0x40, 0xe0, 0x7c, 0xb2, 0x85, 0x22, 0x76, 0xa0, 0x05,
        ])
        .unwrap();

        // No `push_dispatch_slot` — dispatching %collect_result outside
        // a `serve` invocation must surface the journal invariant as a
        // gateway error so the operation reverts cleanly.
        let mut journal = TezosXJournal::new(
            CracId::new(1, 0),
            TezosXHashes::zero(),
            tezos_ethereum::block::BlockConstants::dummy(),
        );
        let mut ctx = MockCtx::new(&mut rk, &mut journal, &registry, source, 0);
        let value = Micheline::Bytes(vec![0xCA, 0xFE]);
        let result = execute_enshrined_contract(
            EnshrinedContracts::TezosXGateway,
            &Entrypoint::try_from("collect_result").unwrap(),
            value,
            &mut ctx,
        );
        assert!(result.is_err());
        let err = result.unwrap_err();
        assert!(
            err.to_string().contains("no active dispatch slot"),
            "error should mention missing slot: {err}"
        );
        assert!(registry.serve_calls.borrow().is_empty());
    }

    #[test]
    fn test_collect_result_execute_already_set_fails() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let registry = MockRegistry::new("KT1_mock_alias".to_string());

        let source = AddressHash::from_bytes(&[
            0x00, 0x00, 0x6b, 0x82, 0x19, 0x8e, 0xb6, 0x4a, 0x5f, 0x10, 0x19, 0x24, 0x42,
            0x40, 0xe0, 0x7c, 0xb2, 0x85, 0x22, 0x76, 0xa0, 0x05,
        ])
        .unwrap();

        let mut journal = TezosXJournal::new(
            CracId::new(1, 0),
            TezosXHashes::zero(),
            tezos_ethereum::block::BlockConstants::dummy(),
        );
        // %collect_result writes to the dispatch slot opened by `serve`,
        // owned by the target `serve` is dispatching to. Simulate both
        // here, with the owner matching the caller's own sender so the
        // deposit is authorized.
        journal.michelson.push_dispatch_slot();
        journal
            .michelson
            .set_current_dispatch_owner(address_hash_bytes(&source));
        let mut ctx = MockCtx::new(&mut rk, &mut journal, &registry, source, 0);
        // First dispatch deposits the payload.
        let first = execute_enshrined_contract(
            EnshrinedContracts::TezosXGateway,
            &Entrypoint::try_from("collect_result").unwrap(),
            Micheline::Bytes(vec![0xCA, 0xFE]),
            &mut ctx,
        );
        assert!(first.is_ok());
        // Second dispatch on the same slot must fail: the slot is
        // write-once per dispatch, and a retry signals a misbehaving
        // adapter.
        let second = execute_enshrined_contract(
            EnshrinedContracts::TezosXGateway,
            &Entrypoint::try_from("collect_result").unwrap(),
            Micheline::Bytes(vec![0xBE, 0xEF]),
            &mut ctx,
        );
        assert!(second.is_err());
        let err = second.unwrap_err();
        assert!(
            err.to_string().contains("dispatch result already set"),
            "error should mention already-set slot: {err}"
        );
        // The original payload is preserved — a failing retry doesn't
        // clobber what the slot already holds.
        assert_eq!(
            journal.michelson.take_dispatch_result(),
            Ok(Some(vec![0xCA, 0xFE]))
        );
        assert!(registry.serve_calls.borrow().is_empty());
    }

    #[test]
    fn test_collect_result_rejects_nonzero_amount() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let registry = MockRegistry::new("KT1_mock_alias".to_string());

        let source = AddressHash::from_bytes(&[
            0x00, 0x00, 0x6b, 0x82, 0x19, 0x8e, 0xb6, 0x4a, 0x5f, 0x10, 0x19, 0x24, 0x42,
            0x40, 0xe0, 0x7c, 0xb2, 0x85, 0x22, 0x76, 0xa0, 0x05,
        ])
        .unwrap();

        let mut journal = TezosXJournal::new(
            CracId::new(1, 0),
            TezosXHashes::zero(),
            tezos_ethereum::block::BlockConstants::dummy(),
        );
        // Dispatch slot is set up; the rejection must happen even when
        // a slot exists, so it isn't masked by the no-slot check.
        journal.michelson.push_dispatch_slot();
        // Non-zero amount: %collect_result has no recipient and is not
        // a CRAC, so any positive amount must fail.
        let mut ctx = MockCtx::new(&mut rk, &mut journal, &registry, source, 1);
        let value = Micheline::Bytes(vec![0xCA, 0xFE]);
        let result = execute_enshrined_contract(
            EnshrinedContracts::TezosXGateway,
            &Entrypoint::try_from("collect_result").unwrap(),
            value,
            &mut ctx,
        );
        assert!(result.is_err());
        let err = result.unwrap_err();
        assert!(
            err.to_string().contains("collect_result: amount must be 0"),
            "error should mention non-zero amount rejection: {err}"
        );
        // The dispatch slot stays empty — a rejected deposit must not
        // leak any payload into the response body.
        assert_eq!(journal.michelson.take_dispatch_result(), Ok(None));
        assert!(registry.serve_calls.borrow().is_empty());
    }

    // --- %collect_result gas charges ---

    /// MIR's typechecker charges `tc_cost::VALUE_STEP = 100` mgas when
    /// typechecking any leaf Micheline value. The %collect_result gas
    /// tests pre-fund this so that budgets isolate the handler's own
    /// charges from the typecheck cost.
    const TYPECHECK_VALUE_STEP_MILLIGAS: u64 = 100;

    // 256-byte payload, no other charges: typecheck (100) + size base
    // (460) + 1.5 * 256 (384) = 944 mgas total consumed.
    #[test]
    fn test_collect_result_charges_size_dependent() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let registry = MockRegistry::new("KT1_mock_alias".to_string());
        let source = AddressHash::Kt1(ContractKt1Hash::from([0u8; 20]));
        let mut journal = TezosXJournal::new(
            CracId::new(1, 0),
            TezosXHashes::zero(),
            tezos_ethereum::block::BlockConstants::dummy(),
        );
        journal.michelson.push_dispatch_slot();
        journal
            .michelson
            .set_current_dispatch_owner(address_hash_bytes(&source));
        let mut ctx = MockCtx::new(&mut rk, &mut journal, &registry, source, 0);
        ctx.operation_gas =
            crate::gas::TezlinkOperationGas::start_milligas(100_000).unwrap();
        let result = execute_enshrined_contract(
            EnshrinedContracts::TezosXGateway,
            &Entrypoint::try_from("collect_result").unwrap(),
            Micheline::Bytes(vec![0u8; 256]),
            &mut ctx,
        );
        assert!(result.is_ok());
        assert_eq!(ctx.operation_gas().total_milligas_consumed() as u64, 944);
    }

    // Empty payload: budget exactly covers typecheck (100) + size
    // base (460). Remaining gas must be zero after a successful deposit.
    #[test]
    fn test_collect_result_charges_exact_budget_zero_bytes() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let registry = MockRegistry::new("KT1_mock_alias".to_string());
        let source = AddressHash::Kt1(ContractKt1Hash::from([0u8; 20]));
        let mut journal = TezosXJournal::new(
            CracId::new(1, 0),
            TezosXHashes::zero(),
            tezos_ethereum::block::BlockConstants::dummy(),
        );
        journal.michelson.push_dispatch_slot();
        journal
            .michelson
            .set_current_dispatch_owner(address_hash_bytes(&source));
        let mut ctx = MockCtx::new(&mut rk, &mut journal, &registry, source, 0);
        ctx.operation_gas = crate::gas::TezlinkOperationGas::start_milligas(
            TYPECHECK_VALUE_STEP_MILLIGAS + COLLECT_RESULT_SIZE_BASE_MILLIGAS,
        )
        .unwrap();
        let result = execute_enshrined_contract(
            EnshrinedContracts::TezosXGateway,
            &Entrypoint::try_from("collect_result").unwrap(),
            Micheline::Bytes(vec![]),
            &mut ctx,
        );
        assert!(result.is_ok());
        assert_eq!(ctx.operation_gas().remaining.milligas().unwrap(), 0);
    }

    // Budget covers the typecheck step but nothing more: the handler's
    // size charge trips OutOfGas before `set_dispatch_result`, so the
    // dispatch slot stays empty.
    #[test]
    fn test_collect_result_out_of_gas_on_size_charge() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let registry = MockRegistry::new("KT1_mock_alias".to_string());
        let source = AddressHash::Kt1(ContractKt1Hash::from([0u8; 20]));
        let mut journal = TezosXJournal::new(
            CracId::new(1, 0),
            TezosXHashes::zero(),
            tezos_ethereum::block::BlockConstants::dummy(),
        );
        journal.michelson.push_dispatch_slot();
        let mut ctx = MockCtx::new(&mut rk, &mut journal, &registry, source, 0);
        ctx.operation_gas = crate::gas::TezlinkOperationGas::start_milligas(
            TYPECHECK_VALUE_STEP_MILLIGAS,
        )
        .unwrap();
        // Empty payload: the size term contributes nothing, so only the
        // base charge (460 mgas) fires — which alone exceeds the budget.
        let err = execute_enshrined_contract(
            EnshrinedContracts::TezosXGateway,
            &Entrypoint::try_from("collect_result").unwrap(),
            Micheline::Bytes(vec![]),
            &mut ctx,
        )
        .unwrap_err();
        assert!(matches!(
            err,
            CracError::Operation(TransferError::OutOfGas(OutOfGas))
        ));
        assert_eq!(journal.michelson.take_dispatch_result(), Ok(None));
    }

    // Direct probe of the cost function. Pins the size formula at the
    // boundaries: zero collapses to the base, a mid value matches the
    // documented `460 + 1.5 * size`, and `usize::MAX` must not overflow
    // — `saturating_mul(3)` caps the multiply at `u64::MAX`, the shift
    // halves it, and the final `+ 460` stays inside `u64`.
    #[test]
    fn test_collect_result_size_cost_edge_cases() {
        assert_eq!(
            collect_result_size_cost(0),
            Milligas::new(COLLECT_RESULT_SIZE_BASE_MILLIGAS)
        );
        // 256-byte payload: 460 + (256 * 3) / 2 = 460 + 384 = 844.
        assert_eq!(collect_result_size_cost(256), Milligas::new(844));
        // Must not panic; result fits in u64.
        let max = collect_result_size_cost(usize::MAX);
        assert!(max >= Milligas::new(COLLECT_RESULT_SIZE_BASE_MILLIGAS));
    }

    // The size charge fires before `set_dispatch_result`. If the write
    // then fails (here: no active slot), the gas stays consumed — the
    // kernel did the validation work and the caller pays for it.
    #[test]
    fn test_collect_result_charges_gas_when_no_frame() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let registry = MockRegistry::new("KT1_mock_alias".to_string());
        let source = AddressHash::Kt1(ContractKt1Hash::from([0u8; 20]));
        // No `push_dispatch_slot` — `set_dispatch_result` fails.
        let mut journal = TezosXJournal::new(
            CracId::new(1, 0),
            TezosXHashes::zero(),
            tezos_ethereum::block::BlockConstants::dummy(),
        );
        let mut ctx = MockCtx::new(&mut rk, &mut journal, &registry, source, 0);
        ctx.operation_gas =
            crate::gas::TezlinkOperationGas::start_milligas(100_000).unwrap();
        let result = execute_enshrined_contract(
            EnshrinedContracts::TezosXGateway,
            &Entrypoint::try_from("collect_result").unwrap(),
            Micheline::Bytes(vec![0u8; 256]),
            &mut ctx,
        );
        assert!(result.is_err());
        // typecheck (100) + size base (460) + 1.5 * 256 (384) = 944.
        assert_eq!(ctx.operation_gas().total_milligas_consumed() as u64, 944);
        assert_eq!(
            journal.michelson.take_dispatch_result(),
            Err(DispatchSlotError::NoSlot)
        );
    }

    // The size charge also fires on the failing second deposit when
    // the dispatch slot is already set: gas is consumed before the
    // `AlreadySet` branch of `set_dispatch_result` is reached.
    #[test]
    fn test_collect_result_charges_gas_when_already_set() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let registry = MockRegistry::new("KT1_mock_alias".to_string());
        let source = AddressHash::Kt1(ContractKt1Hash::from([0u8; 20]));
        let mut journal = TezosXJournal::new(
            CracId::new(1, 0),
            TezosXHashes::zero(),
            tezos_ethereum::block::BlockConstants::dummy(),
        );
        journal.michelson.push_dispatch_slot();
        journal
            .michelson
            .set_current_dispatch_owner(address_hash_bytes(&source));
        let mut ctx = MockCtx::new(&mut rk, &mut journal, &registry, source, 0);
        ctx.operation_gas =
            crate::gas::TezlinkOperationGas::start_milligas(100_000).unwrap();
        // First deposit succeeds. 2-byte payload:
        // typecheck (100) + size base (460) + 1.5 * 2 (3) = 563.
        let first = execute_enshrined_contract(
            EnshrinedContracts::TezosXGateway,
            &Entrypoint::try_from("collect_result").unwrap(),
            Micheline::Bytes(vec![0xCA, 0xFE]),
            &mut ctx,
        );
        assert!(first.is_ok());
        let after_first = ctx.operation_gas().total_milligas_consumed() as u64;
        assert_eq!(after_first, 563);
        // Second deposit fails on `AlreadySet` but its size charge is
        // consumed anyway: another 944 mgas for the 256-byte payload.
        let second = execute_enshrined_contract(
            EnshrinedContracts::TezosXGateway,
            &Entrypoint::try_from("collect_result").unwrap(),
            Micheline::Bytes(vec![0u8; 256]),
            &mut ctx,
        );
        assert!(second.is_err());
        assert_eq!(
            ctx.operation_gas().total_milligas_consumed() as u64,
            after_first + 944
        );
        // Original payload is preserved.
        assert_eq!(
            journal.michelson.take_dispatch_result(),
            Ok(Some(vec![0xCA, 0xFE]))
        );
    }

    // --- %collect_result slot-owner sender check ---

    // A collect from a sender that doesn't match the dispatch slot's
    // owner is rejected with an `Err` (which reverts the whole
    // operation): reverting on a suspicious write is clearer and safer
    // than silently applying an effect the operation was never meant
    // to have. The slot is never written.
    #[test]
    fn test_collect_result_mismatched_sender_reverts() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let registry = MockRegistry::new("KT1_mock_alias".to_string());

        let owner = AddressHash::Kt1(ContractKt1Hash::from([0xAA; 20]));
        let mismatched_sender = AddressHash::Kt1(ContractKt1Hash::from([0xBB; 20]));

        let mut journal = TezosXJournal::new(
            CracId::new(1, 0),
            TezosXHashes::zero(),
            tezos_ethereum::block::BlockConstants::dummy(),
        );
        journal.michelson.push_dispatch_slot();
        journal
            .michelson
            .set_current_dispatch_owner(address_hash_bytes(&owner));
        let mut ctx =
            MockCtx::new(&mut rk, &mut journal, &registry, mismatched_sender, 0);
        let result = execute_enshrined_contract(
            EnshrinedContracts::TezosXGateway,
            &Entrypoint::try_from("collect_result").unwrap(),
            Micheline::Bytes(vec![0xDE, 0xAD]),
            &mut ctx,
        );
        assert!(result.is_err());
        let err = result.unwrap_err();
        assert!(
            err.to_string()
                .contains("sender is not the dispatch slot owner"),
            "error should mention the owner mismatch: {err}"
        );
        // No serve calls are made: %collect_result only deposits bytes.
        assert!(registry.serve_calls.borrow().is_empty());
        // Rejected: the slot stays empty, not the mismatched sender's bytes.
        assert_eq!(journal.michelson.take_dispatch_result(), Ok(None));
    }

    // An owner-mismatched collect still charges the same size-dependent
    // gas as an accepted one: the sender check must not turn into a
    // free probe.
    #[test]
    fn test_collect_result_mismatched_sender_still_charges_gas() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let registry = MockRegistry::new("KT1_mock_alias".to_string());

        let owner = AddressHash::Kt1(ContractKt1Hash::from([0xAA; 20]));
        let mismatched_sender = AddressHash::Kt1(ContractKt1Hash::from([0xBB; 20]));

        let mut journal = TezosXJournal::new(
            CracId::new(1, 0),
            TezosXHashes::zero(),
            tezos_ethereum::block::BlockConstants::dummy(),
        );
        journal.michelson.push_dispatch_slot();
        journal
            .michelson
            .set_current_dispatch_owner(address_hash_bytes(&owner));
        let mut ctx =
            MockCtx::new(&mut rk, &mut journal, &registry, mismatched_sender, 0);
        ctx.operation_gas =
            crate::gas::TezlinkOperationGas::start_milligas(100_000).unwrap();
        let result = execute_enshrined_contract(
            EnshrinedContracts::TezosXGateway,
            &Entrypoint::try_from("collect_result").unwrap(),
            Micheline::Bytes(vec![0u8; 256]),
            &mut ctx,
        );
        assert!(result.is_err());
        // Gas is charged before the sender check, so a rejected collect
        // still pays the full accepted-path charge — not a free probe:
        // typecheck (100) + size base (460) + 1.5 * 256 (384) = 944.
        assert_eq!(ctx.operation_gas().total_milligas_consumed() as u64, 944);
    }

    // No owner assigned at all (e.g. a defensively-simulated slot that
    // never went through `set_current_dispatch_owner`) is treated the
    // same as a mismatch: rejected with an `Err`, slot not written.
    #[test]
    fn test_collect_result_unassigned_owner_reverts() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let registry = MockRegistry::new("KT1_mock_alias".to_string());
        let sender = AddressHash::Kt1(ContractKt1Hash::from([0xCC; 20]));

        let mut journal = TezosXJournal::new(
            CracId::new(1, 0),
            TezosXHashes::zero(),
            tezos_ethereum::block::BlockConstants::dummy(),
        );
        // Slot is open, but no owner was ever assigned.
        journal.michelson.push_dispatch_slot();
        let mut ctx = MockCtx::new(&mut rk, &mut journal, &registry, sender, 0);
        let result = execute_enshrined_contract(
            EnshrinedContracts::TezosXGateway,
            &Entrypoint::try_from("collect_result").unwrap(),
            Micheline::Bytes(vec![0xDE, 0xAD]),
            &mut ctx,
        );
        assert!(result.is_err());
        let err = result.unwrap_err();
        assert!(
            err.to_string()
                .contains("sender is not the dispatch slot owner"),
            "error should mention the owner mismatch: {err}"
        );
        assert_eq!(journal.michelson.take_dispatch_result(), Ok(None));
    }

    // Owner double-collect (the legitimate owner calling twice) is
    // unaffected by the sender check: it still trips the pre-existing
    // `AlreadySet` fail-closed error — a distinct error from an
    // unauthorized caller's owner-mismatch rejection.
    #[test]
    fn test_collect_result_owner_double_collect_still_errors() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let registry = MockRegistry::new("KT1_mock_alias".to_string());
        let owner = AddressHash::Kt1(ContractKt1Hash::from([0xAA; 20]));

        let mut journal = TezosXJournal::new(
            CracId::new(1, 0),
            TezosXHashes::zero(),
            tezos_ethereum::block::BlockConstants::dummy(),
        );
        journal.michelson.push_dispatch_slot();
        journal
            .michelson
            .set_current_dispatch_owner(address_hash_bytes(&owner));
        let mut ctx = MockCtx::new(&mut rk, &mut journal, &registry, owner, 0);
        let first = execute_enshrined_contract(
            EnshrinedContracts::TezosXGateway,
            &Entrypoint::try_from("collect_result").unwrap(),
            Micheline::Bytes(vec![0xCA, 0xFE]),
            &mut ctx,
        );
        assert!(first.is_ok());
        let second = execute_enshrined_contract(
            EnshrinedContracts::TezosXGateway,
            &Entrypoint::try_from("collect_result").unwrap(),
            Micheline::Bytes(vec![0xBE, 0xEF]),
            &mut ctx,
        );
        assert!(second.is_err());
        let err = second.unwrap_err();
        assert!(
            err.to_string().contains("dispatch result already set"),
            "error should mention already-set slot: {err}"
        );
        assert_eq!(
            journal.michelson.take_dispatch_result(),
            Ok(Some(vec![0xCA, 0xFE]))
        );
    }

    // Griefing: after the owner's collect already deposited, a
    // mismatched-sender collect is rejected with an `Err` (reverting
    // the operation) rather than clobbering the owner's deposit — the
    // owner's bytes stay untouched by the rejected write.
    #[test]
    fn test_collect_result_mismatched_sender_after_owner_collect_reverts() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let registry = MockRegistry::new("KT1_mock_alias".to_string());
        let owner = AddressHash::Kt1(ContractKt1Hash::from([0xAA; 20]));
        let mismatched_sender = AddressHash::Kt1(ContractKt1Hash::from([0xBB; 20]));

        let mut journal = TezosXJournal::new(
            CracId::new(1, 0),
            TezosXHashes::zero(),
            tezos_ethereum::block::BlockConstants::dummy(),
        );
        journal.michelson.push_dispatch_slot();
        journal
            .michelson
            .set_current_dispatch_owner(address_hash_bytes(&owner));

        let mut ctx = MockCtx::new(&mut rk, &mut journal, &registry, owner, 0);
        let owner_collect = execute_enshrined_contract(
            EnshrinedContracts::TezosXGateway,
            &Entrypoint::try_from("collect_result").unwrap(),
            Micheline::Bytes(vec![0xCA, 0xFE]),
            &mut ctx,
        );
        assert!(owner_collect.is_ok());

        // Same synthetic operation, now presenting the griefing
        // callee's SENDER on the same slot.
        ctx.sender = mismatched_sender;
        let grief_collect = execute_enshrined_contract(
            EnshrinedContracts::TezosXGateway,
            &Entrypoint::try_from("collect_result").unwrap(),
            Micheline::Bytes(vec![0xBE, 0xEF]),
            &mut ctx,
        );
        assert!(grief_collect.is_err());
        let err = grief_collect.unwrap_err();
        assert!(
            err.to_string()
                .contains("sender is not the dispatch slot owner"),
            "error should mention the owner mismatch: {err}"
        );
        // The owner's payload is untouched by the rejected griefing attempt.
        assert_eq!(
            journal.michelson.take_dispatch_result(),
            Ok(Some(vec![0xCA, 0xFE]))
        );
    }

    // Griefing, reversed order: a mismatched-sender collect arriving
    // BEFORE the owner's is rejected with an `Err` and does not consume
    // the slot, so the owner's own collect right after still lands.
    #[test]
    fn test_collect_result_owner_collect_after_mismatched_sender_lands() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let registry = MockRegistry::new("KT1_mock_alias".to_string());
        let owner = AddressHash::Kt1(ContractKt1Hash::from([0xAA; 20]));
        let mismatched_sender = AddressHash::Kt1(ContractKt1Hash::from([0xBB; 20]));

        let mut journal = TezosXJournal::new(
            CracId::new(1, 0),
            TezosXHashes::zero(),
            tezos_ethereum::block::BlockConstants::dummy(),
        );
        journal.michelson.push_dispatch_slot();
        journal
            .michelson
            .set_current_dispatch_owner(address_hash_bytes(&owner));

        let mut ctx =
            MockCtx::new(&mut rk, &mut journal, &registry, mismatched_sender, 0);
        let grief_collect = execute_enshrined_contract(
            EnshrinedContracts::TezosXGateway,
            &Entrypoint::try_from("collect_result").unwrap(),
            Micheline::Bytes(vec![0xBE, 0xEF]),
            &mut ctx,
        );
        assert!(grief_collect.is_err());
        let err = grief_collect.unwrap_err();
        assert!(
            err.to_string()
                .contains("sender is not the dispatch slot owner"),
            "error should mention the owner mismatch: {err}"
        );

        ctx.sender = owner;
        let owner_collect = execute_enshrined_contract(
            EnshrinedContracts::TezosXGateway,
            &Entrypoint::try_from("collect_result").unwrap(),
            Micheline::Bytes(vec![0xCA, 0xFE]),
            &mut ctx,
        );
        assert!(owner_collect.is_ok());
        // The owner's payload landed; the earlier grief attempt left
        // no trace to collide with the once-per-dispatch invariant.
        assert_eq!(
            journal.michelson.take_dispatch_result(),
            Ok(Some(vec![0xCA, 0xFE]))
        );
    }

    fn make_test_address() -> Address {
        Address {
            hash: AddressHash::from_bytes(&[
                0x01, 0x29, 0x58, 0x93, 0x60, 0xad, 0xf1, 0x56, 0x94, 0xac, 0x33, 0x0d,
                0xe5, 0x9f, 0x46, 0x44, 0x15, 0xb5, 0xf7, 0xea, 0x69, 0x00,
            ])
            .unwrap(),
            entrypoint: Entrypoint::default(),
        }
    }

    #[test]
    fn test_dispatch_callback() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let source = AddressHash::from_bytes(&[
            0x00, 0x00, 0x6b, 0x82, 0x19, 0x8e, 0xb6, 0x4a, 0x5f, 0x10, 0x19, 0x24, 0x42,
            0x40, 0xe0, 0x7c, 0xb2, 0x85, 0x22, 0x76, 0xa0, 0x05,
        ])
        .unwrap();
        let mut journal = TezosXJournal::new(
            CracId::new(1, 0),
            TezosXHashes::zero(),
            tezos_ethereum::block::BlockConstants::dummy(),
        );
        let registry = MockRegistry::new("KT1_mock_alias".to_string());
        let mut ctx = MockCtx::new(&mut rk, &mut journal, &registry, source, 0);
        let destination = make_test_address();
        let body = vec![0xDE, 0xAD];
        let ops =
            dispatch_callback(&mut ctx, Some(destination.clone()), body.clone()).unwrap();
        assert_eq!(ops.len(), 1);
        let op = &ops[0];
        assert_eq!(
            op.counter, 0,
            "counter should come from operation_counter(), expecting nonce 0 but got {}",
            op.counter
        );
        match &op.operation {
            Operation::TransferTokens(tt) => {
                assert_eq!(*tt.param, TypedValue::Bytes(body));
                assert_eq!(tt.destination_address, destination);
                assert_eq!(tt.amount, 0);
            }
            other => panic!("expected TransferTokens, got {other:?}"),
        }
    }

    #[test]
    fn test_dispatch_callback_out_of_gas() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let source = AddressHash::from_bytes(&[
            0x00, 0x00, 0x6b, 0x82, 0x19, 0x8e, 0xb6, 0x4a, 0x5f, 0x10, 0x19, 0x24, 0x42,
            0x40, 0xe0, 0x7c, 0xb2, 0x85, 0x22, 0x76, 0xa0, 0x05,
        ])
        .unwrap();
        let mut journal = TezosXJournal::new(
            CracId::new(1, 0),
            TezosXHashes::zero(),
            tezos_ethereum::block::BlockConstants::dummy(),
        );
        let registry = MockRegistry::new("KT1_mock_alias".to_string());
        let mut ctx = MockCtx::new(&mut rk, &mut journal, &registry, source, 0);
        // Drain almost all gas so there isn't enough for the callback
        let remaining = ctx.operation_gas().remaining.milligas().unwrap();
        let to_consume = remaining - 1;
        ctx.operation_gas().remaining.consume(to_consume).unwrap();

        let destination = make_test_address();
        let result = dispatch_callback(&mut ctx, Some(destination), vec![]);
        assert!(matches!(result, Err(TransferError::OutOfGas(OutOfGas))));
    }

    #[test]
    fn test_dispatch_callback_counter_increments() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let source = AddressHash::from_bytes(&[
            0x00, 0x00, 0x6b, 0x82, 0x19, 0x8e, 0xb6, 0x4a, 0x5f, 0x10, 0x19, 0x24, 0x42,
            0x40, 0xe0, 0x7c, 0xb2, 0x85, 0x22, 0x76, 0xa0, 0x05,
        ])
        .unwrap();
        let mut journal = TezosXJournal::new(
            CracId::new(1, 0),
            TezosXHashes::zero(),
            tezos_ethereum::block::BlockConstants::dummy(),
        );
        let registry = MockRegistry::new("KT1_mock_alias".to_string());
        let mut ctx = MockCtx::new(&mut rk, &mut journal, &registry, source, 0);
        // Simulate prior internal operations having consumed counters
        let _ = ctx.operation_counter(); // 0
        let _ = ctx.operation_counter(); // 1
        let destination = make_test_address();
        let ops = dispatch_callback(&mut ctx, Some(destination), vec![]).unwrap();
        assert_eq!(
            ops[0].counter, 2,
            "counter should follow previously consumed values"
        );
        // At the per-block cap, the callback fails like any other internal
        // operation instead of adding an entry over the limit.
        ctx.operation_counter = mir::interpreter::MAX_INTERNAL_OPERATIONS;
        let result = dispatch_callback(&mut ctx, Some(make_test_address()), vec![]);
        assert!(
            matches!(
                &result,
                Err(TransferError::MichelsonContractInterpretError(
                    mir::interpreter::ContractInterpretError::InterpretError(
                        mir::interpreter::InterpretError::TooManyInternalOperations
                    )
                ))
            ),
            "got {result:?}"
        );
    }

    /// A gateway call hands the frame's internal-operation counter to the
    /// journal, so that a nested Michelson frame resumes from it, and takes
    /// back what the nested frame reached.
    #[test]
    fn test_dispatch_crac_call_syncs_internal_operation_counter() {
        let mut host = MockKernelHost::default();
        let mut registry = MockRegistry::new("KT1_mock_alias".to_string());
        registry.nested_internal_operations = 8;
        let mut journal = TezosXJournal::new(
            CracId::new(1, 0),
            TezosXHashes::zero(),
            tezos_ethereum::block::BlockConstants::dummy(),
        );
        journal.michelson.set_internal_operation_counter(3);
        let source = AddressHash::from_bytes(&[
            0x00, 0x00, 0x6b, 0x82, 0x19, 0x8e, 0xb6, 0x4a, 0x5f, 0x10, 0x19, 0x24, 0x42,
            0x40, 0xe0, 0x7c, 0xb2, 0x85, 0x22, 0x76, 0xa0, 0x05,
        ])
        .unwrap();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let mut ctx = MockCtx::new(&mut rk, &mut journal, &registry, source, 0);
        ctx.operation_counter = 10;
        let request =
            build_ethereum_request("0x1234567890123456789012345678901234567890", &[])
                .unwrap();
        dispatch_crac_call(&mut ctx, request).unwrap();
        // The nested frame resumed from 10, not 3, and its 8 operations are
        // taken back by the calling frame and kept in the journal.
        assert_eq!(ctx.operation_counter, 18);
        assert_eq!(journal.michelson.internal_operation_counter(), 18);
    }

    #[test]
    fn test_extract_callback_some() {
        let addr = make_test_address();
        let typed = TypedValue::new_option(Some(TypedValue::Contract(addr.clone())));
        let result = extract_callback(typed, "test").unwrap();
        assert_eq!(result, Some(addr));
    }

    #[test]
    fn test_extract_callback_none() {
        let typed = TypedValue::Option(None);
        let result = extract_callback(typed, "test").unwrap();
        assert_eq!(result, None);
    }

    #[test]
    fn test_extract_callback_wrong_type() {
        let typed = TypedValue::String("not an option".into());
        let result = extract_callback(typed, "test");
        assert!(result.is_err());
    }

    /// Multiple gateway calls within the same tx share the same CRAC ID
    /// because the CRAC-ID is determined by the top-level transaction.
    #[test]
    fn test_same_tx_gateway_calls_share_crac_id() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let generated_alias = "KT1_mock_alias".to_string();
        let registry = MockRegistry::new(generated_alias);

        let source = AddressHash::from_bytes(&[
            0x00, 0x00, 0x6b, 0x82, 0x19, 0x8e, 0xb6, 0x4a, 0x5f, 0x10, 0x19, 0x24, 0x42,
            0x40, 0xe0, 0x7c, 0xb2, 0x85, 0x22, 0x76, 0xa0, 0x05,
        ])
        .unwrap();

        let crac_id = CracId::new(1, 0);
        let mut journal = TezosXJournal::new(
            crac_id,
            TezosXHashes::zero(),
            tezos_ethereum::block::BlockConstants::dummy(),
        );
        let entrypoint = Entrypoint::try_from("call").unwrap();
        let arena = typed_arena::Arena::new();

        // Two gateway calls in the same tx
        let mut ctx1 =
            MockCtx::new(&mut rk, &mut journal, &registry, source.clone(), 10_000_000);
        let dest_a = "0xAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA";
        execute_enshrined_contract(
            EnshrinedContracts::TezosXGateway,
            &entrypoint,
            build_http_call_micheline(
                &arena,
                &format!("http://ethereum/{dest_a}"),
                &[],
                &[],
                1,
            ),
            &mut ctx1,
        )
        .unwrap();

        let mut ctx2 = MockCtx::new(&mut rk, &mut journal, &registry, source, 10_000_000);
        let dest_b = "0xBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB";
        execute_enshrined_contract(
            EnshrinedContracts::TezosXGateway,
            &entrypoint,
            build_http_call_micheline(
                &arena,
                &format!("http://ethereum/{dest_b}"),
                &[],
                &[],
                1,
            ),
            &mut ctx2,
        )
        .unwrap();

        // Both calls share the same journal CRAC-ID
        assert_eq!(
            *journal.crac_id(),
            crac_id,
            "journal CRAC-ID must remain unchanged across gateway calls"
        );
    }

    /// Verify that the journal carries the CRAC ID set at construction.
    #[test]
    fn test_journal_carries_crac_id() {
        let id = CracId::new(1, 5);
        let journal = TezosXJournal::new(
            id,
            TezosXHashes::zero(),
            tezos_ethereum::block::BlockConstants::dummy(),
        );
        assert_eq!(*journal.crac_id(), id);
    }

    /// RFC Example 4: Backtracking.
    /// When a CRAC fails, applied events should be transformed to backtracked.
    #[test]
    fn test_crac_event_backtracking() {
        let gateway_kt1 = ContractKt1Hash::try_from_bytes(&GATEWAY_ADDRESS).unwrap();
        let crac_id = CracId::new(0, 10);
        let mut event = make_crac_event(&gateway_kt1, &crac_id);

        // Initially applied
        assert!(event.is_applied());

        // Transform to backtracked (simulates failure in a later internal op)
        event.transform_result_backtrack();

        // Should no longer be applied
        assert!(!event.is_applied());
    }

    /// Verify CRAC event payload encodes the CRAC ID as "runtime_id-tx_index".
    #[test]
    fn test_crac_event_payload_format() {
        let gateway_kt1 = ContractKt1Hash::try_from_bytes(&GATEWAY_ADDRESS).unwrap();
        let crac_id = CracId::new(0, 3);
        let event = make_crac_event(&gateway_kt1, &crac_id);

        let InternalOperationSum::Event(ref e) = event else {
            panic!("expected Event");
        };

        // The payload is Micheline-encoded. Decode it to verify the string.
        let payload_bytes = e.content.payload.as_ref().unwrap();
        let parser = mir::parser::Parser::new();
        let decoded =
            Micheline::decode_raw(&parser.arena, &payload_bytes.0, &mut Gas::default())
                .unwrap()
                .unwrap();

        match decoded {
            Micheline::String(s) => {
                assert_eq!(
                    s, "0-3",
                    "payload should be CRAC ID in runtime_id-tx_index format"
                );
            }
            other => panic!("expected Micheline::String, got {other:?}"),
        }
    }

    // --- From<TransferError> for CracError routing ---
    //
    // These tests pin the routing decision that unifies the regular Tezos
    // pipeline and the gateway HTTP path: kernel-internal failures must
    // route to BlockAbort (block discarded on both paths), and user-facing
    // failures must route to Operation (op-level revert, block continues).

    /// Every infra-class TransferError variant must route to BlockAbort.
    /// If a new infra variant is added, add it here too.
    #[test]
    fn test_infra_variants_route_to_block_abort() {
        use tezos_crypto_rs::hash::ContractKt1Hash;
        use tezos_smart_rollup_keyspace::{Key, Name, ReadKind};
        use tezos_tezlink::operation_result::OriginatedToImplicit;
        let kt1 =
            ContractKt1Hash::from_base58_check("KT18oDJJKXMKhfE1bSuAPGp92pYcwVDiqsPw")
                .unwrap();
        let infra: Vec<TransferError> = vec![
            TransferError::KeySpace(KeySpaceError::read(
                &Name::from_static("/tez/tez_accounts"),
                &Key::from_static(b"/info"),
                ReadKind::Ext(StorageReadErrorKind::NotFound),
            )),
            TransferError::Context(KeyError::KeyTooLarge.into()),
            TransferError::Context(OriginatedToImplicit(kt1).into()),
        ];
        for variant in infra {
            let label = format!("{variant:?}");
            match CracError::from(variant) {
                CracError::BlockAbort(_) => {}
                CracError::Operation(_) => {
                    panic!("{label} must route to BlockAbort, not Operation")
                }
            }
        }
    }

    /// User-facing TransferError variants must route to Operation so the
    /// regular pipeline produces an op-level Failed receipt and the
    /// gateway path returns 4xx (catchable revert).
    #[test]
    fn test_user_facing_variants_route_to_operation() {
        use tezos_protocol::contract::Contract;
        let kt1 =
            ContractKt1Hash::from_base58_check("KT1RJ6PbjHpwc3M5rw5s2Nbmefwbuwbdxton")
                .unwrap();
        let user_facing: Vec<TransferError> = vec![
            TransferError::OutOfGas(OutOfGas),
            TransferError::EmptyImplicitTransfer(Contract::Originated(kt1.clone())),
            TransferError::NoSuchEntrypoint(mir::ast::Entrypoint::default()),
            TransferError::BadContractParameter(Contract::Originated(kt1.clone())),
            TransferError::MirAddressUnsupportedError,
            TransferError::BalanceOverflow(
                tezos_tezlink::operation_result::BalanceOverflow {
                    contract: Contract::Originated(kt1.clone()),
                    balance: Mutez::ZERO,
                    amount: Mutez::ZERO,
                },
            ),
            TransferError::StorageFeesConversion(String::new()),
            TransferError::ContractDoesNotExist(Contract::Originated(kt1)),
        ];
        for variant in user_facing {
            let label = format!("{variant:?}");
            match CracError::from(variant) {
                CracError::Operation(_) => {}
                CracError::BlockAbort(_) => {
                    panic!("{label} must route to Operation, not BlockAbort")
                }
            }
        }
    }

    /// Stub that returns a fixed origin classification regardless of address.
    /// Used to drive `read_and_resolve_routing` without instantiating a full ctx.
    struct OriginLookupStub(Option<Origin>);

    impl HasOriginLookup for OriginLookupStub {
        fn read_origin_for_address(
            &self,
            _address: &AddressHash,
        ) -> Result<Option<Origin>, OriginReadError> {
            Ok(self.0.clone())
        }
    }

    fn alias_origin(runtime: RuntimeId, native_address: &str) -> Origin {
        Origin::Alias(AliasInfo {
            runtime,
            native_address: native_address.to_string(),
        })
    }

    fn some_address() -> AddressHash {
        AddressHash::from_base58_check("tz1KqTpEZ7Yob7QbPE4Hy4Wo8fHG8LhKxZSx").unwrap()
    }

    #[test]
    fn routing_returns_round_trip_for_matching_alias() {
        let stub = OriginLookupStub(Some(alias_origin(
            RuntimeId::Ethereum,
            "0xabcdef0123456789abcdef0123456789abcdef01",
        )));
        match read_and_resolve_routing(&stub, &some_address(), RuntimeId::Ethereum)
            .unwrap()
        {
            RoutingDecision::RoundTrip(target) => {
                assert_eq!(target, "0xabcdef0123456789abcdef0123456789abcdef01")
            }
            other => panic!(
                "expected RoundTrip, got {:?}",
                std::mem::discriminant(&other)
            ),
        }
    }

    #[test]
    fn routing_returns_native_for_native_origin() {
        let stub = OriginLookupStub(Some(Origin::Native));
        assert!(matches!(
            read_and_resolve_routing(&stub, &some_address(), RuntimeId::Ethereum)
                .unwrap(),
            RoutingDecision::Native,
        ));
    }

    #[test]
    fn routing_returns_native_for_unrecorded_source() {
        let stub = OriginLookupStub(None);
        assert!(matches!(
            read_and_resolve_routing(&stub, &some_address(), RuntimeId::Ethereum)
                .unwrap(),
            RoutingDecision::Native,
        ));
    }

    #[test]
    fn routing_returns_transitive_for_mismatched_runtime() {
        // Path-independence: the recorded info is the basis for
        // derivation toward a third target. Unreachable in two
        // runtime mode.
        let stub = OriginLookupStub(Some(alias_origin(RuntimeId::Tezos, "tz1abcdef")));
        match read_and_resolve_routing(&stub, &some_address(), RuntimeId::Ethereum)
            .unwrap()
        {
            RoutingDecision::Transitive(info) => {
                assert_eq!(info.runtime, RuntimeId::Tezos);
                assert_eq!(info.native_address, "tz1abcdef");
            }
            other => panic!(
                "expected Transitive, got {:?}",
                std::mem::discriminant(&other)
            ),
        }
    }

    #[test]
    fn test_tezosx_resolve_source_alias_readonly() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let registry = MockRegistry::new("KT1_mock_alias".to_string());
        let source = AddressHash::from_bytes(&[
            0x00, 0x00, 0x6b, 0x82, 0x19, 0x8e, 0xb6, 0x4a, 0x5f, 0x10, 0x19, 0x24, 0x42,
            0x40, 0xe0, 0x7c, 0xb2, 0x85, 0x22, 0x76, 0xa0, 0x05,
        ])
        .unwrap();
        let mut journal = TezosXJournal::new(
            CracId::new(1, 0),
            TezosXHashes::zero(),
            tezos_ethereum::block::BlockConstants::dummy(),
        );
        let ctx =
            MockCtx::new(&mut rk, &mut journal, &registry, source.clone(), 10_000_000);
        let (_alias, runtime) = tezosx_resolve_source_alias_readonly(
            &ctx,
            &registry,
            &source,
            RuntimeId::Tezos,
        )
        .unwrap();
        // Tezos target short-circuits to the source's own (Tezos) runtime.
        assert_eq!(runtime, RuntimeId::Tezos);
        // The registry is read from but not written to: the handler only
        // needs to query the alias for routing resolution.
        assert!(registry.serve_calls.borrow().is_empty());
    }

    #[test]
    fn resolve_source_alias_readonly_round_trip_reports_target_runtime() {
        // An EVM-origin alias resolves back to its native EVM address
        // (`RoundTrip`), so the reported runtime is the target (Ethereum)
        // rather than defaulting `X-Tezos-Source-Runtime` to Tezos.
        let stub = OriginLookupStub(Some(alias_origin(
            RuntimeId::Ethereum,
            "0xabcdef0123456789abcdef0123456789abcdef01",
        )));
        let registry = MockRegistry::new("unused");
        let (alias, runtime) = tezosx_resolve_source_alias_readonly(
            &stub,
            &registry,
            &some_address(),
            RuntimeId::Ethereum,
        )
        .unwrap();
        assert_eq!(alias, "0xabcdef0123456789abcdef0123456789abcdef01");
        assert_eq!(runtime, RuntimeId::Ethereum);
    }

    #[test]
    fn resolve_source_alias_readonly_native_reports_tezos() {
        // A Tezos-native source resolves to a Tezos runtime tag.
        let stub = OriginLookupStub(Some(Origin::Native));
        let registry = MockRegistry::new("KT1_alias");
        let (_alias, runtime) = tezosx_resolve_source_alias_readonly(
            &stub,
            &registry,
            &some_address(),
            RuntimeId::Ethereum,
        )
        .unwrap();
        assert_eq!(runtime, RuntimeId::Tezos);
    }

    // ── originOf / resolveAddress synthetic views ─────────────────────────────

    use tezosx_interfaces::testing::StubRegistry;

    fn make_gas(milligas: u64) -> crate::gas::TezlinkOperationGas {
        crate::gas::TezlinkOperationGas::start_milligas(milligas).unwrap()
    }

    /// Decode an `originOf` result (type `or unit (or nat (pair nat string))`)
    /// into a human-readable tuple for test assertions.
    /// Returns `(kind, home_runtime_u64, native_str)` where:
    ///   kind 0 = Unknown, 1 = Native, 2 = Alias.
    fn decode_origin_of(tv: &TypedValue<'_>) -> (u64, u64, String) {
        use mir::ast::or::Or;
        let TypedValue::Or(outer) = tv else {
            panic!("expected Or, got: {tv:?}")
        };
        match outer {
            Or::Left(_) => (0, 0, String::new()), // Unknown
            Or::Right(right) => {
                let TypedValue::Or(inner) = right.as_ref() else {
                    panic!("expected inner Or")
                };
                match inner {
                    Or::Left(nat) => {
                        let TypedValue::Nat(n) = nat.as_ref() else {
                            panic!("expected Nat")
                        };
                        let runtime_u64 =
                            if n.is_zero() { 0 } else { n.to_u64_digits()[0] };
                        (1, runtime_u64, String::new()) // Native
                    }
                    Or::Right(pair) => {
                        let TypedValue::Pair(home_rc, addr_rc) = pair.as_ref() else {
                            panic!("expected Pair")
                        };
                        let TypedValue::Nat(n) = home_rc.as_ref() else {
                            panic!("expected Nat")
                        };
                        let TypedValue::String(s) = addr_rc.as_ref() else {
                            panic!("expected String")
                        };
                        let home = if n.is_zero() { 0 } else { n.to_u64_digits()[0] };
                        (2, home, s.clone()) // Alias
                    }
                }
            }
        }
    }

    /// Decode a `resolveAddress` result (type `option (pair nat string)`)
    /// into `None` or `Some((resolution_nat, translated_str))`.
    fn decode_resolve_address(tv: &TypedValue<'_>) -> Option<(u64, String)> {
        let TypedValue::Option(inner) = tv else {
            panic!("expected Option, got: {tv:?}")
        };
        let pair_rc = inner.as_ref()?;
        let TypedValue::Pair(nat_rc, str_rc) = pair_rc.as_ref() else {
            panic!("expected Pair inside Option")
        };
        let TypedValue::Nat(n) = nat_rc.as_ref() else {
            panic!("expected Nat")
        };
        let TypedValue::String(s) = str_rc.as_ref() else {
            panic!("expected String")
        };
        let resolution = if n.is_zero() { 0 } else { n.to_u64_digits()[0] };
        Some((resolution, s.clone()))
    }

    // ── originOf tests ─────────────────────────────────────────────────────

    #[test]
    fn origin_of_tezos_native() {
        let mut host = MockKernelHost::default();
        let rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let registry = StubRegistry::with_classification(Classification::Native);
        let mut gas = make_gas(10_000_000);
        let result = dispatch_origin_of_get(
            &rk,
            &mut gas,
            &registry,
            "tz1KqTpEZ7Yob7QbPE4Hy4Wo8fHG8LhKxZSx",
            &num_bigint::BigUint::from(0u64), // Tezos = 0
        );
        let tv = result.expect("should succeed");
        // Expected: Right (Left (Nat 0)) — Native(Tezos)
        let (kind, home, _) = decode_origin_of(&tv);
        assert_eq!(kind, 1, "expected Native");
        assert_eq!(home, 0, "home runtime should be Tezos (0)");
    }

    #[test]
    fn origin_of_tezos_alias_to_evm() {
        let mut host = MockKernelHost::default();
        let rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let evm_addr = "0xaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa";
        let alias_info = tezosx_interfaces::AliasInfo {
            runtime: RuntimeId::Ethereum,
            native_address: evm_addr.to_string(),
        };
        let registry =
            StubRegistry::with_classification(Classification::Alias(alias_info));
        let mut gas = make_gas(10_000_000);
        let result = dispatch_origin_of_get(
            &rk,
            &mut gas,
            &registry,
            "tz1KqTpEZ7Yob7QbPE4Hy4Wo8fHG8LhKxZSx",
            &num_bigint::BigUint::from(0u64),
        );
        let tv = result.expect("should succeed");
        // Expected: Right (Right (Pair(Nat(1), String(evm_addr)))) — Alias(Ethereum, addr)
        let (kind, home, native_str) = decode_origin_of(&tv);
        assert_eq!(kind, 2, "expected Alias");
        assert_eq!(home, 1, "home runtime should be Ethereum (1)");
        assert_eq!(native_str, evm_addr);
    }

    #[test]
    fn origin_of_evm_native() {
        let mut host = MockKernelHost::default();
        let rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let registry = StubRegistry::with_classification(Classification::Native);
        let mut gas = make_gas(10_000_000);
        let result = dispatch_origin_of_get(
            &rk,
            &mut gas,
            &registry,
            "0xaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa",
            &num_bigint::BigUint::from(1u64), // Ethereum = 1
        );
        let tv = result.expect("should succeed");
        // Expected: Right (Left (Nat 1)) — Native(Ethereum)
        let (kind, home, _) = decode_origin_of(&tv);
        assert_eq!(kind, 1, "expected Native");
        assert_eq!(home, 1, "home runtime should be Ethereum (1)");
    }

    #[test]
    fn origin_of_evm_unknown_no_backstop() {
        let mut host = MockKernelHost::default();
        let rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let registry = StubRegistry::with_classification(Classification::Unknown);
        let mut gas = make_gas(10_000_000);
        let result = dispatch_origin_of_get(
            &rk,
            &mut gas,
            &registry,
            "0xaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa",
            &num_bigint::BigUint::from(1u64),
        );
        let tv = result.expect("should succeed");
        // Expected: Left Unit — Unknown
        let (kind, _, _) = decode_origin_of(&tv);
        assert_eq!(kind, 0, "expected Unknown");
    }

    #[test]
    fn origin_of_evm_with_backstop_native() {
        let mut host = MockKernelHost::default();
        let rk = RuntimeKeyspaces::init(&mut host).unwrap();
        // When the code-presence back-stop fires on an unclassified EVM
        // address, `read_origin` classifies the address as Native. The
        // actual gas accounting (ALIAS_LOOKUP_COST) is tested in
        // `tezosx-ethereum-runtime` against the real EVM impl.
        // Here we verify that `dispatch_origin_of_get` correctly encodes
        // the Native result when `read_origin` returns Native.
        let registry = StubRegistry::with_classification(Classification::Native);
        let mut gas = make_gas(10_000_000);
        let result = dispatch_origin_of_get(
            &rk,
            &mut gas,
            &registry,
            "0xbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb",
            &num_bigint::BigUint::from(1u64),
        );
        let tv = result.expect("should succeed");
        let (kind, home, _) = decode_origin_of(&tv);
        assert_eq!(kind, 1, "expected Native");
        assert_eq!(home, 1, "home runtime should be Ethereum (1)");
    }

    #[test]
    fn origin_of_evm_alias_to_tezos() {
        let mut host = MockKernelHost::default();
        let rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let tezos_addr = "tz1KqTpEZ7Yob7QbPE4Hy4Wo8fHG8LhKxZSx";
        let alias_info = tezosx_interfaces::AliasInfo {
            runtime: RuntimeId::Tezos,
            native_address: tezos_addr.to_string(),
        };
        let registry =
            StubRegistry::with_classification(Classification::Alias(alias_info));
        let mut gas = make_gas(10_000_000);
        let result = dispatch_origin_of_get(
            &rk,
            &mut gas,
            &registry,
            "0xaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa",
            &num_bigint::BigUint::from(1u64),
        );
        let tv = result.expect("should succeed");
        let (kind, home, native_str) = decode_origin_of(&tv);
        assert_eq!(kind, 2, "expected Alias");
        assert_eq!(home, 0, "home runtime should be Tezos (0)");
        assert_eq!(native_str, tezos_addr);
    }

    #[test]
    fn origin_of_invalid_runtime_id_returns_failwith() {
        let mut host = MockKernelHost::default();
        let rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let registry = StubRegistry::with_classification(Classification::Unknown);
        let mut gas = make_gas(10_000_000);
        let result = dispatch_origin_of_get(
            &rk,
            &mut gas,
            &registry,
            "tz1abc",
            &num_bigint::BigUint::from(9u64), // 9 is not a valid RuntimeId
        );
        match result {
            Err(mir::interpreter::InterpretError::FailedWith { ref with, .. }) => {
                assert_eq!(with.0, invalid_runtime_id_payload(9));
            }
            other => panic!("expected FailedWith INVALID_RUNTIME_ID, got: {other:?}"),
        }
    }

    /// The binary Micheline of `Pair "INVALID_RUNTIME_ID" received`, the
    /// payload of the `FAILWITH` of an invalid runtime ID.
    fn invalid_runtime_id_payload(received: u64) -> Vec<u8> {
        use mir::ast::annotations::NO_ANNS;
        let args = [
            Micheline::from("INVALID_RUNTIME_ID"),
            Micheline::Int(BigInt::from(received)),
        ];
        Micheline::App(Prim::Pair, &args, NO_ANNS)
            .encode(&mut Gas::default())
            .unwrap()
            .unwrap()
    }

    // ── resolveAddress tests ───────────────────────────────────────────────

    #[test]
    fn resolve_address_same_source_valid() {
        let mut host = MockKernelHost::default();
        let rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let registry = StubRegistry::with_classification(Classification::Unknown);
        let mut gas = make_gas(10_000_000);
        let addr = "tz1KqTpEZ7Yob7QbPE4Hy4Wo8fHG8LhKxZSx";
        let result = dispatch_resolve_address_get(
            &rk,
            &mut gas,
            &registry,
            addr,
            &num_bigint::BigUint::from(0u64), // source = Tezos
            &num_bigint::BigUint::from(0u64), // target = Tezos (same)
        );
        let tv = result.expect("should succeed");
        // Expected: Some(Pair(Nat(0 = Recorded), String(addr)))
        let resolved = decode_resolve_address(&tv);
        assert!(resolved.is_some(), "expected Some");
        let (res, translated) = resolved.unwrap();
        assert_eq!(res, 0, "expected Recorded");
        assert_eq!(translated, addr);
    }

    #[test]
    fn resolve_address_same_source_malformed() {
        let mut host = MockKernelHost::default();
        let rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let registry = StubRegistry::with_classification(Classification::Unknown);
        let mut gas = make_gas(10_000_000);
        let result = dispatch_resolve_address_get(
            &rk,
            &mut gas,
            &registry,
            "not-an-address",
            &num_bigint::BigUint::from(0u64),
            &num_bigint::BigUint::from(0u64),
        );
        let tv = result.expect("should succeed");
        // Expected: None (malformed)
        assert!(
            decode_resolve_address(&tv).is_none(),
            "expected None for malformed address"
        );
    }

    #[test]
    fn resolve_address_alias_direct_to_target() {
        let mut host = MockKernelHost::default();
        let rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let evm_addr = "0xcccccccccccccccccccccccccccccccccccccccc";
        let alias_info = tezosx_interfaces::AliasInfo {
            runtime: RuntimeId::Ethereum,
            native_address: evm_addr.to_string(),
        };
        let registry =
            StubRegistry::with_classification(Classification::Alias(alias_info));
        let mut gas = make_gas(10_000_000);
        let result = dispatch_resolve_address_get(
            &rk,
            &mut gas,
            &registry,
            "tz1KqTpEZ7Yob7QbPE4Hy4Wo8fHG8LhKxZSx",
            &num_bigint::BigUint::from(0u64), // source = Tezos
            &num_bigint::BigUint::from(1u64), // target = Ethereum
        );
        let tv = result.expect("should succeed");
        let resolved = decode_resolve_address(&tv);
        assert!(resolved.is_some(), "expected Some");
        let (res, translated) = resolved.unwrap();
        assert_eq!(res, 0, "expected Recorded");
        assert_eq!(translated, evm_addr);
    }

    #[test]
    fn resolve_address_native_derives_recorded() {
        let mut host = MockKernelHost::default();
        let rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let derived = "0xdddddddddddddddddddddddddddddddddddddddd";
        let tezos_addr = "tz1KqTpEZ7Yob7QbPE4Hy4Wo8fHG8LhKxZSx";
        // Destination check returns an alias pointing back to source → Recorded.
        let dest_class = Classification::Alias(tezosx_interfaces::AliasInfo {
            runtime: RuntimeId::Tezos,
            native_address: tezos_addr.to_string(),
        });
        let registry = StubRegistry::with_alias_and_expected_runtime(
            Classification::Native,
            derived,
            Some(dest_class),
            RuntimeId::Ethereum,
        );
        let mut gas = make_gas(10_000_000);
        let result = dispatch_resolve_address_get(
            &rk,
            &mut gas,
            &registry,
            tezos_addr,
            &num_bigint::BigUint::from(0u64), // source = Tezos
            &num_bigint::BigUint::from(1u64), // target = Ethereum
        );
        let tv = result.expect("should succeed");
        let resolved = decode_resolve_address(&tv);
        assert!(resolved.is_some(), "expected Some");
        let (res, translated) = resolved.unwrap();
        assert_eq!(res, 0, "expected Recorded");
        assert_eq!(translated, derived);
    }

    #[test]
    fn resolve_address_native_derives_unrecorded() {
        let mut host = MockKernelHost::default();
        let rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let derived = "0xeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee";
        let tezos_addr = "tz1KqTpEZ7Yob7QbPE4Hy4Wo8fHG8LhKxZSx";
        // Destination check returns Unknown → Derived (1).
        let registry = StubRegistry::with_alias_and_expected_runtime(
            Classification::Native,
            derived,
            Some(Classification::Unknown),
            RuntimeId::Ethereum,
        );
        let mut gas = make_gas(10_000_000);
        let result = dispatch_resolve_address_get(
            &rk,
            &mut gas,
            &registry,
            tezos_addr,
            &num_bigint::BigUint::from(0u64), // source = Tezos
            &num_bigint::BigUint::from(1u64), // target = Ethereum
        );
        let tv = result.expect("should succeed");
        let resolved = decode_resolve_address(&tv);
        assert!(resolved.is_some(), "expected Some");
        let (res, translated) = resolved.unwrap();
        assert_eq!(res, 1, "expected Derived");
        assert_eq!(translated, derived);
    }

    #[test]
    fn resolve_address_unknown_returns_none() {
        let mut host = MockKernelHost::default();
        let rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let registry = StubRegistry::with_classification(Classification::Unknown);
        let mut gas = make_gas(10_000_000);
        let result = dispatch_resolve_address_get(
            &rk,
            &mut gas,
            &registry,
            "tz1KqTpEZ7Yob7QbPE4Hy4Wo8fHG8LhKxZSx",
            &num_bigint::BigUint::from(0u64),
            &num_bigint::BigUint::from(1u64),
        );
        let tv = result.expect("should succeed");
        assert!(
            decode_resolve_address(&tv).is_none(),
            "expected None for unknown address"
        );
    }

    // ── missing row tests ─────────────────────────────────────────────────

    #[test]
    fn origin_of_tezos_unknown_returns_unknown() {
        // Tezos source, no `/origin` record → Unknown (Left Unit).
        // No code-presence back-stop for Tezos sources (back-stop only applies to EVM).
        let mut host = MockKernelHost::default();
        let rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let registry = StubRegistry::with_classification(Classification::Unknown);
        let mut gas = make_gas(10_000_000);
        let result = dispatch_origin_of_get(
            &rk,
            &mut gas,
            &registry,
            "tz1KqTpEZ7Yob7QbPE4Hy4Wo8fHG8LhKxZSx",
            &num_bigint::BigUint::from(0u64), // source = Tezos
        );
        let tv = result.expect("should succeed");
        let (kind, _, _) = decode_origin_of(&tv);
        assert_eq!(kind, 0, "expected Unknown for Tezos with no origin record");
    }

    #[test]
    fn origin_of_malformed_addr_tezos_returns_unknown() {
        // Tezos source, malformed address (neither tz1*/KT1* nor 0x*) → Unknown.
        let mut host = MockKernelHost::default();
        let rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let registry = StubRegistry::with_classification(Classification::Unknown);
        let mut gas = make_gas(10_000_000);
        let result = dispatch_origin_of_get(
            &rk,
            &mut gas,
            &registry,
            "not_a_valid_address_at_all",
            &num_bigint::BigUint::from(0u64), // source = Tezos
        );
        let tv = result.expect("should succeed");
        let (kind, _, _) = decode_origin_of(&tv);
        assert_eq!(
            kind, 0,
            "expected Unknown for malformed address (Tezos source)"
        );
    }

    #[test]
    fn origin_of_malformed_addr_evm_returns_unknown() {
        // EVM source, malformed address → Unknown.
        let mut host = MockKernelHost::default();
        let rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let registry = StubRegistry::with_classification(Classification::Unknown);
        let mut gas = make_gas(10_000_000);
        let result = dispatch_origin_of_get(
            &rk,
            &mut gas,
            &registry,
            "not_a_valid_address_at_all",
            &num_bigint::BigUint::from(1u64), // source = Ethereum
        );
        let tv = result.expect("should succeed");
        let (kind, _, _) = decode_origin_of(&tv);
        assert_eq!(
            kind, 0,
            "expected Unknown for malformed address (EVM source)"
        );
    }

    #[test]
    fn resolve_address_evm_unknown_with_bytecode_falls_into_derivation() {
        // EVM source, no `/origin` record, but non-empty bytecode → back-stop fires,
        // effective origin becomes Native, derivation runs.
        // No inverse alias on the destination side → Derived (1).
        // The actual gas accounting of the back-stop is tested in tezosx-ethereum-runtime.
        let mut host = MockKernelHost::default();
        let rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let derived = "0xffffffffffffffffffffffffffffffffffffffff";
        // source_classification = Native (back-stop result), destination_classification = Unknown.
        let registry = StubRegistry::with_alias_and_expected_runtime(
            Classification::Native,
            derived,
            Some(Classification::Unknown),
            RuntimeId::Tezos,
        );
        let mut gas = make_gas(10_000_000);
        let result = dispatch_resolve_address_get(
            &rk,
            &mut gas,
            &registry,
            "0xaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa",
            &num_bigint::BigUint::from(1u64), // source = Ethereum
            &num_bigint::BigUint::from(0u64), // target = Tezos
        );
        let tv = result.expect("should succeed");
        let resolved = decode_resolve_address(&tv);
        assert!(
            resolved.is_some(),
            "expected Some — backstop treats as Native"
        );
        let (res, translated) = resolved.unwrap();
        assert_eq!(res, RESOLUTION_DERIVED_NAT, "expected Derived (1)");
        assert_eq!(translated, derived);
    }

    #[test]
    fn resolve_address_native_evm_lowercases_basis_for_derivation() {
        // Mixed-case EVM hex input must be canonicalized to lowercase
        // before being passed as the basis to `compute_alias`, otherwise
        // a Michelson caller passing `0xDDdd...` and a Solidity caller
        // passing the same address would derive different KT1 aliases.
        // The StubRegistry asserts the basis passed to `compute_alias`.
        let mut host = MockKernelHost::default();
        let rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let mixed_case = "0xDDddDDddDDddDDddDDddDDddDDddDDddDDddDDdd";
        let lowercase = "0xdddddddddddddddddddddddddddddddddddddddd";
        let derived = "tz1KqTpEZ7Yob7QbPE4Hy4Wo8fHG8LhKxZSx";
        let registry = StubRegistry::with_alias_and_expected_runtime(
            Classification::Native,
            derived,
            Some(Classification::Unknown),
            RuntimeId::Tezos,
        )
        .expecting_native_address(lowercase.to_string());
        let mut gas = make_gas(10_000_000);
        let result = dispatch_resolve_address_get(
            &rk,
            &mut gas,
            &registry,
            mixed_case,
            &num_bigint::BigUint::from(1u64), // source = Ethereum
            &num_bigint::BigUint::from(0u64), // target = Tezos
        );
        let tv = result.expect("should succeed");
        let resolved = decode_resolve_address(&tv);
        let (res, translated) = resolved.expect("expected Some");
        assert_eq!(res, RESOLUTION_DERIVED_NAT, "expected Derived (1)");
        assert_eq!(translated, derived);
    }

    #[test]
    fn resolve_address_invalid_runtime_id() {
        let mut host = MockKernelHost::default();
        let rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let registry = StubRegistry::with_classification(Classification::Unknown);
        let mut gas = make_gas(10_000_000);
        let result = dispatch_resolve_address_get(
            &rk,
            &mut gas,
            &registry,
            "tz1abc",
            &num_bigint::BigUint::from(99u64), // invalid
            &num_bigint::BigUint::from(1u64),
        );
        match result {
            Err(mir::interpreter::InterpretError::FailedWith { ref with, .. }) => {
                assert_eq!(with.0, invalid_runtime_id_payload(99));
            }
            other => panic!("expected FailedWith INVALID_RUNTIME_ID, got: {other:?}"),
        }
    }

    /// Build a minimal `MockCtx` with a generously-sized operation-gas
    /// counter so the focus of the storage-cost tests stays on the
    /// accumulator, not on gas exhaustion.
    fn classify_test_ctx<'rk, 'j, 'r, 'host>(
        rk: &'rk mut MockRuntimeKeyspaces<'host>,
        journal: &'j mut TezosXJournal,
        registry: &'r MockRegistry,
    ) -> MockCtx<'rk, 'j, 'r, 'host, MockKernelHost, MockRegistry> {
        let mut ctx = MockCtx::new(
            rk,
            journal,
            registry,
            AddressHash::from_bytes(&[0u8; 22]).unwrap(),
            0,
        );
        ctx.operation_gas = crate::gas::TezlinkOperationGas::start_milligas(
            tezosx_constants::MICHELSON_MAX_MILLIGAS_PER_OPERATION,
        )
        .unwrap();
        ctx
    }

    fn make_journal() -> TezosXJournal {
        TezosXJournal::new(
            CracId::new(1, 0),
            TezosXHashes::zero(),
            tezos_ethereum::block::BlockConstants::dummy(),
        )
    }

    /// 2xx response carrying `X-Tezos-Storage-Cost: V` accumulates `V`
    /// into the caller frame's `delegated_storage_cost`.
    #[test]
    fn test_classify_and_charge_crac_response_accumulates_storage_cost_header() {
        let response = http::Response::builder()
            .status(http::status::StatusCode::OK)
            .header(X_TEZOS_GAS_CONSUMED, "1000")
            .header(X_TEZOS_STORAGE_COST, "12345")
            .body(vec![])
            .unwrap();
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let mut journal = make_journal();
        let registry = MockRegistry::new("KT1_mock_alias");
        let mut ctx = classify_test_ctx(&mut rk, &mut journal, &registry);
        assert_eq!(ctx.delegated_storage_cost(), Mutez::ZERO);
        classify_and_charge_crac_response(response, &mut ctx)
            .expect("2xx response must not error");
        assert_eq!(
            ctx.delegated_storage_cost(),
            Mutez::try_from(12345u64).unwrap()
        );
    }

    /// 2xx response with no `X-Tezos-Storage-Cost` header leaves the
    /// accumulator untouched — the callee chose not to delegate.
    #[test]
    fn test_classify_and_charge_crac_response_absent_header_no_accumulation() {
        let response = http::Response::builder()
            .status(http::status::StatusCode::OK)
            .header(X_TEZOS_GAS_CONSUMED, "1000")
            .body(vec![])
            .unwrap();
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let mut journal = make_journal();
        let registry = MockRegistry::new("KT1_mock_alias");
        let mut ctx = classify_test_ctx(&mut rk, &mut journal, &registry);
        classify_and_charge_crac_response(response, &mut ctx)
            .expect("2xx response must not error");
        assert_eq!(ctx.delegated_storage_cost(), Mutez::ZERO);
    }

    /// Two successive 2xx responses on the same ctx sum their delegated
    /// storage costs into the accumulator.
    #[test]
    fn test_classify_and_charge_crac_response_sums_across_returns() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let mut journal = make_journal();
        let registry = MockRegistry::new("KT1_mock_alias");
        let mut ctx = classify_test_ctx(&mut rk, &mut journal, &registry);

        let first = http::Response::builder()
            .status(http::status::StatusCode::OK)
            .header(X_TEZOS_GAS_CONSUMED, "1000")
            .header(X_TEZOS_STORAGE_COST, "100")
            .body(vec![])
            .unwrap();
        classify_and_charge_crac_response(first, &mut ctx).unwrap();
        let second = http::Response::builder()
            .status(http::status::StatusCode::OK)
            .header(X_TEZOS_GAS_CONSUMED, "1000")
            .header(X_TEZOS_STORAGE_COST, "250")
            .body(vec![])
            .unwrap();
        classify_and_charge_crac_response(second, &mut ctx).unwrap();
        assert_eq!(
            ctx.delegated_storage_cost(),
            Mutez::try_from(350u64).unwrap()
        );
    }

    /// On a non-2xx response the storage-cost header — present or
    /// not — is ignored.
    #[test]
    fn test_classify_and_charge_crac_response_ignores_header_on_non_2xx() {
        let response = http::Response::builder()
            .status(http::status::StatusCode::BAD_REQUEST)
            .header(X_TEZOS_GAS_CONSUMED, "1000")
            .header(X_TEZOS_STORAGE_COST, "999")
            .body(b"bad".to_vec())
            .unwrap();
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let mut journal = make_journal();
        let registry = MockRegistry::new("KT1_mock_alias");
        let mut ctx = classify_test_ctx(&mut rk, &mut journal, &registry);
        let result = classify_and_charge_crac_response(response, &mut ctx);
        assert!(result.is_err(), "4xx must surface an error");
        assert_eq!(
            ctx.delegated_storage_cost(),
            Mutez::ZERO,
            "header on non-2xx must not accumulate"
        );
    }

    /// A `X-Tezos-Storage-Cost` header value past the mutez domain
    /// (`> i64::MAX`) reverts the CRAC call — a catchable operation-level
    /// error, never a block abort — and leaves the accumulator untouched.
    #[test]
    fn test_classify_and_charge_crac_response_storage_cost_out_of_domain_reverts() {
        let response = http::Response::builder()
            .status(http::status::StatusCode::OK)
            .header(X_TEZOS_GAS_CONSUMED, "1000")
            .header(X_TEZOS_STORAGE_COST, u64::MAX.to_string())
            .body(vec![])
            .unwrap();
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let mut journal = make_journal();
        let registry = MockRegistry::new("KT1_mock_alias");
        let mut ctx = classify_test_ctx(&mut rk, &mut journal, &registry);
        let result = classify_and_charge_crac_response(response, &mut ctx);
        assert!(
            matches!(
                result,
                Err(CracError::Operation(TransferError::StorageFeesConversion(_)))
            ),
            "an out-of-domain storage cost must revert the operation, not abort the block: {result:?}"
        );
        assert_eq!(ctx.delegated_storage_cost(), Mutez::ZERO);
    }

    /// Two in-domain `X-Tezos-Storage-Cost` headers whose sum overflows
    /// the mutez domain revert the CRAC call on the second response — a
    /// catchable operation-level error, never a block abort.
    #[test]
    fn test_classify_and_charge_crac_response_storage_cost_sum_overflow_reverts() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let mut journal = make_journal();
        let registry = MockRegistry::new("KT1_mock_alias");
        let mut ctx = classify_test_ctx(&mut rk, &mut journal, &registry);

        let first = http::Response::builder()
            .status(http::status::StatusCode::OK)
            .header(X_TEZOS_GAS_CONSUMED, "1000")
            .header(X_TEZOS_STORAGE_COST, Mutez::MAX.as_u64().to_string())
            .body(vec![])
            .unwrap();
        classify_and_charge_crac_response(first, &mut ctx)
            .expect("a single in-domain header must not error");
        assert_eq!(ctx.delegated_storage_cost(), Mutez::MAX);

        let second = http::Response::builder()
            .status(http::status::StatusCode::OK)
            .header(X_TEZOS_GAS_CONSUMED, "1000")
            .header(X_TEZOS_STORAGE_COST, "1")
            .body(vec![])
            .unwrap();
        let result = classify_and_charge_crac_response(second, &mut ctx);
        assert!(
            matches!(
                result,
                Err(CracError::Operation(TransferError::StorageFeesConversion(_)))
            ),
            "an accumulator overflow must revert the operation, not abort the block: {result:?}"
        );
        assert_eq!(
            ctx.delegated_storage_cost(),
            Mutez::MAX,
            "a reverted accumulation must not mutate the accumulator"
        );
    }

    // ── Synthetic CRAC marker predicate tests ──────────────────────────

    fn make_marker_event(tag: &str, null_sender: bool) -> InternalOperationSum {
        use mir::ast::annotations::NO_ANNS;
        use mir::lexer;
        use tezos_protocol::contract::Contract;
        use tezos_smart_rollup::types::PublicKeyHash;
        use tezos_tezlink::operation_result::{
            EventContent, EventSuccess, InternalContentWithMetadata,
        };

        let ty = Micheline::App(lexer::Prim::string, &[], NO_ANNS)
            .encode(&mut Gas::default())
            .unwrap()
            .unwrap();
        let payload = Micheline::from("1-0".to_string())
            .encode(&mut Gas::default())
            .unwrap()
            .unwrap();

        let sender = if null_sender {
            Contract::Implicit(PublicKeyHash::from_b58check(crate::NULL_PKH).unwrap())
        } else {
            Contract::Originated(
                ContractKt1Hash::from_base58_check(
                    "KT18amZmM5W7qDWVt2pH6uj7sCEd3kbzLrHT",
                )
                .unwrap(),
            )
        };

        InternalOperationSum::Event(InternalContentWithMetadata {
            content: EventContent {
                tag: Some(mir::ast::Entrypoint::from_string_unchecked(tag.into())),
                payload: Some(payload.into()),
                ty: ty.into(),
            },
            sender,
            nonce: 0,
            result: ContentResult::Applied(EventSuccess {
                consumed_milligas: tezos_data_encoding::types::Narith(0u64.into()),
            }),
        })
    }

    #[test]
    fn synthetic_crac_marker_tag_begin_null_sender() {
        let iop = make_marker_event(SYNTHETIC_CRAC_EVENT_TAG, true);
        assert_eq!(
            synthetic_crac_marker_tag(&iop),
            Some(SYNTHETIC_CRAC_EVENT_TAG),
            "null sender + tag 'cross_runtime_call' must return Some(SYNTHETIC_CRAC_EVENT_TAG)"
        );
    }

    #[test]
    fn synthetic_crac_marker_tag_end_null_sender() {
        let iop = make_marker_event(SYNTHETIC_CRAC_END_EVENT_TAG, true);
        assert_eq!(
            synthetic_crac_marker_tag(&iop),
            Some(SYNTHETIC_CRAC_END_EVENT_TAG),
            "null sender + tag 'cross_runtime_call_end' must return Some(SYNTHETIC_CRAC_END_EVENT_TAG)"
        );
    }

    #[test]
    fn synthetic_crac_marker_tag_deposit_null_sender_returns_none() {
        // Tag conjunction: null sender with tag "deposit" (bridge event)
        // must return None — the tag conjunct is load-bearing.
        let iop = make_marker_event("deposit", true);
        assert_eq!(
            synthetic_crac_marker_tag(&iop),
            None,
            "null sender + tag 'deposit' must return None (tag conjunction is load-bearing)"
        );
    }

    #[test]
    fn synthetic_crac_marker_tag_begin_kt1_sender_returns_none() {
        // User EMIT with tag "cross_runtime_call" but non-null sender must return None.
        let iop = make_marker_event(SYNTHETIC_CRAC_EVENT_TAG, false);
        assert_eq!(
            synthetic_crac_marker_tag(&iop),
            None,
            "KT1 sender + tag 'cross_runtime_call' must return None (sender must be null)"
        );
    }

    #[test]
    fn synthetic_crac_marker_tag_end_kt1_sender_returns_none() {
        // Forged user EMIT with tag "cross_runtime_call_end" from a KT1 must return None.
        let iop = make_marker_event(SYNTHETIC_CRAC_END_EVENT_TAG, false);
        assert_eq!(
            synthetic_crac_marker_tag(&iop),
            None,
            "KT1 sender + tag 'cross_runtime_call_end' must return None (sender must be null)"
        );
    }

    // ── charge_persisted_error tests ─────────────────────────────────────────

    fn make_operation_gas(milligas: u64) -> crate::gas::TezlinkOperationGas {
        crate::gas::TezlinkOperationGas::start_milligas(milligas)
            .expect("milligas within limit")
    }

    /// A `TransferError` whose message ends with `len` bytes, so that the test
    /// controls its size. A typechecking error would not do: its message is a
    /// constant description.
    fn error_of_length(len: usize) -> TransferError {
        TransferError::GatewayError("x".repeat(len))
    }

    /// An error body is charged at the per-word
    /// rate, against the size *actually persisted*.  The failed CRAC receipt
    /// stores the error once (on the synthetic alias(E_1)→target
    /// failed-transfer internal op), so the charge equals
    /// `PERSISTED_ERROR_PER_BYTE_MILLIGAS * len` where `len` is the encoded
    /// length of `ApplyOperationError::Transfer(error)`.
    #[test]
    fn charge_persisted_error_charges_per_byte() {
        let err = error_of_length(10);
        // Persisted once in the receipt (alias→target internal op only).
        let wrapped_len = err.persisted_len();
        let expected_cost =
            u64::from(PERSISTED_ERROR_PER_BYTE_MILLIGAS * wrapped_len as u64);

        let ample = expected_cost + 1_000_000;
        let mut gas = make_operation_gas(ample);
        let result = charge_persisted_error(&mut gas, err);

        // Original error is returned on success.
        assert!(
            matches!(result, CracError::Operation(ref e) if *e == error_of_length(10)),
            "expected original error returned, got: {result:?}"
        );

        let consumed = u64::from(gas.total_milligas_consumed());
        assert_eq!(
            consumed, expected_cost,
            "charge should equal PERSISTED_ERROR_PER_BYTE_MILLIGAS * {wrapped_len}"
        );
    }

    /// A longer body costs proportionally more gas.
    #[test]
    fn charge_persisted_error_scales_with_length() {
        let short_err = error_of_length(5);
        let long_err = error_of_length(50);

        // Persisted once in the receipt (alias→target internal op only).
        let short_len = short_err.persisted_len();
        let long_len = long_err.persisted_len();

        let budget = 10_000_000u64;
        let mut gas_short = make_operation_gas(budget);
        let mut gas_long = make_operation_gas(budget);

        charge_persisted_error(&mut gas_short, short_err);
        charge_persisted_error(&mut gas_long, long_err);

        let cost_short = u64::from(gas_short.total_milligas_consumed());
        let cost_long = u64::from(gas_long.total_milligas_consumed());
        assert_eq!(
            cost_short,
            u64::from(PERSISTED_ERROR_PER_BYTE_MILLIGAS * short_len as u64)
        );
        assert_eq!(
            cost_long,
            u64::from(PERSISTED_ERROR_PER_BYTE_MILLIGAS * long_len as u64)
        );
        assert!(
            cost_long > cost_short,
            "longer body should cost more gas: {cost_long} vs {cost_short}"
        );
    }

    /// When the budget is exhausted the helper returns `OutOfGas` instead of
    /// the original error.
    #[test]
    fn charge_persisted_error_oog_returns_out_of_gas() {
        let err = error_of_length(100);
        // Persisted once in the receipt (alias→target internal op only).
        let wrapped_len = err.persisted_len();
        let cost = u64::from(PERSISTED_ERROR_PER_BYTE_MILLIGAS * wrapped_len as u64);

        // Budget is strictly less than the required cost.
        let mut gas = make_operation_gas(cost - 1);
        let result = charge_persisted_error(&mut gas, err);

        assert!(
            matches!(
                result,
                CracError::Operation(TransferError::OutOfGas(mir::gas::OutOfGas))
            ),
            "expected OutOfGas on budget exhaustion, got: {result:?}"
        );
    }

    /// Regression: a CRAC watermark that outlives the list it indexes must not
    /// trap the kernel.
    ///
    /// `execute_internal_operations` captures the watermark before an internal
    /// operation runs; `MichelsonJournal::revert_frame` can shorten the same
    /// lists from the EVM side, and on an empty checkpoint stack truncates them
    /// to zero. Before the clamp, `drain(watermark..)` panicked with
    /// `slice index starts at 1 but ends at 0` — in WASM an uncatchable trap,
    /// re-triggered on every replay of the same (immutable) inbox level, i.e. a
    /// permanent wedge.
    ///
    /// The frame stack is unbalanced today — `run_transaction` leaks a
    /// checkpoint on its credit path — so this is a guard against a reachable
    /// state, not only against a future REVM upgrade or a new hook missing its
    /// `global_checkpoint` (which has happened once already, in
    /// `create_account_checkpoint`).
    #[test]
    fn drain_reentrant_crac_ops_survives_a_watermark_past_the_end() {
        let mut journal = TezosXJournal::new(
            tezosx_journal::CracId::new(1, 0),
            TezosXHashes::zero(),
            tezos_ethereum::block::BlockConstants::dummy(),
        );
        assert!(
            journal.michelson.pending_crac_receipts.is_empty(),
            "harness: the lists start empty"
        );

        // Watermark 1 over empty lists: the pre-clamp panic case.
        let ops = drain_reentrant_crac_ops(&mut journal, 1, 1, 1);
        assert!(
            ops.is_empty(),
            "a stale watermark must yield no ops, not a trap"
        );
    }

    // --- %materialize_alias ---

    const EVM_NATIVE_ADDRESS: &str = "0x7E5F4552091A69125d5DfCb7b8C2659029395Bdf";
    // A valid KT1, so that the event can carry it as an address.
    const MOCK_KT1_ALIAS: &str = "KT1RJ6PbjHpwc3M5rw5s2Nbmefwbuwbdxton";

    fn materialize_alias_micheline<'a>(
        arena: &'a typed_arena::Arena<Micheline<'a>>,
        native_runtime: &str,
        native_address: &str,
        native_public_key: Option<&str>,
    ) -> Micheline<'a> {
        let mut gas = Gas::default();
        let public_key = match native_public_key {
            Some(public_key) => Micheline::prim1(
                arena,
                Prim::Some,
                public_key.to_string().into(),
                &mut gas,
            )
            .unwrap(),
            None => Micheline::prim0(Prim::None, &mut gas).unwrap(),
        };
        let address_and_key = Micheline::prim2(
            arena,
            Prim::Pair,
            native_address.to_string().into(),
            public_key,
            &mut gas,
        )
        .unwrap();
        Micheline::prim2(
            arena,
            Prim::Pair,
            native_runtime.to_string().into(),
            address_and_key,
            &mut gas,
        )
        .unwrap()
    }

    fn materialize_alias_journal() -> TezosXJournal {
        TezosXJournal::new(
            CracId::new(1, 0),
            TezosXHashes::zero(),
            tezos_ethereum::block::BlockConstants::dummy(),
        )
    }

    fn materialize_alias_source() -> AddressHash {
        AddressHash::Kt1(ContractKt1Hash::from([0u8; 20]))
    }

    #[test]
    fn with_milligas_budget_charges_what_was_consumed() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let mut journal = materialize_alias_journal();
        let registry = MockRegistry::new(MOCK_KT1_ALIAS);
        let mut ctx = MockCtx::new(
            &mut rk,
            &mut journal,
            &registry,
            materialize_alias_source(),
            0,
        );
        let before = ctx.operation_gas.remaining.milligas().unwrap();

        let result = with_milligas_budget(&mut ctx, |_, budget| {
            budget.consume(tezosx_interfaces::Gas::new(300, RuntimeId::Tezos))
        })
        .unwrap();
        assert_eq!(result, Ok(()));
        assert_eq!(
            before - ctx.operation_gas.remaining.milligas().unwrap(),
            300
        );
    }

    // The work done before a failure is charged, and the failure returned.
    #[test]
    fn with_milligas_budget_charges_even_when_f_fails() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let mut journal = materialize_alias_journal();
        let registry = MockRegistry::new(MOCK_KT1_ALIAS);
        let mut ctx = MockCtx::new(
            &mut rk,
            &mut journal,
            &registry,
            materialize_alias_source(),
            0,
        );
        let before = ctx.operation_gas.remaining.milligas().unwrap();

        let result = with_milligas_budget(&mut ctx, |_, budget| {
            budget.consume(tezosx_interfaces::Gas::new(300, RuntimeId::Tezos))?;
            budget.consume(tezosx_interfaces::Gas::new(u64::MAX, RuntimeId::Tezos))
        })
        .unwrap();
        assert_eq!(result, Err(TezosXRuntimeError::OutOfGas));
        assert_eq!(
            before - ctx.operation_gas.remaining.milligas().unwrap(),
            300
        );
    }

    #[test]
    fn test_gateway_has_materialize_alias_entrypoint() {
        let entrypoints =
            get_enshrined_contract_entrypoint(EnshrinedContracts::TezosXGateway).unwrap();
        let ep = Entrypoint::try_from("materialize_alias").unwrap();
        assert_eq!(
            entrypoints[&ep],
            Type::new_pair(
                Type::String,
                Type::new_pair(Type::String, Type::new_option(Type::String)),
            )
        );
    }

    #[test]
    fn test_materialize_alias_emits_an_event_for_a_new_alias() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let mut journal = materialize_alias_journal();
        let registry = MockRegistry::new(MOCK_KT1_ALIAS)
            .with_alias_delegated_storage_cost(Mutez::try_from(42u64).unwrap());
        let mut ctx = MockCtx::new(
            &mut rk,
            &mut journal,
            &registry,
            materialize_alias_source(),
            0,
        );
        let arena = typed_arena::Arena::new();
        let value =
            materialize_alias_micheline(&arena, "ethereum", EVM_NATIVE_ADDRESS, None);

        let ops = execute_enshrined_contract(
            EnshrinedContracts::TezosXGateway,
            &Entrypoint::try_from("materialize_alias").unwrap(),
            value,
            &mut ctx,
        )
        .unwrap();
        let delegated_storage_cost = ctx.delegated_storage_cost;

        // The address is canonicalized before the alias is derived.
        let native_address = EVM_NATIVE_ADDRESS.to_lowercase();
        assert_eq!(
            *registry.ensure_alias_calls.borrow(),
            vec![(
                AliasInfo {
                    runtime: RuntimeId::Ethereum,
                    native_address: native_address.clone(),
                },
                RuntimeId::Tezos
            )]
        );
        assert_eq!(delegated_storage_cost, Mutez::try_from(42u64).unwrap());
        let [OperationInfo {
            operation: Operation::Emit(emit),
            ..
        }] = ops.as_slice()
        else {
            panic!("expected a single event, got {ops:?}");
        };
        assert_eq!(
            emit.tag.as_ref().map(FieldAnnotation::as_str),
            Some(ALIAS_MATERIALIZED_EVENT_TAG)
        );
        assert_eq!(
            *emit.value,
            TypedValue::new_pair(
                TypedValue::String("ethereum".to_string()),
                TypedValue::new_pair(
                    TypedValue::String(native_address),
                    TypedValue::Address(Address {
                        hash: AddressHash::Kt1(
                            ContractKt1Hash::from_base58_check(MOCK_KT1_ALIAS).unwrap()
                        ),
                        entrypoint: Entrypoint::default(),
                    }),
                ),
            )
        );
    }

    // An existing alias is left untouched, and no event is emitted.
    #[test]
    fn test_materialize_alias_is_a_no_op_for_an_existing_alias() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let mut journal = materialize_alias_journal();
        let registry = MockRegistry::new(MOCK_KT1_ALIAS);
        let arena = typed_arena::Arena::new();
        for expected_ops in [1, 0] {
            let mut ctx = MockCtx::new(
                &mut rk,
                &mut journal,
                &registry,
                materialize_alias_source(),
                0,
            );
            let value =
                materialize_alias_micheline(&arena, "ethereum", EVM_NATIVE_ADDRESS, None);
            let ops = execute_enshrined_contract(
                EnshrinedContracts::TezosXGateway,
                &Entrypoint::try_from("materialize_alias").unwrap(),
                value,
                &mut ctx,
            )
            .unwrap();
            assert_eq!(ops.len(), expected_ops);
        }
        assert_eq!(registry.ensure_alias_calls.borrow().len(), 1);
    }

    fn materialize_alias_error(
        registry: &MockRegistry,
        amount: i64,
        native_runtime: &str,
        native_public_key: Option<&str>,
    ) -> (CracError, u64) {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let mut journal = materialize_alias_journal();
        let mut ctx = MockCtx::new(
            &mut rk,
            &mut journal,
            registry,
            materialize_alias_source(),
            amount,
        );
        let before = ctx.operation_gas.remaining.milligas().unwrap();
        let arena = typed_arena::Arena::new();
        let value = materialize_alias_micheline(
            &arena,
            native_runtime,
            EVM_NATIVE_ADDRESS,
            native_public_key,
        );
        let err = execute_enshrined_contract(
            EnshrinedContracts::TezosXGateway,
            &Entrypoint::try_from("materialize_alias").unwrap(),
            value,
            &mut ctx,
        )
        .unwrap_err();
        let consumed =
            u64::from(before - ctx.operation_gas.remaining.milligas().unwrap());
        (err, consumed)
    }

    // An alias creation that runs out of gas used the whole budget it was
    // given: the call is charged for it, not only for the lookups done before,
    // so that a caller able to catch the failure can't retry it for cheap.
    #[test]
    fn test_materialize_alias_out_of_gas_is_charged_the_whole_budget() {
        let registry = MockRegistry::new(MOCK_KT1_ALIAS).with_alias_creation_out_of_gas();
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let mut journal = materialize_alias_journal();
        let mut ctx = MockCtx::new(
            &mut rk,
            &mut journal,
            &registry,
            materialize_alias_source(),
            0,
        );
        let arena = typed_arena::Arena::new();
        let value =
            materialize_alias_micheline(&arena, "ethereum", EVM_NATIVE_ADDRESS, None);

        let err = execute_enshrined_contract(
            EnshrinedContracts::TezosXGateway,
            &Entrypoint::try_from("materialize_alias").unwrap(),
            value,
            &mut ctx,
        )
        .unwrap_err();
        assert!(
            matches!(err, CracError::Operation(TransferError::OutOfGas(_))),
            "{err}"
        );
        assert_eq!(ctx.operation_gas.remaining.milligas(), Some(0));
    }

    #[test]
    fn test_materialize_alias_rejects_a_too_long_parameter() {
        let registry = MockRegistry::new(MOCK_KT1_ALIAS);
        let long_key = "a".repeat(MATERIALIZE_ALIAS_MAX_PARAMETER_LEN + 1);
        let (err, _) = materialize_alias_error(&registry, 0, "ethereum", Some(&long_key));
        assert!(
            err.to_string()
                .contains("materialize_alias: parameter too long"),
            "{err}"
        );
        assert!(registry.ensure_alias_calls.borrow().is_empty());
    }

    #[test]
    fn test_materialize_alias_rejects_a_nonzero_amount() {
        let registry = MockRegistry::new(MOCK_KT1_ALIAS);
        let (err, _) = materialize_alias_error(&registry, 1, "ethereum", None);
        assert!(
            err.to_string()
                .contains("materialize_alias: amount must be 0"),
            "{err}"
        );
        assert!(registry.ensure_alias_calls.borrow().is_empty());
    }

    #[test]
    fn test_materialize_alias_rejects_an_unknown_runtime() {
        let registry = MockRegistry::new(MOCK_KT1_ALIAS);
        let (err, _) = materialize_alias_error(&registry, 0, "bitcoin", None);
        assert!(
            err.to_string()
                .contains("materialize_alias: unknown native runtime"),
            "{err}"
        );
        assert!(registry.ensure_alias_calls.borrow().is_empty());
    }

    // A Michelson account has no Michelson alias.
    #[test]
    fn test_materialize_alias_rejects_the_michelson_runtime() {
        let registry = MockRegistry::new(MOCK_KT1_ALIAS);
        let (err, _) = materialize_alias_error(&registry, 0, "tezos", None);
        assert!(err.to_string().contains(ERR_SAME_RUNTIME_NAC), "{err}");
        assert!(registry.ensure_alias_calls.borrow().is_empty());
    }

    // The alias of an alias is never materialized, and the check is paid for
    // even though it fails.
    #[test]
    fn test_materialize_alias_rejects_an_address_not_provably_native() {
        let check_cost = 3_000;
        let registry = MockRegistry::new(MOCK_KT1_ALIAS).with_native_address_rejected(
            tezosx_interfaces::Gas::new(check_cost, RuntimeId::Tezos),
        );
        let (err, consumed) = materialize_alias_error(&registry, 0, "ethereum", None);
        assert!(err.to_string().contains("Not provably native"), "{err}");
        assert!(registry.ensure_alias_calls.borrow().is_empty());

        let control = MockRegistry::new(MOCK_KT1_ALIAS).with_native_address_rejected(
            tezosx_interfaces::Gas::new(0, RuntimeId::Tezos),
        );
        let (_, control_consumed) =
            materialize_alias_error(&control, 0, "ethereum", None);
        assert_eq!(consumed - control_consumed, check_cost);
    }

    /// A CRAC receipt with no operation in its batch. Enough to occupy a slot
    /// in a list, which is all these tests observe.
    fn empty_receipt() -> AppliedOperation {
        use tezos_crypto_rs::hash::{BlockHash, OperationHash, UnknownSignature};
        use tezos_tezlink::operation_result::{
            OperationBatchWithMetadata, OperationDataAndMetadata,
        };
        AppliedOperation {
            hash: OperationHash::default(),
            branch: BlockHash::default(),
            op_and_receipt: OperationDataAndMetadata::OperationWithMetadata(
                OperationBatchWithMetadata {
                    operations: vec![],
                    signature: UnknownSignature::try_from([0u8; 64].as_slice()).unwrap(),
                },
            ),
        }
    }

    fn journal_with_two_pending_receipts() -> TezosXJournal {
        let mut journal = TezosXJournal::new(
            tezosx_journal::CracId::new(1, 0),
            TezosXHashes::zero(),
            tezos_ethereum::block::BlockConstants::dummy(),
        );
        journal
            .michelson
            .pending_crac_receipts
            .push((0, empty_receipt()));
        journal
            .michelson
            .pending_crac_receipts
            .push((1, empty_receipt()));
        journal
    }

    /// What the clamp costs, on a list that is NOT empty: the receipts past it
    /// stay in the journal instead of being drained into their parent's subtree.
    ///
    /// The sibling test above pins the absence of a trap, but with empty lists
    /// `drain(0..)` has nothing to skip. The control is what makes this
    /// discriminating: the same journal, drained from a watermark in range,
    /// empties. So the receipts left behind below are the clamp's doing.
    #[test]
    fn drain_reentrant_crac_ops_clamped_watermark_leaves_receipts_behind() {
        let mut control = journal_with_two_pending_receipts();
        drain_reentrant_crac_ops(&mut control, 0, 0, 0);
        assert!(
            control.michelson.pending_crac_receipts.is_empty(),
            "control: a watermark in range drains both receipts out"
        );

        let mut clamped = journal_with_two_pending_receipts();
        drain_reentrant_crac_ops(&mut clamped, 5, 0, 0);
        assert_eq!(
            clamped.michelson.pending_crac_receipts.len(),
            2,
            "a watermark past the end is clamped to the length, so the drain \
             takes nothing and the receipts stay: the cost the clamp accepts"
        );
    }
}
