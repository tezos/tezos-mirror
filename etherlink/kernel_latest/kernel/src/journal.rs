// SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>
//
// SPDX-License-Identifier: MIT

use std::str::FromStr;

use evm_inspectors::{get_tracer_configuration, TracerInput};
use revm::context::result::ExecutionResult;
use revm::primitives::Address;
use revm_etherlink::{EvmKernelError, EvmRunError, ExecutionOutcome, JournalCloseError};
use tezos_ethereum::block::BlockConstants;
use tezos_evm_logging::{log, Level::Debug};
use tezos_evm_runtime::runtime_keyspaces::RuntimeKeyspaces;
use tezos_smart_rollup::host::StorageV1;
use tezos_smart_rollup_keyspace::{KeyError, KeySpaceLoader};
use tezos_tezlink::operation::ManagerOperationField;
use tezosx_interfaces::{canonicalize_native_address, AliasInfo, Registry, RuntimeId};
use tezosx_journal::{CracId, TezosXJournal};

use crate::chains::{
    michelson_milligas_to_evm_gas, tezos_op_evm_gas_limit, DebugFeatures, TezlinkContent,
    TezlinkOperation,
};

pub use tezosx_journal::TezosXHashes;

/// Build the [`TezosXJournal`] for one transaction application. Every
/// journal built here must eventually reach [`close_tezosx_journal`].
///
/// Errors when the keys of the tracer exceed the maximum key size. No journal
/// is built then.
#[allow(clippy::too_many_arguments)]
fn prepare_tezosx_journal(
    crac_id: CracId,
    operation_hashes: &TezosXHashes,
    block_constants: &BlockConstants,
    http_trace_enabled: bool,
    debug_features: &DebugFeatures,
    internal_operations_base: u128,
    tracer_input: Option<TracerInput>,
) -> Result<TezosXJournal, KeyError> {
    let tracer = get_tracer_configuration(operation_hashes.evm, tracer_input)
        .map(|input| input.tracer())
        .transpose()?;
    let mut journal =
        TezosXJournal::new(crac_id, operation_hashes.clone(), block_constants.clone());
    // Fold the block's prior internal ops into this op's cap (anti-DoS).
    journal
        .michelson
        .set_internal_operation_counter(internal_operations_base);
    journal.set_http_trace_enabled(http_trace_enabled);
    if debug_features.enable_debug_precompiles {
        journal.enable_debug_precompiles();
    }

    if let Some(tracer) = tracer {
        journal.evm.set_tracer(tracer);
    }

    Ok(journal)
}

/// Close the journal at the end of a transaction application, performing
/// the necessary bookkeeping required by each supported runtime, starting
/// with releasing the savepoints still open on the Michelson accounts of
/// `rk`.
///
/// Must be called on every code path (error paths pass `result: None`) so
/// extending the close logic cannot miss one; taking the journal by value
/// prevents use after close.
///
/// Also reports a leaked EVM frame checkpoint, which mis-points the CRAC receipt
/// watermarks, by returning an error that aborts the block.
fn close_tezosx_journal<Host>(
    rk: &mut RuntimeKeyspaces<'_, Host>,
    mut journal: TezosXJournal,
    result: Option<&ExecutionResult>,
) -> Result<(), JournalCloseError>
where
    Host: StorageV1 + KeySpaceLoader,
{
    // Drop all backup of tez_accounts and bring the journal's
    // savepoint count back to zero.
    let released = journal.michelson.release_all_savepoints(rk);
    // A collection of fallible clean-up routines.
    let errors: Vec<EvmRunError> = [
        // The savepoint count was out of sync with the accounts snapshot.
        released.map_err(|err| EvmKernelError::Snapshot(err).into()),
        // Temporary big maps are scoped to the transaction.
        tezos_execution::mir_ctx::clear_temporary_big_maps(
            rk,
            &journal.michelson.temporary_big_map_id_allocator(),
        )
        .map_err(|err| EvmKernelError::TemporaryBigMapCleanup(err).into()),
        // Reject a Michelson journal with frames still open.
        {
            let open_frames = journal.michelson.open_frame_count();
            if open_frames > 0 {
                Err(EvmKernelError::UnbalancedMichelsonJournal { open_frames }.into())
            } else {
                Ok(())
            }
        },
        // Finalize the EVM tracer with the transaction's execution result.
        if let (Some(mut tracer), Some(result)) = (journal.evm.take_tracer(), result) {
            tracer
                .finalize(rk.common_world_state_mut(), result)
                .map_err(EvmRunError::from)
        } else {
            Ok(())
        },
    ]
    .into_iter()
    .filter_map(Result::err)
    .collect();

    if !errors.is_empty() {
        return Err(errors.into());
    }

    Ok(())
}

pub trait HasExecutionResult {
    fn result(&self) -> Option<&ExecutionResult>;
}

impl HasExecutionResult for ExecutionOutcome {
    fn result(&self) -> Option<&ExecutionResult> {
        Some(&self.result)
    }
}

impl HasExecutionResult for ExecutionResult {
    fn result(&self) -> Option<&ExecutionResult> {
        Some(self)
    }
}

impl<T: HasExecutionResult> HasExecutionResult for Option<T> {
    fn result(&self) -> Option<&ExecutionResult> {
        self.as_ref().and_then(HasExecutionResult::result)
    }
}

impl<T: HasExecutionResult, E> HasExecutionResult for Result<T, E> {
    fn result(&self) -> Option<&ExecutionResult> {
        self.as_ref().ok().and_then(HasExecutionResult::result)
    }
}

impl<T: HasExecutionResult, U> HasExecutionResult for (T, U) {
    fn result(&self) -> Option<&ExecutionResult> {
        self.0.result()
    }
}

/// Prepare a journal, run the continuation, and close it on success or error.
///
/// The journal checkpoints of the continuation open their savepoints on the
/// snapshot of the Michelson accounts of `rk`. Closing the journal releases
/// the ones still open, on success or error: nothing reverts the accounts at
/// this level, frame reverts go through savepoints.
///
/// The continuation supplies the EVM result used to finalize the tracer, or
/// `None` for invalid operations. Errors close without finalizing the tracer.
/// The continuation's error takes precedence over a close error. Errors
/// without running the continuation when the keys of the tracer exceed the
/// maximum key size.
/// Panics do not run the close step.
#[allow(clippy::too_many_arguments)]
pub fn with_tezosx_journal<'host, Host: StorageV1 + KeySpaceLoader, T, E>(
    rk: &mut RuntimeKeyspaces<'host, Host>,
    crac_id: CracId,
    operation_hashes: &TezosXHashes,
    block_constants: &BlockConstants,
    http_trace_enabled: bool,
    debug_features: &DebugFeatures,
    internal_operations_base: u128,
    tracer_input: Option<TracerInput>,
    apply: impl FnOnce(&mut RuntimeKeyspaces<'host, Host>, &mut TezosXJournal) -> Result<T, E>,
) -> Result<T, E>
where
    E: From<EvmRunError>,
    T: HasExecutionResult,
{
    let mut journal = prepare_tezosx_journal(
        crac_id,
        operation_hashes,
        block_constants,
        http_trace_enabled,
        debug_features,
        internal_operations_base,
        tracer_input,
    )
    .map_err(|err| EvmRunError::from(EvmKernelError::Key(err)))?;
    let outcome = apply(rk, &mut journal);
    let close_outcome = close_tezosx_journal(rk, journal, outcome.result());

    let res = outcome?;
    close_outcome.map_err(EvmRunError::from)?;
    Ok(res)
}

/// Run a Tezos operation inside the tracer frame of its fake EVM transaction.
///
/// The continuation owns the operation and borrows the journal. A successfully
/// opened frame is kept only for a valid operation with EVM effects; all other
/// outcomes discard it. Panics do not run frame cleanup.
pub fn inside_top_level_call_from_tezos_operation(
    journal: &mut TezosXJournal,
    registry: &impl Registry,
    operation: TezlinkOperation,
    michelson_to_evm_gas_multiplier: u64,
    apply: impl FnOnce(
        &mut TezosXJournal,
        TezlinkOperation,
    ) -> anyhow::Result<
        crate::apply::ExecutionResult<crate::apply::TezosExecutionInfo>,
    >,
) -> anyhow::Result<crate::apply::ExecutionResult<crate::apply::TezosExecutionInfo>> {
    let opened = fake_top_level_call_from_tezos_operation(
        journal,
        registry,
        &operation,
        michelson_to_evm_gas_multiplier,
    );
    let outcome = apply(journal, operation);
    if opened {
        match &outcome {
            Ok(crate::apply::ExecutionResult::Valid(res))
                if res.cross_runtime_effects.iter().any(|effect| {
                    matches!(effect, crate::apply::CrossRuntimeEffect::Evm(_))
                }) =>
            {
                journal.fake_top_level_call_end(
                    michelson_milligas_to_evm_gas(
                        res.consumed_milligas,
                        michelson_to_evm_gas_multiplier,
                    ),
                    res.is_success(),
                );
            }
            _ => journal.discard_fake_top_level_call(),
        }
    }
    outcome
}

/// Open the tracer's top-level frame mirroring the fake EVM transaction
/// [op] registers if it CRACs into the EVM runtime, so the frames of the
/// EVM calls it dispatches nest below it. Returns whether a frame was opened.
fn fake_top_level_call_from_tezos_operation(
    journal: &mut TezosXJournal,
    registry: &impl Registry,
    op: &TezlinkOperation,
    michelson_to_evm_gas_multiplier: u64,
) -> bool {
    if !journal.evm.has_tracer() {
        return false;
    }
    // Deposits carry no Michelson source and issue no CRAC, so there is
    // no envelope to mirror.
    let TezlinkContent::Tezos(operation) = &op.content else {
        return false;
    };
    let Some(Ok(source)) = operation.content.first().map(|c| c.source()) else {
        return false;
    };
    let alias = registry.compute_alias(&AliasInfo {
        runtime: RuntimeId::Ethereum,
        native_address: canonicalize_native_address(
            RuntimeId::Tezos,
            &source.to_b58check(),
        ),
    });
    let caller = match alias.map(|alias| Address::from_str(&alias)) {
        Ok(Ok(caller)) => caller,
        failure => {
            log!(
                Debug,
                "Tracing: could not derive the EVM alias of {}: {failure:?}",
                source.to_b58check()
            );
            return false;
        }
    };
    let gas_limit = match tezos_op_evm_gas_limit(op, michelson_to_evm_gas_multiplier) {
        Ok(gas_limit) => gas_limit,
        Err(err) => {
            log!(
                Debug,
                "Tracing: could not derive the EVM gas limit of the operation: {err:?}"
            );
            return false;
        }
    };

    journal.fake_top_level_call(caller, gas_limit);
    true
}
