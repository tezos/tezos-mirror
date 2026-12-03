// SPDX-FileCopyrightText: 2023 Nomadic Labs <contact@nomadic-labs.com>
// SPDX-FileCopyrightText: 2023, 2025 Functori <contact@functori.com>
// SPDX-FileCopyrightText: 2023 Marigold <contact@marigold.dev>
// SPDX-FileCopyrightText: 2024 Trilitech <contact@trili.tech>
//
// SPDX-License-Identifier: MIT

use crate::apply::ExecutionResult;
use crate::block_in_progress;
use crate::block_storage;
use crate::blueprint::Blueprint;
use crate::blueprint_storage::{
    delete_blueprint, read_blueprint, read_next_blueprint_info_or_genesis,
    store_current_block_header, BlockHeader, ChainHeader, EVMBlockHeader,
    NextBlueprintInfo,
};
use crate::chains::{
    EvmLimits, TezosXBlockConstants, TezosXChainConfig, TezosXTransaction,
};
use crate::configuration::{ConfigurationMode, SequencerConfig};
use crate::delayed_inbox::{DelayedInbox, Hash};
use crate::error::Error;
use crate::event::Event;
use crate::l2block::L2Block;
#[cfg(feature = "irmin-compat")]
use crate::migration::allow_path_not_found;
use crate::outbox_queue::flush_outbox_queue;
use crate::storage;
use crate::storage::inside_stage_one;
use crate::transaction::TransactionContent;
use crate::upgrade;
use crate::upgrade::KernelUpgrade;
use crate::Configuration;
use anyhow::Context;
use block_in_progress::BlockInProgress;
use evm_inspectors::TracerInput;
use primitive_types::{H160, H256, U256};
use revm_etherlink::storage::block_scope::{BlockScope, Close, Opening};
use tezos_ethereum::transaction::TransactionHash;
use tezos_evm_logging::{__trace_kernel, log, Level::*};
use tezos_evm_runtime::extensions::WithGas;
#[cfg(not(feature = "irmin-compat"))]
use tezos_evm_runtime::runtime_keyspaces::close_left_copy;
#[cfg(feature = "irmin-compat")]
use tezos_evm_runtime::runtime_keyspaces::TMP_PATH;
use tezos_evm_runtime::runtime_keyspaces::{
    BlueprintKeyspaces, RuntimeKeyspaces, SafeCopyError,
};
use tezos_smart_rollup_host::reveal::HostReveal;
use tezos_smart_rollup_host::storage::StorageV1;
use tezos_smart_rollup_host::wasm::WasmHost;
use tezos_smart_rollup_keyspace::{KeySpace, KeySpaceLoader};
use tezos_tracing::trace_kernel;
use tezosx_interfaces::Registry;

pub const GENESIS_PARENT_HASH: H256 = H256([0xff; 32]);

pub const GAS_LIMIT: u64 = 1 << 50;

#[derive(PartialEq, Debug)]
pub enum BlockInProgressComputationResult {
    RebootNeeded,
    Finished {
        included_delayed_transactions: Vec<TransactionHash>,
    },
}

#[derive(PartialEq, Debug)]
pub enum BlockComputationResult {
    RebootNeeded,
    Finished {
        included_delayed_transactions: Vec<TransactionHash>,
        block: L2Block,
    },
}

#[derive(PartialEq, Debug)]
pub enum ComputationResult {
    RebootNeeded,
    Finished,
}

// A block in progress can either come directly from the storage (when the previous run did not have enough ticks to apply the full block) or from a blueprint
pub enum BlockInProgressProvenance {
    Storage,
    Blueprint,
}

fn on_invalid_transaction(
    is_delayed: bool,
    tx_hash: TransactionHash,
    block_in_progress: &mut BlockInProgress,
) {
    if is_delayed {
        block_in_progress.register_delayed_transaction(tx_hash);
    }
}

fn max_gas_per_reboot(limits: &EvmLimits) -> u64 {
    // Arbitrarily defined as to give 500k gas in addition to `maximum_gas_limit` in our production
    // case (i.e., when `maximum_gas_limit` is 30M).
    limits.maximum_gas_limit * 61 / 60
}

pub fn can_fit_in_reboot(
    limits: &EvmLimits,
    used_gas_in_run: U256,
    tx_gas_limit: u64,
) -> bool {
    let max_gas_per_reboot = U256::from(max_gas_per_reboot(limits));
    let capped_gas_limit = u64::min(tx_gas_limit, limits.maximum_gas_limit);
    used_gas_in_run + U256::from(capped_gas_limit) <= max_gas_per_reboot
}

#[allow(clippy::too_many_arguments)]
pub fn compute<Host>(
    scope: &mut BlockScope<'_, '_, Host>,
    registry: &impl Registry<Journal = tezosx_journal::TezosXJournal>,
    chain_config: &TezosXChainConfig,
    block_in_progress: &mut BlockInProgress,
    block_constants: &TezosXBlockConstants,
    sequencer_pool_address: Option<H160>,
    tracer_input: Option<TracerInput>,
    // Read once per block by [produce] / [handle_run_transaction]: when
    // [true], each transaction's HTTP CRAC traces are written into the
    // [/common_world_state] keyspace via [maybe_store_http_traces_for_tx].
    http_trace_enabled: bool,
) -> Result<BlockInProgressComputationResult, anyhow::Error>
where
    Host: StorageV1 + WithGas + KeySpaceLoader,
{
    log!(Debug, "Queue length {}.", block_in_progress.queue_length());
    // iteration over all remaining transaction in the block
    while block_in_progress.has_tx() {
        let transaction = block_in_progress.pop_tx().ok_or(Error::Reboot)?;
        let tx_hash = transaction.tx_hash();
        let is_delayed = transaction.is_delayed();
        let data_size: u64 = transaction.data_size();

        log!(Benchmarking, "Transaction data size: {}", data_size);

        if !chain_config.can_fit_in_reboot(
            scope.rk().host().executed_gas().into(),
            &transaction,
            block_constants,
        )? {
            log!(
                Debug,
                "There are not enough gas left in the current kernel run \
                 to try the transaction, but it will be retried after reboot."
            );
            block_in_progress.repush_tx(transaction);

            return Ok(BlockInProgressComputationResult::RebootNeeded);
        }

        let skip_signature_check = false;
        let skip_fees_check = false;
        // If `apply_transaction` returns `ExecutionResult::Invalid`, the
        // transaction should be ignored, i.e. invalid signature or nonce.
        let apply_result = __trace_kernel!(
            "apply_transaction",
            chain_config.apply_transaction(
                block_in_progress,
                scope,
                registry,
                block_constants,
                transaction,
                block_in_progress.index,
                sequencer_pool_address,
                tracer_input,
                skip_signature_check,
                skip_fees_check,
                http_trace_enabled,
            )?
        );

        match apply_result {
            ExecutionResult::Valid(execution_info) => {
                if is_delayed {
                    block_in_progress.register_delayed_transaction(tx_hash);
                }

                let multiplier =
                    chain_config.michelson_to_evm_gas_multiplier(block_constants);
                block_in_progress.register_valid_transaction(
                    execution_info,
                    scope.rk_mut(),
                    multiplier,
                )?;
            }
            ExecutionResult::Invalid => {
                on_invalid_transaction(is_delayed, tx_hash, block_in_progress)
            }
        };
    }
    Ok(BlockInProgressComputationResult::Finished {
        included_delayed_transactions: block_in_progress.delayed_txs.clone(),
    })
}

enum BlueprintParsing<BIP> {
    Next(Box<BIP>),
    Postponed,
    None,
}

pub fn bip_from_blueprint(
    common_world_state: &impl KeySpace,
    chain_config: &TezosXChainConfig,
    next_bip_number: U256,
    hash: H256,
    tezos_parent_hash: H256,
    blueprint: Blueprint,
) -> BlockInProgress {
    let gas_price =
        chain_config.base_fee_per_gas(common_world_state, blueprint.timestamp);

    let bip = BlockInProgress::from_blueprint(
        blueprint,
        next_bip_number,
        hash,
        tezos_parent_hash,
        gas_price,
    );

    tezos_evm_logging::log!(tezos_evm_logging::Level::Debug, "bip: {bip:?}");
    bip
}

/// Reads the next blueprint and builds its block in progress, on the live
/// keyspaces of `rk`, `base` and `kernel`.
///
/// Returns [`BlueprintParsing::Postponed`] when the blueprint comes at or after
/// the activation of `kernel_upgrade`: the upgrade is applied instead, and the
/// blueprint waits for the new kernel. Returns [`BlueprintParsing::None`] when
/// no blueprint is ready. Errors when the blueprint cannot be read or when the
/// upgrade fails.
#[cfg_attr(feature = "benchmark", inline(never))]
fn build_next_bip_from_blueprints<Host>(
    rk: &mut RuntimeKeyspaces<'_, Host>,
    base: &mut impl KeySpace,
    kernel: &mut impl KeySpace,
    chain_config: &TezosXChainConfig,
    next: &NextBlueprintInfo,
    config: &mut Configuration,
    kernel_upgrade: &Option<KernelUpgrade>,
) -> anyhow::Result<BlueprintParsing<BlockInProgress>>
where
    Host: HostReveal + KeySpaceLoader,
{
    log!(Debug, "Next blueprint number: {:?}", next.number);
    let (blueprint, size) = { read_blueprint(base, config, next)? };
    log!(Benchmarking, "Size of blueprint: {}", size);
    match blueprint {
        Some(blueprint) => {
            if let Some(kernel_upgrade) = kernel_upgrade {
                if blueprint.timestamp >= kernel_upgrade.activation_timestamp {
                    upgrade::upgrade(
                        rk.host_mut(),
                        base,
                        kernel,
                        kernel_upgrade.preimage_hash,
                    )?;
                    // We abort the call, as there is no blueprint to execute,
                    // the kernel will reboot.
                    return Ok(BlueprintParsing::Postponed);
                }
            }
            let tezos_parent_hash =
                block_storage::read_tez_current_hash_or_genesis(rk.tez_world_state());
            let bip: BlockInProgress = bip_from_blueprint(
                rk.common_world_state(),
                chain_config,
                next.number,
                next.previous_chain_header.hash(),
                tezos_parent_hash,
                blueprint,
            );
            Ok(BlueprintParsing::Next(Box::new(bip)))
        }
        None => Ok(BlueprintParsing::None),
    }
}

#[allow(clippy::too_many_arguments)]
pub fn compute_bip<Host>(
    scope: &mut BlockScope<'_, '_, Host>,
    registry: &impl Registry<Journal = tezosx_journal::TezosXJournal>,
    chain_config: &TezosXChainConfig,
    mut block_in_progress: BlockInProgress,
    sequencer_pool_address: Option<H160>,
    tracer_input: Option<TracerInput>,
    da_fee_per_byte: U256,
    coinbase: H160,
    chain_header: EVMBlockHeader,
    http_trace_enabled: bool,
) -> anyhow::Result<BlockComputationResult>
where
    Host: StorageV1 + WithGas + KeySpaceLoader,
{
    let constants = chain_config.constants(
        scope.rk_mut().evm_world_state_mut(),
        &block_in_progress,
        da_fee_per_byte,
        coinbase,
    )?;
    let result = compute(
        scope,
        registry,
        chain_config,
        &mut block_in_progress,
        &constants,
        sequencer_pool_address,
        tracer_input,
        http_trace_enabled,
    )?;
    match result {
        BlockInProgressComputationResult::RebootNeeded => {
            log!(Info, "Ask for reboot.");
            storage::store_block_in_progress(
                scope.rk_mut().common_world_state_mut(),
                &block_in_progress,
            )?;
            Ok(BlockComputationResult::RebootNeeded)
        }
        BlockInProgressComputationResult::Finished {
            included_delayed_transactions,
        } => {
            crate::gas_price::register_block(
                scope.rk_mut().common_world_state_mut(),
                block_in_progress.cumulative_execution_gas,
                block_in_progress.timestamp,
                block_in_progress.queue_length(),
            )?;
            let new_block = chain_config
                .finalize_and_store(
                    scope.rk_mut(),
                    block_in_progress,
                    &constants,
                    chain_header,
                )
                .context("Failed to finalize the block in progress")?;
            Ok(BlockComputationResult::Finished {
                included_delayed_transactions,
                block: new_block,
            })
        }
    }
}

/// How the safe copy a block runs in is opened.
pub fn block_opening(
    block_in_progress_provenance: &BlockInProgressProvenance,
) -> Opening {
    match block_in_progress_provenance {
        // The copy the previous run left, which holds the BIP.
        BlockInProgressProvenance::Storage => Opening::Resume,
        // We are going to execute a new block, we copy the storage to allow
        // to revert if the block fails.
        BlockInProgressProvenance::Blueprint => Opening::Start,
    }
}

/// Drops the blueprint of a failed block, whose safe copy is reverted.
fn drop_failed_block(
    base: &mut impl KeySpace,
    config: &mut Configuration,
    block_in_progress_provenance: &BlockInProgressProvenance,
    number: U256,
    next: &NextBlueprintInfo,
    error: anyhow::Error,
) -> anyhow::Result<()> {
    log!(
        Error,
        "Block{} {} failed with '{:?}'. Reverting.",
        match block_in_progress_provenance {
            BlockInProgressProvenance::Storage => {
                "InProgress"
            }
            BlockInProgressProvenance::Blueprint => {
                ""
            }
        },
        number,
        error
    );
    drop_invalid_blueprint(base, config, next)?;
    Ok(())
}

/// Recovers from a run that aborted outside stage one: drops the blueprint
/// that the run applied and closes the safe copy that the run left, so that
/// the next run starts a new copy. With `irmin-compat`, it deletes `/tmp`,
/// where that copy is. Without it, the keyspaces of the copy are not under
/// `/tmp`, so it drops the mark of the copy, see
/// [`tezos_evm_runtime::runtime_keyspaces::close_left_copy`]. Only logs an
/// abort inside stage one, and does nothing after a run that did not abort.
///
/// Errors with the error of the host, of the deletion, of the loader or of
/// the drop.
pub fn health_check<Host>(
    host: &mut Host,
    bk: &mut BlueprintKeyspaces<impl KeySpace>,
    config: &mut Configuration,
) -> Result<(), anyhow::Error>
where
    Host: StorageV1 + WasmHost + KeySpaceLoader,
{
    if host.last_run_aborted()? {
        log!(Error, "Something went wrong during previous kernel_run");

        if !inside_stage_one(bk.base()) {
            // Something went wrong outside stage one, leading us to assume this is most certainly
            // related to stage 2. We clean-up potential leftovers of the interrupted execution.

            #[cfg(feature = "irmin-compat")]
            allow_path_not_found(host.store_delete(&TMP_PATH))?;
            #[cfg(not(feature = "irmin-compat"))]
            close_left_copy(host)?;

            drop_next_blueprint(bk, config)?;
        }

        return Ok(());
    }

    Ok(())
}

/// Runs [`drop_invalid_blueprint`] on the blueprint after the current block header.
fn drop_next_blueprint(
    bk: &mut BlueprintKeyspaces<impl KeySpace>,
    config: &mut Configuration,
) -> anyhow::Result<()> {
    let next = read_next_blueprint_info_or_genesis(bk.common_world_state())?;
    drop_invalid_blueprint(bk.base_mut(), config, &next)
}

/// Drop the blueprint `next.number` that just failed. If it is a blueprint containing
/// one delayed transaction, we treat it as a proof that this transaction
/// is poisoned and we drop it from the delayed inbox.
///
/// Multi-transaction blueprints and non-delayed lone transactions leave the
/// inbox untouched.
fn drop_invalid_blueprint(
    base: &mut impl KeySpace,
    config: &mut Configuration,
    next: &NextBlueprintInfo,
) -> anyhow::Result<()> {
    if let (Some(blueprint), _) = read_blueprint(base, config, next)? {
        delete_blueprint(base, next.number)?;

        if blueprint.transactions.len() != 1 {
            return Ok(());
        }

        // A lone transaction in a failing blueprint is a certificate that it
        // triggers a WASM trap. If it comes from the delayed inbox, it can
        // never be included in a valid blueprint by construction, so it is
        // dropped to protect the kernel.
        if let ConfigurationMode::Sequencer(SequencerConfig {
            ref mut delayed_inbox,
            ..
        }) = config.mode
        {
            let potential_culprits: Vec<_> = blueprint
                .transactions
                .iter()
                .filter_map(|txn| match txn {
                    TezosXTransaction::Ethereum(tx) => match tx.content {
                        TransactionContent::TezosDelayed(_)
                        | TransactionContent::EthereumDelayed(_) => Some(tx.tx_hash),
                        _ => None,
                    },
                    _ => None,
                })
                .collect();

            for hash in potential_culprits {
                delayed_inbox.delete(base, Hash(hash))?;
                Event::DroppedDelayedTransaction(hash).store(base, &config.common)?;
            }
        }
    }

    Ok(())
}

fn clean_delayed_transactions(
    base: &mut impl KeySpace,
    delayed_inbox: &mut DelayedInbox,
    delayed_txs: Vec<TransactionHash>,
) -> anyhow::Result<()> {
    for hash in delayed_txs {
        delayed_inbox.delete(base, hash.into())?;
    }
    Ok(())
}

/// Records the block that was just promoted as applied, on the live `rk`:
/// drops its blueprint, stores its event and flushes the outbox queue. A
/// failed flush is logged, not returned.
pub fn record_applied_block<Host>(
    rk: &mut RuntimeKeyspaces<'_, Host>,
    base: &mut impl KeySpace,
    block_header: BlockHeader<ChainHeader>,
    config: &mut Configuration,
    delayed_txs: Vec<TransactionHash>,
) -> anyhow::Result<()>
where
    Host: KeySpaceLoader + WasmHost,
{
    delete_blueprint(base, block_header.blueprint_header.number)?;

    let event = Event::blueprint_applied(block_header);

    event.store(base, &config.common)?;

    if let ConfigurationMode::Sequencer(SequencerConfig { delayed_inbox, .. }) =
        &mut config.mode
    {
        clean_delayed_transactions(base, delayed_inbox, delayed_txs)?;
    }

    // Flush last, once the blueprint cannot run again: the outbox keeps every
    // message it gets. The block is recorded by now, so a failed flush is
    // logged and does not fail the record.
    match flush_outbox_queue(rk) {
        Ok(written) => {
            // Log to Info only if we flushed messages.
            let level = if written > 0 { Info } else { Debug };
            log!(level, "Flushed outbox queue messages ({} flushed)", written);
        }
        Err(err) => log!(Error, "Failed to flush the outbox queue: {err}"),
    }

    Ok(())
}

#[trace_kernel("stage_two")]
#[allow(clippy::too_many_arguments)]
pub fn produce<Host>(
    host: &mut Host,
    mut bk: BlueprintKeyspaces<impl KeySpace>,
    chain_config: &TezosXChainConfig,
    config: &mut Configuration,
    sequencer_pool_address: Option<H160>,
    tracer_input: Option<TracerInput>,
) -> Result<ComputationResult, anyhow::Error>
where
    Host: StorageV1 + HostReveal + WasmHost + WithGas + KeySpaceLoader,
{
    let da_fee_per_byte = crate::read_or_init_da_fee(bk.evm_world_state_mut())?;

    // Read the HTTP-trace replay flag once per block, on the live host.
    let http_trace_enabled = crate::storage::is_http_trace_enabled(bk.base());

    let kernel_upgrade = upgrade::read_kernel_upgrade(bk.base())
        .context("Failed to read the pending kernel upgrade")?;

    // If there's a pool address, the coinbase in block constants and miner
    // in blocks is set to the pool address.
    let coinbase = sequencer_pool_address.unwrap_or_default();

    let next = read_next_blueprint_info_or_genesis(bk.common_world_state())?;

    let registry = chain_config.init_registry();

    // From here on, the runtime keyspaces hold the world states: only
    // `/base` and `/kernel`, which no safe copy copies, stay in hand.
    let (mut base, mut kernel) = bk.into_base_and_kernel();
    let mut rk = RuntimeKeyspaces::init(host)?;

    // Check if a safe copy holds a BIP to resume its execution
    let stored_block_in_progress = match rk.resume_safe() {
        Ok(copy) => storage::read_block_in_progress(copy.common_world_state())?,
        Err(SafeCopyError::NoCopy) => None,
        Err(err) => return Err(err.into()),
    };
    let (block_in_progress_provenance, block_in_progress) = match stored_block_in_progress
    {
        Some(block_in_progress) => {
            log!(Debug, "Restauring BIP from storage.");
            (BlockInProgressProvenance::Storage, block_in_progress)
        }
        None => {
            // No safe copy is open: the upgrade writes on the live keyspaces,
            // which `start_safe` below copies.
            upgrade::possible_sequencer_upgrade(rk.common_world_state_mut(), &mut base)?;

            log!(Debug, "Creating BIP from Blueprint.");
            // Execute at most one of the stored blueprints
            let block_in_progress = match build_next_bip_from_blueprints(
                &mut rk,
                &mut base,
                &mut kernel,
                chain_config,
                &next,
                config,
                &kernel_upgrade,
            )? {
                BlueprintParsing::Next(bip) => {
                    log!(Debug, "Creating BIP from Blueprint: Success.");
                    bip
                }
                BlueprintParsing::Postponed => {
                    log!(
                        Debug,
                        "Creating BIP from Blueprint: Postponed to apply an upgrade."
                    );
                    return Ok(ComputationResult::RebootNeeded);
                }
                BlueprintParsing::None => {
                    log!(Debug, "Creating BIP from Blueprint: Failure.");
                    return Ok(ComputationResult::Finished);
                }
            };

            (BlockInProgressProvenance::Blueprint, *block_in_progress)
        }
    };

    let processed_blueprint = block_in_progress.number;

    // The block runs in a safe copy of the runtime keyspaces.
    let opening = block_opening(&block_in_progress_provenance);
    let closed_block = BlockScope::run(&mut rk, opening, |scope| {
        let computation_result = compute_bip(
            scope,
            &registry,
            chain_config,
            block_in_progress,
            sequencer_pool_address,
            tracer_input,
            da_fee_per_byte,
            coinbase,
            next.previous_chain_header.clone(),
            http_trace_enabled,
        );
        close_block(
            scope,
            computation_result,
            chain_config,
            processed_blueprint,
            &mut base,
            &block_in_progress_provenance,
        )
    })?;

    match closed_block {
        ClosedBlock::Applied {
            included_delayed_transactions,
            block_header,
            key_change,
        } => {
            record_applied_block(
                &mut rk,
                &mut base,
                *block_header,
                config,
                included_delayed_transactions,
            )?;
            key_change?;

            if config.common.evm_node_flag {
                Ok(ComputationResult::Finished)
            } else {
                Ok(ComputationResult::RebootNeeded)
            }
        }
        ClosedBlock::Suspended => Ok(ComputationResult::RebootNeeded),
        ClosedBlock::Failed(err) => {
            drop_failed_block(
                &mut base,
                config,
                &block_in_progress_provenance,
                processed_blueprint,
                &next,
                err,
            )?;
            // The block was reverted because it failed. We don't know at
            // which point did it fail nor why. We cannot make assumption
            // on how many ticks it consumed before failing. Therefore
            // the safest solution is to simply reboot after a failure.
            Ok(ComputationResult::RebootNeeded)
        }
    }
}

/// What is left to do once the safe copy a block ran in is closed.
enum ClosedBlock {
    /// The copy is promoted: the block is recorded, then the key change
    /// reported.
    Applied {
        included_delayed_transactions: Vec<TransactionHash>,
        block_header: Box<BlockHeader<ChainHeader>>,
        key_change: Result<(), crate::error::Error>,
    },
    /// The copy is left open for the next run.
    Suspended,
    /// The copy is reverted: the blueprint is dropped.
    Failed(anyhow::Error),
}

/// Closes the safe copy of `scope` on the outcome of its block: commits a
/// finished block with the writes that follow it, suspends one that needs a
/// reboot, reverts a failed one.
fn close_block<Host>(
    scope: &mut BlockScope<'_, '_, Host>,
    computation_result: anyhow::Result<BlockComputationResult>,
    chain_config: &TezosXChainConfig,
    processed_blueprint: U256,
    base: &mut impl KeySpace,
    block_in_progress_provenance: &BlockInProgressProvenance,
) -> anyhow::Result<Close<ClosedBlock>>
where
    Host: StorageV1 + KeySpaceLoader,
{
    match computation_result {
        Ok(BlockComputationResult::Finished {
            included_delayed_transactions,
            block,
        }) => {
            let timestamp = block.timestamp();
            // The promotion commits these writes with the Tezos genesis block. The
            // block hashed its state first, so the next Michelson state_root shows them.
            if chain_config.is_tezos_runtime_enabled(processed_blueprint)
                && crate::storage::read_michelson_runtime_sunrise_level(
                    scope.rk().tez_world_state(),
                )
                .is_none()
            {
                crate::storage::store_michelson_runtime_sunrise_level(
                    scope.rk_mut().tez_world_state_mut(),
                    &processed_blueprint,
                )?;
                // L2-1526: seed the shared Michelson alias implementation
                // when the runtime activates on a fresh network. Migrations
                // only run on upgrades, so this is the genesis seeding point.
                // The write is the same on every replica, and a second run
                // changes nothing.
                tezosx_tezos_runtime::alias_forwarder::init_alias_implementation(
                    scope.rk_mut().tez_accounts_mut(),
                )
                .map_err(|e| {
                    anyhow::anyhow!("seeding alias implementation failed: {e}")
                })?;
                // Seed the address registry (null address at index 0) when
                // the runtime activates on a fresh network. Activation is the
                // only seeding point.
                tezos_execution::mir_ctx::init_address_registry(
                    scope.rk_mut().tez_accounts_mut(),
                )
                .map_err(|e| anyhow::anyhow!("seeding address registry failed: {e}"))?;
            }
            // The key change writes into the safe copy, which is promoted on
            // commit. Its error is returned after the promotion: a rejected
            // block fails again on each retry.
            let key_change = upgrade::possible_sequencer_key_change(
                scope.rk_mut().common_world_state_mut(),
                base,
                timestamp,
            );
            // Drop the block in progress from the copy so that the promotion
            // does not carry it.
            if let BlockInProgressProvenance::Storage = block_in_progress_provenance {
                storage::delete_block_in_progress(
                    scope.rk_mut().common_world_state_mut(),
                );
            }
            let block_header = block.header();
            store_current_block_header(
                scope.rk_mut().common_world_state_mut(),
                &block_header,
            )?;
            Ok(Close::Commit(ClosedBlock::Applied {
                included_delayed_transactions,
                block_header: Box::new(block_header),
                key_change,
            }))
        }
        Ok(BlockComputationResult::RebootNeeded) => {
            // The computation will resume at next reboot from the safe copy,
            // which is left open.
            Ok(Close::Suspend(ClosedBlock::Suspended))
        }
        Err(err) => Ok(Close::Revert(ClosedBlock::Failed(err))),
    }
}

#[cfg(test)]
mod tests {
    #![allow(clippy::disallowed_methods)]
    use super::*;
    use crate::apply::tests::in_block;
    use crate::apply::tests::make_transfer_with_contract;
    use crate::apply::TezosExecutionInfo;
    use crate::block_in_progress::BlockInProgress;
    use crate::block_storage::internal_for_tests::{
        read_transaction_receipt, read_transaction_receipt_status,
    };
    use crate::block_storage::{self, read_tez_current_block};
    use crate::blueprint::Blueprint;
    use crate::blueprint_storage::{
        blueprint_exists, read_current_block_header, read_current_blueprint_header,
        store_inbox_blueprint_by_number, CURRENT_BLOCK_HEADER_KEY,
    };
    use crate::blueprint_storage::{
        store_current_tez_block_header, store_inbox_blueprint, BlueprintHeader,
        TezBlockHeader,
    };
    use crate::chains::TezlinkOperation;
    use crate::chains::{DebugFeatures, TezlinkContent};
    use crate::chains::{
        ExperimentalFeatures, TezlinkBlockConstants, TezosXBlockConstants,
        TezosXChainConfig, TezosXTransaction,
    };
    use crate::configuration::{fetch_configuration, CommonConfig, EVM_CHAIN_ID};
    use crate::fees::MINIMUM_BASE_FEE_PER_GAS;
    use crate::fees::{DA_FEE_PER_BYTE, DEFAULT_MICHELSON_TO_EVM_GAS_MULTIPLIER};
    use crate::migration::{storage_migration, MigrationStatus};
    use crate::outbox_queue::queue_outbox_message;
    use crate::outbox_queue::tests::{message, output};
    use crate::registry_impl::RegistryImpl;
    use crate::retrieve_block_fees;
    use crate::storage::{
        read_block_in_progress, read_last_info_per_level_timestamp,
        store_last_info_per_level_timestamp,
    };
    use crate::storage::{
        store_block_in_progress, store_storage_version, StorageVersion,
    };
    use crate::sub_block::{
        assemble_block, handle_run_transaction, AssembleBlockInput,
        SingleTxExecutionInput, SubBlockError,
    };
    use crate::transaction::Transaction;
    use crate::transaction::TransactionContent;
    use crate::transaction::TransactionContent::Ethereum;
    use crate::transaction::TransactionContent::EthereumDelayed;
    use crate::upgrade::{EVMBasedSequencerKeyChange, SequencerUpgrade};
    use crate::{load_base, load_keyspaces};
    use primitive_types::{H160, U256};
    use revm::primitives::{eip3860::MAX_INITCODE_SIZE, hardfork::SpecId};
    use revm_etherlink::helpers::legacy::{alloy_to_u256, h160_to_alloy, u256_to_alloy};
    use revm_etherlink::storage::sequencer_key_change::{
        read_sequencer_change_counter, store_sequencer_key_change,
        SEQUENCER_KEY_CHANGE_KEY,
    };
    use revm_etherlink::storage::world_state_handler::StorageAccount;
    use sha3::{Digest, Keccak256};
    use std::collections::VecDeque;
    use std::str::FromStr;
    use tezos_crypto_rs::hash::HashTrait;
    use tezos_crypto_rs::hash::SecretKeyEd25519;
    use tezos_crypto_rs::hash::{ChainId, ContractKt1Hash};
    use tezos_data_encoding::types::Narith;
    use tezos_ethereum::block::{BlockConstants, BlockFees};
    use tezos_ethereum::transaction::{
        TransactionHash, TransactionStatus, TransactionType, TRANSACTION_HASH_SIZE,
    };
    use tezos_ethereum::tx_common::EthereumTransactionCommon;
    use tezos_evm_runtime::extensions::WithGas;
    use tezos_evm_runtime::runtime::MockKernelHost;
    use tezos_evm_runtime::runtime_keyspaces::SafeCopyError;
    use tezos_evm_runtime::runtime_keyspaces::{EVM_WORLD_STATE_KEYSPACE_NAME, TMP_PATH};
    use tezos_execution::context;
    use tezos_smart_rollup_keyspace::Key;
    use tezos_smart_rollup_keyspace::KeySpaceLoader;
    use tezos_smart_rollup_keyspace::KeySpaceLoaderError;
    use tezos_smart_rollup_keyspace::{KeySpaceError, ReadKind};

    use tezos_protocol::contract::Contract;
    use tezos_smart_rollup::types::PublicKey;
    use tezos_smart_rollup::types::PublicKeyHash;
    use tezos_smart_rollup_encoding::timestamp::Timestamp;
    use tezos_smart_rollup_host::path::{OwnedPath, RefPath};
    use tezos_tezlink::operation::sign_operation;
    use tezos_tezlink::operation::Parameters;
    use tezos_tezlink::protocol::{Protocol, INITIAL_PROTOCOL, TARGET_TEZOS_PROTOCOL};

    const CURRENT_BLOCK_HEADER_PATH: RefPath =
        RefPath::assert_from(b"/common_world_state/current_block_header");

    fn read_current_number(
        common_world_state: &impl KeySpace,
    ) -> Result<U256, KeySpaceError<StorageReadErrorKind>> {
        read_current_blueprint_header(common_world_state)?
            .map(|blueprint_header| blueprint_header.number)
            .ok_or_else(|| {
                KeySpaceError::read(
                    common_world_state.name(),
                    &CURRENT_BLOCK_HEADER_KEY,
                    ReadKind::Ext(StorageReadErrorKind::NotFound),
                )
            })
    }

    use tezos_smart_rollup_host::storage::StorageV1;
    use tezos_smart_rollup_host::wasm::WasmHost;
    use tezos_tezlink::block::TezBlock;
    use tezos_tezlink::operation::ManagerOperation;
    use tezos_tezlink::operation::ManagerOperationContent;
    use tezos_tezlink::operation::ManagerOperationContentConv;
    use tezos_tezlink::operation::Operation;
    use tezos_tezlink::operation::OperationContent;
    use tezos_tezlink::operation::OriginationContent;
    use tezos_tezlink::operation::RevealContent;
    use tezos_tezlink::operation::Script;
    use tezos_tezlink::operation::TransferContent;
    use tezosx_types::{Mutez, StorageReadErrorKind};

    #[derive(Clone)]
    struct Bootstrap {
        pkh: PublicKeyHash,
        pk: PublicKey,
        sk: SecretKeyEd25519,
    }

    fn bootstrap1() -> Bootstrap {
        Bootstrap {
            pkh: PublicKeyHash::from_b58check("tz1KqTpEZ7Yob7QbPE4Hy4Wo8fHG8LhKxZSx")
                .unwrap(),
            pk: PublicKey::from_b58check(
                "edpkuBknW28nW72KG6RoHtYW7p12T6GKc7nAbwYX5m8Wd9sDVC9yav",
            )
            .unwrap(),
            sk: SecretKeyEd25519::from_base58_check(
                "edsk3gUfUPyBSfrS9CCgmCiQsTCHGkviBDusMxDJstFtojtc1zcpsh",
            )
            .unwrap(),
        }
    }

    fn bootstrap2() -> Bootstrap {
        Bootstrap {
            pkh: PublicKeyHash::from_b58check("tz1gjaF81ZRRvdzjobyfVNsAeSC6PScjfQwN")
                .unwrap(),
            pk: PublicKey::from_b58check(
                "edpktzNbDAUjUk697W7gYg2CRuBQjyPxbEg8dLccYYwKSKvkPvjtV9",
            )
            .unwrap(),
            sk: SecretKeyEd25519::from_base58_check(
                "edsk39qAm1fiMjgmPkw1EgQYkMzkJezLNewd7PLNHTkr6w9XA2zdfo",
            )
            .unwrap(),
        }
    }

    fn make_operation(
        fee: u64,
        counter: u64,
        gas_limit: u64,
        storage_limit: u64,
        source: Bootstrap,
        content: Vec<OperationContent>,
    ) -> Operation {
        let branch = TezBlock::genesis_block_hash();
        let content = content
            .into_iter()
            .map(|c| -> ManagerOperationContent {
                ManagerOperation {
                    source: source.pkh.clone(),
                    fee: fee.into(),
                    counter: counter.into(),
                    operation: c,
                    gas_limit: gas_limit.into(),
                    storage_limit: storage_limit.into(),
                }
                .into_manager_operation_content()
            })
            .collect::<Vec<ManagerOperationContent>>();

        let signature = sign_operation(&source.sk, &branch, &content).unwrap();

        Operation {
            branch,
            content,
            signature,
        }
    }
    fn make_reveal_operation(
        fee: u64,
        counter: u64,
        gas_limit: u64,
        storage_limit: u64,
        source: Bootstrap,
    ) -> Operation {
        make_operation(
            fee,
            counter,
            gas_limit,
            storage_limit,
            source.clone(),
            vec![OperationContent::Reveal(RevealContent {
                pk: source.pk,
                proof: None,
            })],
        )
    }

    #[allow(clippy::too_many_arguments)]
    fn make_transaction_operation(
        fee: u64,
        counter: u64,
        gas_limit: u64,
        storage_limit: u64,
        source: Bootstrap,
        amount: Narith,
        destination: Contract,
        parameters: Parameters,
    ) -> Operation {
        make_operation(
            fee,
            counter,
            gas_limit,
            storage_limit,
            source,
            vec![OperationContent::Transfer(TransferContent {
                amount,
                destination,
                parameters,
            })],
        )
    }

    #[allow(clippy::too_many_arguments)]
    fn make_origination_operation(
        fee: u64,
        counter: u64,
        gas_limit: u64,
        storage_limit: u64,
        source: Bootstrap,
        balance: Narith,
        code: Vec<u8>,
        storage: Vec<u8>,
    ) -> Operation {
        make_operation(
            fee,
            counter,
            gas_limit,
            storage_limit,
            source,
            vec![OperationContent::Origination(OriginationContent {
                balance,
                delegate: None,
                script: Script { code, storage },
            })],
        )
    }

    fn blueprint(transactions: Vec<Transaction>) -> Blueprint {
        Blueprint {
            transactions: transactions
                .into_iter()
                .map(TezosXTransaction::from)
                .collect(),
            timestamp: Timestamp::from(0i64),
        }
    }

    fn address_from_str(s: &str) -> Option<H160> {
        let data = &hex::decode(s).unwrap();
        Some(H160::from_slice(data))
    }

    fn set_balance(eth_accounts: &mut impl KeySpace, address: &H160, balance: U256) {
        let mut account = StorageAccount::from_address(&h160_to_alloy(address)).unwrap();
        let mut info = account.info(eth_accounts).unwrap();
        info.balance = u256_to_alloy(&balance);
        account.set_info(eth_accounts, info).unwrap();
    }

    fn get_balance(eth_accounts: &mut impl KeySpace, address: &H160) -> U256 {
        let account = StorageAccount::from_address(&h160_to_alloy(address)).unwrap();
        let info = account.info(eth_accounts).unwrap();
        alloy_to_u256(&info.balance)
    }

    const DUMMY_CHAIN_ID: U256 = U256::one();
    const DUMMY_BASE_FEE_PER_GAS: u64 = MINIMUM_BASE_FEE_PER_GAS;
    const DUMMY_DA_FEE: u64 = DA_FEE_PER_BYTE;

    fn dummy_tezosx_config(spec_id: SpecId) -> TezosXChainConfig {
        TezosXChainConfig::create_config(
            DUMMY_CHAIN_ID,
            EvmLimits::default(),
            spec_id,
            ExperimentalFeatures::default(),
            DebugFeatures::default(),
            ChainId::try_from_bytes(&1u32.to_le_bytes()).unwrap(),
        )
    }

    /// A sub-block input carrying `tx`, for block `number`.
    fn sub_block_input(
        tx: EthereumTransactionCommon,
        tag: u8,
        number: u64,
    ) -> SingleTxExecutionInput {
        SingleTxExecutionInput {
            tx: TezosXTransaction::Ethereum(Box::new(Transaction {
                tx_hash: [tag; TRANSACTION_HASH_SIZE],
                content: TransactionContent::Ethereum(tx),
            })),
            timestamp: Timestamp::from(0),
            block_number: U256::from(number),
        }
    }

    /// A host with the runtime roots seeded and the dummy caller funded.
    fn sub_block_host() -> MockKernelHost {
        let mut host = MockKernelHost::default();
        let mut evm_world_state =
            host.load_or_create(EVM_WORLD_STATE_KEYSPACE_NAME).unwrap();
        store_block_fees(&mut evm_world_state, &dummy_block_fees()).unwrap();
        // The run reads its chain configuration from storage: the dummy
        // transactions are signed for `DUMMY_CHAIN_ID`.
        crate::storage::tests::store_evm_chain_id(&mut evm_world_state, &DUMMY_CHAIN_ID)
            .unwrap();
        let mut eth_accounts = host
            .load_or_create(
                tezos_evm_runtime::runtime_keyspaces::ETH_ACCOUNTS_KEYSPACE_NAME,
            )
            .unwrap();
        set_balance(
            &mut eth_accounts,
            &dummy_eth_caller(),
            U256::from(10000000000000000000u64),
        );
        host
    }

    /// Live path of the block in progress, which no promoted block leaves behind.
    const PROMOTED_BLOCK_IN_PROGRESS: RefPath =
        RefPath::assert_from(b"/common_world_state/block_in_progress");

    /// Returns whether a run left its safe copy open. A run leaves it open only
    /// after it stores its block in progress there.
    fn safe_copy_is_open(rk: &mut RuntimeKeyspaces<'_, MockKernelHost>) -> bool {
        match rk.resume_safe() {
            Ok(_) => true,
            Err(SafeCopyError::NoCopy) => false,
            Err(err) => panic!("cannot resume the safe copy: {err}"),
        }
    }

    /// The block in progress a run left in its safe copy.
    fn block_in_progress_in_safe_copy(
        rk: &mut RuntimeKeyspaces<'_, MockKernelHost>,
    ) -> BlockInProgress {
        let copy = rk.resume_safe().expect("a run left its safe copy open");
        read_block_in_progress(copy.common_world_state())
            .unwrap()
            .expect("an open safe copy holds the block in progress")
    }

    /// Leaves `bip` in a safe copy, the way a run that asks for a reboot does.
    fn leave_block_in_progress_in_safe_copy(
        rk: &mut RuntimeKeyspaces<'_, MockKernelHost>,
        bip: &BlockInProgress,
    ) {
        let mut copy = rk.start_safe().unwrap();
        store_block_in_progress(copy.common_world_state_mut(), bip).unwrap();
    }

    /// A second sub-block call for the same block resumes the block in
    /// progress the first one left under `/tmp`, so the two transactions
    /// end up in one block.
    #[test]
    fn sub_block_run_resumes_the_block_in_progress() {
        let mut host = sub_block_host();

        let bk = load_keyspaces(&mut host).unwrap();
        handle_run_transaction(
            &mut host,
            bk,
            sub_block_input(dummy_eth_transaction_zero(), 0, 1),
        )
        .expect("the first transaction runs");
        let bk = load_keyspaces(&mut host).unwrap();
        handle_run_transaction(
            &mut host,
            bk,
            sub_block_input(dummy_eth_transaction_one(), 1, 1),
        )
        .expect("the second transaction runs");

        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let bip = block_in_progress_in_safe_copy(&mut rk);
        assert_eq!(bip.valid_txs.len(), 2);
        assert_eq!(bip.cumulative_receipts.len(), 2);
    }

    /// A sub-block run that fails once a block is in progress drops the
    /// whole safe copy: the block in progress and its transactions are gone.
    #[test]
    fn failed_sub_block_run_drops_the_block_in_progress() {
        let mut host = sub_block_host();

        let bk = load_keyspaces(&mut host).unwrap();
        handle_run_transaction(
            &mut host,
            bk,
            sub_block_input(dummy_eth_transaction_zero(), 0, 1),
        )
        .expect("the first transaction runs");
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        assert!(safe_copy_is_open(&mut rk));
        drop(rk);

        // With no gas left in the kernel run, the transaction asks for a
        // reboot, which fails a sub-block run.
        host.add_execution_gas(u64::MAX / 2);
        let bk = load_keyspaces(&mut host).unwrap();
        let result = handle_run_transaction(
            &mut host,
            bk,
            sub_block_input(dummy_eth_transaction_one(), 1, 1),
        );

        let error = result.expect_err("the run asks for a reboot");
        assert_eq!(
            error.downcast_ref::<SubBlockError>(),
            Some(&SubBlockError::RebootNeeded)
        );
        assert!(host.store_has(&TMP_PATH).unwrap().is_none());
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        assert!(!safe_copy_is_open(&mut rk));
    }

    /// A sub-block run that fails to load its safe copy writes nothing: the
    /// block in progress keeps the transactions of the previous runs.
    #[test]
    fn sub_block_run_failing_to_load_keeps_the_block_in_progress() {
        let mut host = sub_block_host();

        let bk = load_keyspaces(&mut host).unwrap();
        handle_run_transaction(
            &mut host,
            bk,
            sub_block_input(dummy_eth_transaction_zero(), 0, 1),
        )
        .expect("the first transaction runs");

        // Holding a keyspace of the copy makes the run fail to resume it.
        let held = host
            .load_or_create(
                tezos_smart_rollup_keyspace::Name::try_from(
                    "/tmp/evm/eth_accounts".to_string(),
                )
                .unwrap(),
            )
            .unwrap();
        let bk = load_keyspaces(&mut host).unwrap();
        let result = handle_run_transaction(
            &mut host,
            bk,
            sub_block_input(dummy_eth_transaction_one(), 1, 1),
        );
        drop(held);

        let error = result.expect_err("the run fails to resume its safe copy");
        assert_eq!(
            error.downcast_ref::<SafeCopyError>(),
            Some(&SafeCopyError::Loader(KeySpaceLoaderError::AlreadyLoaded))
        );
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let bip = block_in_progress_in_safe_copy(&mut rk);
        drop(rk);
        assert_eq!(bip.valid_txs.len(), 1);
        assert_eq!(bip.cumulative_receipts.len(), 1);

        // The next run resumes the block in progress.
        let bk = load_keyspaces(&mut host).unwrap();
        handle_run_transaction(
            &mut host,
            bk,
            sub_block_input(dummy_eth_transaction_one(), 1, 1),
        )
        .expect("the second transaction runs");
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let bip = block_in_progress_in_safe_copy(&mut rk);
        assert_eq!(bip.valid_txs.len(), 2);
        assert_eq!(bip.cumulative_receipts.len(), 2);
    }

    /// A sub-block run that fails to start its safe copy starts no block.
    #[test]
    fn sub_block_run_failing_to_start_leaves_no_block_in_progress() {
        let mut host = sub_block_host();

        // Holding a keyspace of the copy makes the run fail to start it.
        let held = host
            .load_or_create(
                tezos_smart_rollup_keyspace::Name::try_from(
                    "/tmp/evm/eth_accounts".to_string(),
                )
                .unwrap(),
            )
            .unwrap();
        let bk = load_keyspaces(&mut host).unwrap();
        let result = handle_run_transaction(
            &mut host,
            bk,
            sub_block_input(dummy_eth_transaction_zero(), 0, 1),
        );
        drop(held);

        let error = result.expect_err("the run fails to start its safe copy");
        assert_eq!(
            error.downcast_ref::<SafeCopyError>(),
            Some(&SafeCopyError::Loader(KeySpaceLoaderError::AlreadyLoaded))
        );
        assert!(host.store_has(&TMP_PATH).unwrap().is_none());
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        assert!(!safe_copy_is_open(&mut rk));
    }

    /// An `assemble_block` that fails to finalize the block in progress
    /// drops the whole safe copy.
    #[test]
    fn failed_assemble_block_drops_the_block_in_progress() {
        let mut host = sub_block_host();
        // A block in progress with a transaction left to run cannot be
        // finalized.
        let queue =
            VecDeque::from([sub_block_input(dummy_eth_transaction_zero(), 0, 1).tx]);
        let bip = BlockInProgress::new(U256::one(), queue, U256::zero());
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        leave_block_in_progress_in_safe_copy(&mut rk, &bip);
        drop(rk);
        let bk = load_keyspaces(&mut host).unwrap();
        let input = AssembleBlockInput {
            timestamp: Timestamp::from(0),
            block_number: U256::one(),
        };

        assemble_block(&mut host, bk, input).expect_err("the block is not assembled");

        assert!(host.store_has(&TMP_PATH).unwrap().is_none());
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        assert!(!safe_copy_is_open(&mut rk));
    }

    /// A resumed block that fails drops its safe copy, and the block in
    /// progress with it.
    #[test]
    fn failed_resumed_block_drops_the_block_in_progress() {
        let mut host = MockKernelHost::default();
        // A number out of the `BlockNumber` range makes the block constants fail.
        let bip = BlockInProgress::new(U256::MAX, VecDeque::new(), U256::zero());
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        leave_block_in_progress_in_safe_copy(&mut rk, &bip);
        drop(rk);
        let mut bk = load_keyspaces(&mut host).unwrap();
        store_block_fees(bk.evm_world_state_mut(), &dummy_block_fees()).unwrap();
        let chain_config = dummy_tezosx_config(SpecId::default());
        let mut config = dummy_configuration();

        let produced = produce(&mut host, bk, &chain_config, &mut config, None, None);

        assert!(matches!(produced, Ok(ComputationResult::RebootNeeded)));
        assert!(host.store_has(&TMP_PATH).unwrap().is_none());
    }

    /// A failed block drops the safe copy it ran in, even with a savepoint
    /// left open in it, and its blueprint.
    #[test]
    fn failed_block_drops_its_safe_copy_and_its_blueprint() {
        let probe = Key::from_static(b"/probe");
        let mut host = MockKernelHost::default();
        let mut base = load_base(&mut host).unwrap();
        store_blueprints(&mut base, vec![blueprint(vec![])]);
        let mut config = dummy_configuration();
        let mut live = RuntimeKeyspaces::init(&mut host).unwrap();
        let next =
            read_next_blueprint_info_or_genesis(live.common_world_state()).unwrap();
        let error = BlockScope::run(&mut live, Opening::Start, |scope| {
            let copy = scope.rk_mut();
            copy.tez_accounts_mut().set(&probe, b"block").unwrap();
            copy.michelson_savepoint().unwrap();
            Err::<Close<()>, _>(anyhow::anyhow!("the block failed"))
        })
        .expect_err("the block fails");

        drop_failed_block(
            &mut base,
            &mut config,
            &BlockInProgressProvenance::Blueprint,
            U256::zero(),
            &next,
            error,
        )
        .expect("the blueprint is dropped");

        assert!(live.tez_accounts().get(&probe).is_none());
        assert!(live.host().store_has(&TMP_PATH).unwrap().is_none());
        assert!(!blueprint_exists(&base, U256::zero()).unwrap());
    }

    /// Before the Michelson runtime is enabled, block production resumes a
    /// block the sub-block flow started and keeps the live Michelson state.
    #[test]
    fn block_resumed_from_a_sub_block_run_keeps_the_michelson_state() {
        let probe = Key::from_static(b"/probe");
        let mut host = sub_block_host();
        {
            let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
            rk.tez_accounts_mut().set(&probe, b"accounts").unwrap();
            rk.tez_world_state_mut().set(&probe, b"state").unwrap();
        }
        let chain_config = dummy_tezosx_config(SpecId::default());
        assert!(!chain_config.is_tezos_runtime_enabled(U256::zero()));
        let bk = load_keyspaces(&mut host).unwrap();
        handle_run_transaction(
            &mut host,
            bk,
            sub_block_input(dummy_eth_transaction_zero(), 0, 0),
        )
        .expect("the transaction runs");

        let bk = load_keyspaces(&mut host).unwrap();
        produce(
            &mut host,
            bk,
            &chain_config,
            &mut dummy_configuration(),
            None,
            None,
        )
        .expect("the block is produced");

        let rk = RuntimeKeyspaces::init(&mut host).unwrap();
        assert_eq!(
            read_current_number(rk.common_world_state()).unwrap(),
            U256::zero()
        );
        assert_eq!(
            rk.tez_accounts().get(&probe).as_deref(),
            Some(&b"accounts"[..])
        );
        assert_eq!(
            rk.tez_world_state().get(&probe).as_deref(),
            Some(&b"state"[..])
        );
    }

    /// `assemble_block` finalizes the block the sub-block runs left in
    /// progress under `/tmp`, does not promote the block in progress, and
    /// deletes what the block left under `/tmp` outside its keyspaces.
    #[test]
    fn assemble_block_finalizes_the_block_in_progress() {
        let mut host = sub_block_host();
        for (tag, tx) in [
            (0, dummy_eth_transaction_zero()),
            (1, dummy_eth_transaction_one()),
        ] {
            let bk = load_keyspaces(&mut host).unwrap();
            handle_run_transaction(&mut host, bk, sub_block_input(tx, tag, 1))
                .expect("the transaction runs");
        }
        host.store_write_all(&RefPath::assert_from(b"/tmp/leftover"), b"raw")
            .unwrap();
        let bk = load_keyspaces(&mut host).unwrap();
        let input = AssembleBlockInput {
            timestamp: Timestamp::from(0),
            block_number: U256::one(),
        };

        assemble_block(&mut host, bk, input).expect("the block assembles");

        assert!(host.store_has(&TMP_PATH).unwrap().is_none());

        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let block = block_storage::read_current_etherlink_block(rk.evm_world_state())
            .unwrap()
            .expect("a current block");
        assert_eq!(block.number, U256::one());
        assert_eq!(block.transactions.len(), 2);
        assert_eq!(
            read_current_number(rk.common_world_state()).unwrap(),
            U256::one()
        );
        assert!(rk
            .host()
            .store_has(&BASE_CURRENT_BLOCK_HEADER_PATH)
            .unwrap()
            .is_none());
        assert!(!safe_copy_is_open(&mut rk));
        assert!(rk
            .host()
            .store_has(&PROMOTED_BLOCK_IN_PROGRESS)
            .unwrap()
            .is_none());
    }

    /// Returns the miner and the pool balance of an assembled block with `pool` at `pool_path`.
    fn assembled_block_with_pool_address_at(
        pool_path: &[u8],
        pool: H160,
    ) -> (H160, U256) {
        let mut host = sub_block_host();
        host.store_write_all(&RefPath::assert_from(pool_path), pool.as_bytes())
            .unwrap();
        let bk = load_keyspaces(&mut host).unwrap();
        handle_run_transaction(
            &mut host,
            bk,
            sub_block_input(dummy_eth_transaction_zero(), 0, 1),
        )
        .expect("the transaction runs");
        let bk = load_keyspaces(&mut host).unwrap();
        let input = AssembleBlockInput {
            timestamp: Timestamp::from(0),
            block_number: U256::one(),
        };
        assemble_block(&mut host, bk, input).expect("the block assembles");

        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let block = block_storage::read_current_etherlink_block(rk.evm_world_state())
            .unwrap()
            .expect("a current block");
        let miner = block.miner.expect("the block has a miner");
        (miner, get_balance(rk.eth_accounts_mut(), &pool))
    }

    /// An assembled block pays the DA fee to its miner, the pool address of `/common_world_state`.
    #[test]
    fn assembled_block_pays_the_pool_address_of_the_common_world_state() {
        let pool = H160::from_low_u64_be(0x9001);
        let (miner, balance) = assembled_block_with_pool_address_at(
            b"/common_world_state/sequencer_pool_address",
            pool,
        );
        assert_eq!(miner, pool);
        assert!(balance > U256::zero());

        let (miner, balance) = assembled_block_with_pool_address_at(
            b"/evm/world_state/sequencer_pool_address",
            pool,
        );
        assert_eq!(miner, H160::zero());
        assert_eq!(balance, U256::zero());
    }

    const OLD_SEQUENCER: &str = "edpkuSLWfVU1Vq7Jg9FucPyKmma6otcMHac9zG4oU1KMHSTBpJuGQ2";
    const NEW_SEQUENCER: &str = "edpkv4NmL2YPe8eiVGXUDXmPQybD725ofKirTzGRxs1X9UmaG3voKw";
    const COMMON_SEQUENCER_PATH: RefPath =
        RefPath::assert_from(b"/common_world_state/sequencer");
    const COMMON_SEQUENCER_KEY_CHANGE_PATH: RefPath =
        RefPath::assert_from(b"/common_world_state/sequencer_key_change");

    /// Seeds the live sequencer key and a key change active from timestamp 0.
    fn seed_active_sequencer_key_change(host: &mut MockKernelHost) {
        host.store_write_all(&COMMON_SEQUENCER_PATH, OLD_SEQUENCER.as_bytes())
            .unwrap();
        let mut bk = load_keyspaces(host).unwrap();
        store_sequencer_key_change(
            bk.common_world_state_mut(),
            EVMBasedSequencerKeyChange::new(
                PublicKey::from_b58check(NEW_SEQUENCER).unwrap(),
                Timestamp::from(0),
            ),
        )
        .unwrap();
    }

    /// The key change was applied in `/common_world_state` and nothing is in
    /// `/evm/world_state`.
    fn assert_sequencer_key_change_applied(host: &MockKernelHost) {
        assert_eq!(
            host.store_read_all(&COMMON_SEQUENCER_PATH).unwrap(),
            NEW_SEQUENCER.as_bytes()
        );
        assert!(host
            .store_has(&COMMON_SEQUENCER_KEY_CHANGE_PATH)
            .unwrap()
            .is_none());
        for old in [
            &b"/evm/world_state/sequencer"[..],
            b"/evm/world_state/sequencer_key_change",
        ] {
            assert!(host
                .store_has(&RefPath::assert_from(old))
                .unwrap()
                .is_none());
        }
    }

    /// A produced block applies the pending key change it reaches.
    #[test]
    fn produced_block_applies_the_pending_sequencer_key_change() {
        let mut host = MockKernelHost::default();
        seed_active_sequencer_key_change(&mut host);
        let mut base = load_base(&mut host).unwrap();
        let rk = RuntimeKeyspaces::init(&mut host).unwrap();
        store_inbox_blueprint(
            rk.common_world_state(),
            &mut base,
            almost_empty_blueprint(),
        )
        .unwrap();
        drop(rk);
        drop(base);
        let mut bk = load_keyspaces(&mut host).unwrap();
        store_block_fees(bk.evm_world_state_mut(), &dummy_block_fees()).unwrap();

        produce(
            &mut host,
            bk,
            &dummy_tezosx_config(SpecId::default()),
            &mut dummy_configuration(),
            None,
            None,
        )
        .expect("the block is produced");

        let rk = RuntimeKeyspaces::init(&mut host).unwrap();
        assert_eq!(
            read_current_number(rk.common_world_state()).unwrap(),
            U256::zero()
        );
        drop(rk);
        assert_sequencer_key_change_applied(&host);
    }

    /// An assembled block applies the pending key change it reaches.
    #[test]
    fn assembled_block_applies_the_pending_sequencer_key_change() {
        let mut host = sub_block_host();
        seed_active_sequencer_key_change(&mut host);
        let bk = load_keyspaces(&mut host).unwrap();
        handle_run_transaction(
            &mut host,
            bk,
            sub_block_input(dummy_eth_transaction_zero(), 0, 1),
        )
        .expect("the transaction runs");
        let bk = load_keyspaces(&mut host).unwrap();
        let input = AssembleBlockInput {
            timestamp: Timestamp::from(0),
            block_number: U256::one(),
        };

        assemble_block(&mut host, bk, input).expect("the block assembles");

        let rk = RuntimeKeyspaces::init(&mut host).unwrap();
        assert_eq!(
            read_current_number(rk.common_world_state()).unwrap(),
            U256::one()
        );
        drop(rk);
        assert_sequencer_key_change_applied(&host);
    }

    const EVM_BACKLOG_PATH: RefPath =
        RefPath::assert_from(b"/evm/world_state/fees/backlog");
    const EVM_BACKLOG_TIMESTAMP_PATH: RefPath =
        RefPath::assert_from(b"/evm/world_state/fees/last_timestamp");
    const COMMON_BACKLOG_PATH: RefPath =
        RefPath::assert_from(b"/common_world_state/fees/backlog");
    const COMMON_BACKLOG_TIMESTAMP_PATH: RefPath =
        RefPath::assert_from(b"/common_world_state/fees/last_timestamp");
    /// A gas backlog high enough to raise the base fee above its minimum.
    const HIGH_BACKLOG: u64 = 1_000_000_000;
    /// The gas the backlog loses per second, `TARGET` of `gas_price`.
    const GAS_TARGET_PER_SECOND: u64 = 13_500_000;

    /// A finished block reads the gas backlog of `/common_world_state`, and
    /// promotes the backlog it registers there, not in `/evm/world_state`: one
    /// second after the last block, the backlog is one second of target lower.
    #[test]
    fn finished_block_registers_the_gas_backlog_in_common_world_state() {
        let mut host = MockKernelHost::default();
        host.store_write_all(&COMMON_BACKLOG_PATH, &HIGH_BACKLOG.to_le_bytes())
            .unwrap();
        host.store_write_all(&COMMON_BACKLOG_TIMESTAMP_PATH, &0u64.to_le_bytes())
            .unwrap();
        let mut base = load_base(&mut host).unwrap();
        let rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let mut blueprint = almost_empty_blueprint();
        blueprint.timestamp = Timestamp::from(1);
        store_inbox_blueprint(rk.common_world_state(), &mut base, blueprint).unwrap();
        drop(rk);
        drop(base);
        let mut bk = load_keyspaces(&mut host).unwrap();
        store_block_fees(bk.evm_world_state_mut(), &dummy_block_fees()).unwrap();
        drop(bk);
        let chain_config = dummy_tezosx_config(SpecId::default());

        let bk = load_keyspaces(&mut host).unwrap();
        produce(
            &mut host,
            bk,
            &chain_config,
            &mut dummy_configuration(),
            None,
            None,
        )
        .expect("the block is produced");

        let block = block_storage::read_current_etherlink_block(
            RuntimeKeyspaces::init(&mut host).unwrap().evm_world_state(),
        )
        .unwrap()
        .expect("a current block");
        assert!(
            block.base_fee_per_gas > chain_config.get_limits().minimum_base_fee_per_gas
        );
        assert_eq!(
            host.store_read_all(&COMMON_BACKLOG_PATH).unwrap(),
            (HIGH_BACKLOG - GAS_TARGET_PER_SECOND).to_le_bytes()
        );
        assert_eq!(
            host.store_read_all(&COMMON_BACKLOG_TIMESTAMP_PATH).unwrap(),
            1u64.to_le_bytes()
        );
        for old in [&EVM_BACKLOG_PATH, &EVM_BACKLOG_TIMESTAMP_PATH] {
            assert!(host.store_has(old).unwrap().is_none());
        }
    }

    /// A sub-block run prices its block with the gas backlog of
    /// `/common_world_state`.
    #[test]
    fn sub_block_run_reads_the_gas_backlog_in_common_world_state() {
        let mut host = sub_block_host();
        host.store_write_all(&COMMON_BACKLOG_PATH, &HIGH_BACKLOG.to_le_bytes())
            .unwrap();
        host.store_write_all(&COMMON_BACKLOG_TIMESTAMP_PATH, &0u64.to_le_bytes())
            .unwrap();

        let bk = load_keyspaces(&mut host).unwrap();
        handle_run_transaction(
            &mut host,
            bk,
            sub_block_input(dummy_eth_transaction_zero(), 0, 1),
        )
        .expect("the transaction runs");

        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let bip = block_in_progress_in_safe_copy(&mut rk);
        assert!(bip.base_fee_per_gas > U256::from(DUMMY_BASE_FEE_PER_GAS));
    }

    /// A block registered in a safe copy updates the backlog `start_safe`
    /// copied, and its revert leaves the live gas backlog unchanged.
    #[test]
    fn reverted_block_leaves_the_gas_backlog_unchanged() {
        let mut host = MockKernelHost::default();
        let live_backlog = 10 * GAS_TARGET_PER_SECOND + 1_000;
        host.store_write_all(&COMMON_BACKLOG_PATH, &live_backlog.to_le_bytes())
            .unwrap();
        host.store_write_all(&COMMON_BACKLOG_TIMESTAMP_PATH, &0u64.to_le_bytes())
            .unwrap();
        {
            let mut live = RuntimeKeyspaces::init(&mut host).unwrap();
            let mut rk = live.start_safe().unwrap();
            crate::gas_price::register_block(
                rk.common_world_state_mut(),
                U256::from(5_000u64),
                Timestamp::from(10),
                0,
            )
            .unwrap();
            assert_eq!(
                crate::storage::read_backlog(rk.common_world_state()),
                Some(6_000)
            );
            assert_eq!(
                crate::storage::read_backlog_timestamp(rk.common_world_state()),
                Some(10)
            );
            rk.revert_safe().unwrap();
        }

        assert_eq!(
            host.store_read_all(&COMMON_BACKLOG_PATH).unwrap(),
            live_backlog.to_le_bytes()
        );
        assert_eq!(
            host.store_read_all(&COMMON_BACKLOG_TIMESTAMP_PATH).unwrap(),
            0u64.to_le_bytes()
        );
    }

    /// A gas backlog stored by a V72 kernel gives the next block the same base
    /// fee per gas once the V73 migration moves it.
    #[test]
    fn v73_migration_keeps_the_base_fee_per_gas() {
        let mut host = MockKernelHost::default();
        host.store_write_all(&EVM_BACKLOG_PATH, &HIGH_BACKLOG.to_le_bytes())
            .unwrap();
        host.store_write_all(&EVM_BACKLOG_TIMESTAMP_PATH, &0u64.to_le_bytes())
            .unwrap();
        let chain_config = dummy_tezosx_config(SpecId::default());
        // A V72 kernel reads the backlog from `/evm/world_state`.
        let v72_base_fee_per_gas = {
            let bk = load_keyspaces(&mut host).unwrap();
            bip_from_blueprint(
                bk.evm_world_state(),
                &chain_config,
                U256::zero(),
                H256::zero(),
                H256::zero(),
                almost_empty_blueprint(),
            )
            .base_fee_per_gas
        };
        assert!(
            v72_base_fee_per_gas > chain_config.get_limits().minimum_base_fee_per_gas
        );
        let mut base = load_base(&mut host).unwrap();
        let rk = RuntimeKeyspaces::init(&mut host).unwrap();
        store_storage_version(&mut base, StorageVersion::V72).unwrap();
        store_inbox_blueprint(
            rk.common_world_state(),
            &mut base,
            almost_empty_blueprint(),
        )
        .unwrap();
        drop(rk);
        drop(base);

        let mut bk = load_keyspaces(&mut host).unwrap();
        storage_migration(&mut host, &mut bk).unwrap();

        let (mut base, mut kernel) = bk.into_base_and_kernel();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let parsed = build_next_bip_from_blueprints(
            &mut rk,
            &mut base,
            &mut kernel,
            &chain_config,
            &NextBlueprintInfo::genesis(),
            &mut dummy_configuration(),
            &None,
        )
        .unwrap();
        let BlueprintParsing::Next(bip) = parsed else {
            panic!("the blueprint parses into a block in progress")
        };
        assert_eq!(bip.base_fee_per_gas, v72_base_fee_per_gas);
    }

    const BASE_CURRENT_BLOCK_HEADER_PATH: RefPath =
        RefPath::assert_from(b"/base/current_block_header");

    /// A block header for block `number`, with the genesis chain header.
    fn block_header(number: u64) -> BlockHeader<ChainHeader> {
        BlockHeader {
            blueprint_header: BlueprintHeader {
                number: U256::from(number),
                timestamp: Timestamp::from(0),
            },
            chain_header: ChainHeader::Eth(EVMBlockHeader::genesis_header()),
        }
    }

    /// A produced block stores its header in the live `/common_world_state`.
    #[test]
    fn produced_block_stores_its_header_in_common_world_state() {
        let mut host = MockKernelHost::default();
        let mut base = load_base(&mut host).unwrap();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        store_inbox_blueprint(
            rk.common_world_state(),
            &mut base,
            almost_empty_blueprint(),
        )
        .unwrap();
        store_block_fees(rk.evm_world_state_mut(), &dummy_block_fees()).unwrap();
        drop(rk);
        drop(base);
        let chain_config = dummy_tezosx_config(SpecId::default());

        let bk = load_keyspaces(&mut host).unwrap();
        produce(
            &mut host,
            bk,
            &chain_config,
            &mut dummy_configuration(),
            None,
            None,
        )
        .expect("the block is produced");

        let rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let header = read_current_block_header::<EVMBlockHeader>(rk.common_world_state())
            .unwrap()
            .unwrap();
        let block = block_storage::read_current_etherlink_block(rk.evm_world_state())
            .unwrap()
            .expect("a current block");
        drop(rk);
        assert_eq!(header.blueprint_header.number, U256::zero());
        assert_eq!(header.chain_header.hash, block.hash);
        assert!(host
            .store_has(&BASE_CURRENT_BLOCK_HEADER_PATH)
            .unwrap()
            .is_none());
        assert!(host.store_has(&TMP_PATH).unwrap().is_none());
    }

    /// A failed block keeps the live header and drops its own blueprint only.
    #[test]
    fn failed_block_keeps_the_header_and_drops_its_blueprint() {
        let mut host = MockKernelHost::default();
        let mut base = load_base(&mut host).unwrap();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        store_current_block_header(rk.common_world_state_mut(), &block_header(4))
            .unwrap();
        // A delayed transaction with a zero base fee fails the fee settlement.
        let failing = blueprint(vec![Transaction {
            tx_hash: [0; TRANSACTION_HASH_SIZE],
            content: EthereumDelayed(dummy_eth_transaction_zero()),
        }]);
        store_blueprints_from_number(
            &mut base,
            U256::from(5),
            vec![failing, almost_empty_blueprint()],
        );
        set_balance(
            rk.eth_accounts_mut(),
            &dummy_eth_caller(),
            U256::from(10000000000000000000u64),
        );
        let zero_base_fee =
            BlockFees::new(U256::zero(), U256::zero(), U256::from(DUMMY_DA_FEE));
        store_block_fees(rk.evm_world_state_mut(), &zero_base_fee).unwrap();
        drop(rk);
        drop(base);
        let header_bytes = host.store_read_all(&CURRENT_BLOCK_HEADER_PATH).unwrap();
        let chain_config = TezosXChainConfig::create_config(
            DUMMY_CHAIN_ID,
            EvmLimits {
                minimum_base_fee_per_gas: U256::zero(),
                ..EvmLimits::default()
            },
            SpecId::default(),
            ExperimentalFeatures::default(),
            DebugFeatures::default(),
            ChainId::try_from_bytes(&1u32.to_le_bytes()).unwrap(),
        );

        let bk = load_keyspaces(&mut host).unwrap();
        let computation = produce(
            &mut host,
            bk,
            &chain_config,
            &mut dummy_configuration(),
            None,
            None,
        )
        .expect("A failed block is reverted, not propagated");

        assert_eq!(ComputationResult::RebootNeeded, computation);
        assert_eq!(
            host.store_read_all(&CURRENT_BLOCK_HEADER_PATH).unwrap(),
            header_bytes
        );
        let base = load_base(&mut host).unwrap();
        assert!(!blueprint_exists(&base, U256::from(5)).unwrap());
        assert!(blueprint_exists(&base, U256::from(6)).unwrap());
    }

    /// `drop_next_blueprint` drops the blueprint that follows the live header.
    #[test]
    fn drop_next_blueprint_follows_the_live_header() {
        let mut host = MockKernelHost::default();
        let mut base = load_base(&mut host).unwrap();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        store_current_block_header(rk.common_world_state_mut(), &block_header(4))
            .unwrap();
        store_blueprints(
            &mut base,
            (0..7).map(|_| almost_empty_blueprint()).collect(),
        );
        drop(rk);
        drop(base);

        let mut bk = load_keyspaces(&mut host).unwrap();
        drop_next_blueprint(&mut bk, &mut dummy_configuration()).unwrap();

        for number in 0..7u64 {
            assert_eq!(
                blueprint_exists(bk.base(), U256::from(number)).unwrap(),
                number != 5,
                "blueprint {number}"
            );
        }
    }

    /// A host with block 0 promoted and block 1 pending in its safe copy.
    fn host_with_pending_block() -> (MockKernelHost, TezosXChainConfig, Configuration) {
        let mut host = MockKernelHost::default();
        let mut base = load_base(&mut host).unwrap();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let sender = H160::from_str(TEST_ADDR).unwrap();
        set_balance(
            rk.eth_accounts_mut(),
            &sender,
            U256::from(10000000000000000000u64),
        );
        let [create_transaction, loop_300_tx, loop_300_tx2] =
            loop_contract_transactions();
        store_blueprints(
            &mut base,
            vec![
                almost_empty_blueprint(),
                blueprint(vec![
                    wrap_transaction(0, create_transaction),
                    wrap_transaction(1, loop_300_tx),
                    wrap_transaction(2, loop_300_tx2),
                ]),
            ],
        );
        store_block_fees(rk.evm_world_state_mut(), &dummy_block_fees()).unwrap();
        drop(rk);
        drop(base);
        let mut chain_config = dummy_tezosx_config(SpecId::default());
        chain_config.limits_mut().maximum_gas_limit = 560_000;
        let mut configuration = dummy_configuration();
        for _ in 0..2 {
            host.execution_gas_used = 0;
            let bk = load_keyspaces(&mut host).unwrap();
            produce(&mut host, bk, &chain_config, &mut configuration, None, None)
                .expect("Should have produced");
        }
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        assert_eq!(
            read_current_number(rk.common_world_state()).unwrap(),
            U256::zero()
        );
        let bip = block_in_progress_in_safe_copy(&mut rk);
        drop(rk);
        assert_eq!(bip.number, U256::one());
        (host, chain_config, configuration)
    }

    /// Runs the storage migration from `version` to its end; returns the steps.
    fn migrate_from(host: &mut MockKernelHost, version: StorageVersion) -> usize {
        let mut bk = load_keyspaces(host).unwrap();
        store_storage_version(bk.base_mut(), version).unwrap();
        for steps in 0..100 {
            if storage_migration(host, &mut bk).unwrap() != MigrationStatus::InProgress {
                return steps;
            }
        }
        panic!("The storage migration should have ended within 100 runs");
    }

    /// A migration drops the pending block of a V72 kernel, then it is rebuilt.
    #[test]
    fn migration_drops_the_pending_block_and_the_block_is_rebuilt() {
        let (mut host, chain_config, mut configuration) = host_with_pending_block();

        // Lay out the header and gas backlog the way a V72 kernel left them.
        let header_bytes = host.store_read_all(&CURRENT_BLOCK_HEADER_PATH).unwrap();
        host.store_move(&CURRENT_BLOCK_HEADER_PATH, &BASE_CURRENT_BLOCK_HEADER_PATH)
            .unwrap();
        host.store_delete(&RefPath::assert_from(
            b"/tmp/common_world_state/current_block_header",
        ))
        .unwrap();
        let backlog_bytes = host.store_read_all(&COMMON_BACKLOG_PATH).unwrap();
        let timestamp_bytes =
            host.store_read_all(&COMMON_BACKLOG_TIMESTAMP_PATH).unwrap();
        host.store_move(&COMMON_BACKLOG_PATH, &EVM_BACKLOG_PATH)
            .unwrap();
        host.store_move(&COMMON_BACKLOG_TIMESTAMP_PATH, &EVM_BACKLOG_TIMESTAMP_PATH)
            .unwrap();
        host.store_move(
            &RefPath::assert_from(b"/tmp/common_world_state/fees/backlog"),
            &RefPath::assert_from(b"/tmp/evm/world_state/fees/backlog"),
        )
        .unwrap();
        host.store_move(
            &RefPath::assert_from(b"/tmp/common_world_state/fees/last_timestamp"),
            &RefPath::assert_from(b"/tmp/evm/world_state/fees/last_timestamp"),
        )
        .unwrap();

        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let bip = block_in_progress_in_safe_copy(&mut rk);
        drop(rk);
        assert!(!bip.valid_txs.is_empty());
        assert!(blueprint_exists(&load_base(&mut host).unwrap(), U256::one()).unwrap());

        assert!(migrate_from(&mut host, StorageVersion::V72) >= 2);
        assert!(host.store_has(&TMP_PATH).unwrap().is_none());
        assert_eq!(
            host.store_read_all(&CURRENT_BLOCK_HEADER_PATH).unwrap(),
            header_bytes
        );
        assert_eq!(
            host.store_read_all(&COMMON_BACKLOG_PATH).unwrap(),
            backlog_bytes
        );
        assert_eq!(
            host.store_read_all(&COMMON_BACKLOG_TIMESTAMP_PATH).unwrap(),
            timestamp_bytes
        );
        assert!(blueprint_exists(&load_base(&mut host).unwrap(), U256::one()).unwrap());
        let rk = RuntimeKeyspaces::init(&mut host).unwrap();
        assert_eq!(
            read_current_number(rk.common_world_state()).unwrap(),
            U256::zero()
        );
        drop(rk);

        produce_until_finished(&mut host, &chain_config, &mut configuration);

        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let block = block_storage::read_current_etherlink_block(rk.evm_world_state())
            .unwrap()
            .expect("a current block");
        assert_eq!(block.number, U256::one());
        assert_eq!(block.transactions.len(), 3);
        assert!(!safe_copy_is_open(&mut rk));
        assert!(rk
            .host()
            .store_has(&PROMOTED_BLOCK_IN_PROGRESS)
            .unwrap()
            .is_none());
        for old in [
            &BASE_CURRENT_BLOCK_HEADER_PATH,
            &EVM_BACKLOG_PATH,
            &EVM_BACKLOG_TIMESTAMP_PATH,
        ] {
            assert!(rk.host().store_has(old).unwrap().is_none());
        }
        let header = read_current_block_header::<EVMBlockHeader>(rk.common_world_state())
            .unwrap()
            .unwrap();
        assert_eq!(header.blueprint_header.number, U256::one());
        assert_eq!(header.chain_header.hash, block.hash);
    }

    /// A migration that applies no step keeps the pending block, which then resumes.
    #[test]
    fn migration_without_step_keeps_the_pending_block() {
        let (mut host, chain_config, mut configuration) = host_with_pending_block();
        let in_progress =
            RefPath::assert_from(b"/tmp/common_world_state/block_in_progress");
        let bip_bytes = host.store_read_all(&in_progress).unwrap();
        let probe = RefPath::assert_from(b"/tmp/evm/world_state/probe");
        host.store_write_all(&probe, b"probe").unwrap();

        assert_eq!(migrate_from(&mut host, crate::storage::STORAGE_VERSION), 0);
        assert_eq!(host.store_read_all(&in_progress).unwrap(), bip_bytes);
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        assert!(safe_copy_is_open(&mut rk));
        drop(rk);

        produce_until_finished(&mut host, &chain_config, &mut configuration);

        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let block = block_storage::read_current_etherlink_block(rk.evm_world_state())
            .unwrap()
            .expect("a current block");
        assert_eq!(block.number, U256::one());
        assert_eq!(block.transactions.len(), 3);
        assert!(!safe_copy_is_open(&mut rk));
        assert!(rk
            .host()
            .store_has(&PROMOTED_BLOCK_IN_PROGRESS)
            .unwrap()
            .is_none());
        let promoted_probe = RefPath::assert_from(b"/evm/world_state/probe");
        assert_eq!(rk.host().store_read_all(&promoted_probe).unwrap(), b"probe");
    }

    /// The five keys of the sequencer state, with the bytes a V74 kernel keeps.
    fn sequencer_state_values() -> [(&'static str, Vec<u8>); 5] {
        let far = Timestamp::from(1_000_000_000i64);
        let upgrade = SequencerUpgrade {
            sequencer: PublicKey::from_b58check(NEW_SEQUENCER).unwrap(),
            pool_address: H160::from_low_u64_be(42),
            activation_timestamp: far,
        };
        let key_change = EVMBasedSequencerKeyChange::new(
            PublicKey::from_b58check(NEW_SEQUENCER).unwrap(),
            far,
        );
        let mut counter = [0u8; 32];
        counter[0] = 5;
        [
            ("sequencer", OLD_SEQUENCER.as_bytes().to_vec()),
            ("sequencer_upgrade", rlp::encode(&upgrade).to_vec()),
            ("sequencer_key_change", rlp::encode(&key_change).to_vec()),
            ("sequencer_change_counter", counter.to_vec()),
            (
                "sequencer_governance",
                b"KT18amZmM5W7qDWVt2pH6uj7sCEd3kbzLrHT".to_vec(),
            ),
        ]
    }

    fn path_of(root: &str, key: &str) -> OwnedPath {
        OwnedPath::try_from(format!("{root}/{key}")).unwrap()
    }

    /// The V75 migration under a pending block moves the sequencer state, and
    /// the rebuilt block keeps it.
    #[test]
    fn v75_migration_under_a_pending_block_keeps_the_sequencer_state() {
        let (mut host, chain_config, mut configuration) = host_with_pending_block();
        for (key, bytes) in sequencer_state_values() {
            for root in ["/evm/world_state", "/tmp/evm/world_state"] {
                host.store_write_all(&path_of(root, key), &bytes).unwrap();
            }
        }
        // A waiting upgrade compares its activation with the L1 timestamp.
        let mut base = load_base(&mut host).unwrap();
        store_last_info_per_level_timestamp(&mut base, Timestamp::from(0)).unwrap();
        drop(base);

        migrate_from(&mut host, StorageVersion::V74);

        assert!(host.store_has(&TMP_PATH).unwrap().is_none());
        for (key, bytes) in sequencer_state_values() {
            assert_eq!(
                host.store_read_all(&path_of("/common_world_state", key))
                    .unwrap(),
                bytes
            );
            assert!(host
                .store_has(&path_of("/evm/world_state", key))
                .unwrap()
                .is_none());
        }

        produce_until_finished(&mut host, &chain_config, &mut configuration);

        let rk = RuntimeKeyspaces::init(&mut host).unwrap();
        assert_eq!(
            read_current_number(rk.common_world_state()).unwrap(),
            U256::one()
        );
        drop(rk);
        for (key, bytes) in sequencer_state_values() {
            assert_eq!(
                host.store_read_all(&path_of("/common_world_state", key))
                    .unwrap(),
                bytes
            );
            for root in ["/evm/world_state", "/tmp/evm/world_state"] {
                assert!(host.store_has(&path_of(root, key)).unwrap().is_none());
            }
        }
        let bk = load_keyspaces(&mut host).unwrap();
        let conf = fetch_configuration(&bk);
        match conf.mode {
            ConfigurationMode::Sequencer(config) => {
                assert_eq!(config.sequencer.to_b58check(), OLD_SEQUENCER)
            }
            ConfigurationMode::Proxy => panic!("expected the sequencer mode"),
        }
        assert_eq!(
            read_sequencer_change_counter(bk.common_world_state()),
            u256_to_alloy(&U256::from(5))
        );
    }

    const EVM_POOL_ADDRESS_PATH: RefPath =
        RefPath::assert_from(b"/evm/world_state/sequencer_pool_address");
    const COMMON_POOL_ADDRESS_PATH: RefPath =
        RefPath::assert_from(b"/common_world_state/sequencer_pool_address");

    /// An upgrade due under a pending block writes its pool address after the block is promoted.
    #[test]
    fn pool_address_of_an_upgrade_due_under_a_pending_block_is_written_after_it() {
        let (mut host, chain_config, mut configuration) = host_with_pending_block();
        let pool = H160::from_low_u64_be(0x9001);
        let upgrade = SequencerUpgrade {
            sequencer: PublicKey::from_b58check(NEW_SEQUENCER).unwrap(),
            pool_address: pool,
            activation_timestamp: Timestamp::from(10),
        };
        let upgrade_path = RefPath::assert_from(b"/common_world_state/sequencer_upgrade");
        for path in [
            &upgrade_path,
            &RefPath::assert_from(b"/tmp/common_world_state/sequencer_upgrade"),
        ] {
            host.store_write_all(path, &rlp::encode(&upgrade)).unwrap();
        }
        let mut base = load_base(&mut host).unwrap();
        store_last_info_per_level_timestamp(&mut base, Timestamp::from(20)).unwrap();
        drop(base);

        // The first run keeps the gas of the previous one, so it reboots with block 1 pending.
        let mut runs = 0;
        while read_current_number(
            RuntimeKeyspaces::init(&mut host)
                .unwrap()
                .common_world_state(),
        )
        .unwrap()
            < U256::one()
        {
            assert!(runs < 5, "block 1 should have finished within five runs");
            if runs > 0 {
                host.execution_gas_used = 0;
            }
            runs += 1;
            let bk = load_keyspaces(&mut host).unwrap();
            produce(&mut host, bk, &chain_config, &mut configuration, None, None)
                .expect("Should have produced");
            assert!(host.store_has(&COMMON_POOL_ADDRESS_PATH).unwrap().is_none());
            assert!(host.store_has(&upgrade_path).unwrap().is_some());
        }

        host.execution_gas_used = 0;
        let bk = load_keyspaces(&mut host).unwrap();
        produce(&mut host, bk, &chain_config, &mut configuration, None, None)
            .expect("Should have produced");

        let bk = load_keyspaces(&mut host).unwrap();
        assert_eq!(
            crate::storage::read_sequencer_pool_address(bk.common_world_state()),
            Some(pool)
        );
        assert!(host.store_has(&upgrade_path).unwrap().is_none());
        assert!(host.store_has(&EVM_POOL_ADDRESS_PATH).unwrap().is_none());
        assert!(host.store_has(&TMP_PATH).unwrap().is_none());
    }

    /// The V76 migration under a pending block moves the pool address, and the rebuilt block keeps it.
    #[test]
    fn v76_migration_under_a_pending_block_keeps_the_pool_address() {
        let (mut host, chain_config, mut configuration) = host_with_pending_block();
        let pool = H160::from_low_u64_be(0x9001);
        for path in [
            &EVM_POOL_ADDRESS_PATH,
            &RefPath::assert_from(b"/tmp/evm/world_state/sequencer_pool_address"),
        ] {
            host.store_write_all(path, pool.as_bytes()).unwrap();
        }

        migrate_from(&mut host, StorageVersion::V75);

        assert!(host.store_has(&TMP_PATH).unwrap().is_none());
        assert_eq!(
            host.store_read_all(&COMMON_POOL_ADDRESS_PATH).unwrap(),
            pool.as_bytes()
        );
        assert!(host.store_has(&EVM_POOL_ADDRESS_PATH).unwrap().is_none());

        produce_until_finished(&mut host, &chain_config, &mut configuration);

        let rk = RuntimeKeyspaces::init(&mut host).unwrap();
        assert_eq!(
            read_current_number(rk.common_world_state()).unwrap(),
            U256::one()
        );
        drop(rk);
        let bk = load_keyspaces(&mut host).unwrap();
        assert_eq!(
            crate::storage::read_sequencer_pool_address(bk.common_world_state()),
            Some(pool)
        );
        drop(bk);
        assert!(host.store_has(&EVM_POOL_ADDRESS_PATH).unwrap().is_none());
    }

    /// The V77 migration under a pending block moves the ticketer, and the rebuilt block keeps it.
    #[test]
    fn v77_migration_under_a_pending_block_keeps_the_ticketer() {
        let (mut host, chain_config, mut configuration) = host_with_pending_block();
        let ticketer = "KT1DWVsu4Jtu2ficZ1qtNheGPunm5YVniegT";
        let evm_ticketer_path = RefPath::assert_from(b"/evm/world_state/ticketer");
        let common_ticketer_path = RefPath::assert_from(b"/common_world_state/ticketer");
        for path in [
            &evm_ticketer_path,
            &RefPath::assert_from(b"/tmp/evm/world_state/ticketer"),
        ] {
            host.store_write_all(path, ticketer.as_bytes()).unwrap();
        }

        migrate_from(&mut host, StorageVersion::V76);

        assert!(host.store_has(&TMP_PATH).unwrap().is_none());
        assert_eq!(
            host.store_read_all(&common_ticketer_path).unwrap(),
            ticketer.as_bytes()
        );
        assert!(host.store_has(&evm_ticketer_path).unwrap().is_none());

        produce_until_finished(&mut host, &chain_config, &mut configuration);

        let rk = RuntimeKeyspaces::init(&mut host).unwrap();
        assert_eq!(
            read_current_number(rk.common_world_state()).unwrap(),
            U256::one()
        );
        drop(rk);
        let bk = load_keyspaces(&mut host).unwrap();
        assert_eq!(
            fetch_configuration(&bk).common.tezos_contracts.ticketer,
            Some(ContractKt1Hash::from_b58check(ticketer).unwrap())
        );
    }

    fn dummy_configuration() -> Configuration {
        Configuration::default()
    }

    fn dummy_block_fees() -> BlockFees {
        BlockFees::new(
            U256::from(DUMMY_BASE_FEE_PER_GAS),
            U256::from(DUMMY_BASE_FEE_PER_GAS),
            U256::from(DUMMY_DA_FEE),
        )
    }

    fn dummy_eth_gen_transaction(
        nonce: u64,
        type_: TransactionType,
    ) -> EthereumTransactionCommon {
        let chain_id = Some(DUMMY_CHAIN_ID);
        let gas_price = U256::from(DUMMY_BASE_FEE_PER_GAS);
        let gas_limit = 21000u64;

        let gas_for_fees = crate::fees::gas_for_fees(
            DUMMY_DA_FEE.into(),
            DUMMY_BASE_FEE_PER_GAS.into(),
            &[],
            &[],
            0,
        )
        .unwrap();
        let gas_limit = gas_limit + gas_for_fees;

        let to = address_from_str("423163e58aabec5daa3dd1130b759d24bef0f6ea");
        let value = U256::from(500000000u64);
        let data: Vec<u8> = vec![];
        EthereumTransactionCommon::new(
            type_,
            chain_id,
            nonce,
            gas_price,
            gas_price,
            gas_limit,
            to,
            value,
            data,
            vec![],
            None,
            None,
        )
    }

    // When updating the dummy txs, you can use the `resign` function to get the updated
    // signatures (see bottom of test module)
    fn dummy_eth_caller() -> H160 {
        H160::from_str("f95abdf6ede4c3703e0e9453771fbee8592d31e9").unwrap()
    }

    fn sign_transaction(tx: EthereumTransactionCommon) -> EthereumTransactionCommon {
        let private_key =
            "e922354a3e5902b5ac474f3ff08a79cff43533826b8f451ae2190b65a9d26158";

        tx.sign_transaction(private_key.to_string()).unwrap()
    }

    fn make_dummy_transaction(
        nonce: u64,
        type_: TransactionType,
    ) -> EthereumTransactionCommon {
        let tx = dummy_eth_gen_transaction(nonce, type_);
        sign_transaction(tx)
    }

    // A type-4 (EIP-7702) transaction whose authorization list is present but
    // empty. REVM rejects this shape with "Authorization list cannot be empty
    // per EIP-7702" while building the transaction environment, before any
    // state is touched (see `revm/src/lib.rs`). Signed with the same key as the
    // other dummy transactions, so the caller is `dummy_eth_caller()`.
    fn dummy_eip7702_empty_authorization_list_tx() -> EthereumTransactionCommon {
        let gas_price = U256::from(DUMMY_BASE_FEE_PER_GAS);
        let to = address_from_str("423163e58aabec5daa3dd1130b759d24bef0f6ea");
        let tx = EthereumTransactionCommon::new(
            TransactionType::Eip7702,
            Some(DUMMY_CHAIN_ID),
            0,
            gas_price,
            gas_price,
            100_000u64,
            to,
            U256::zero(),
            vec![],
            vec![],
            // The poison shape: an EIP-7702 authorization list that is present
            // but empty.
            Some(vec![]),
            None,
        );
        sign_transaction(tx)
    }

    fn dummy_eip7702_creation_tx() -> EthereumTransactionCommon {
        let gas_price = U256::from(DUMMY_BASE_FEE_PER_GAS);
        let mut authorization = rlp::RlpStream::new_list(6);
        authorization
            .append(&DUMMY_CHAIN_ID)
            .append(&H160::zero())
            .append(&0u64)
            .append(&0u8)
            .append(&U256::one())
            .append(&U256::one());
        let authorization = rlp::decode(&authorization.out()).unwrap();
        let tx = EthereumTransactionCommon::new(
            TransactionType::Eip7702,
            Some(DUMMY_CHAIN_ID),
            0,
            gas_price,
            gas_price,
            100_000u64,
            // The poison shape: an EIP-7702 transaction without destination.
            None,
            U256::zero(),
            vec![],
            vec![],
            Some(vec![authorization]),
            None,
        );
        sign_transaction(tx)
    }

    fn dummy_eth_transaction_zero() -> EthereumTransactionCommon {
        // corresponding caller's address is 0xf95abdf6ede4c3703e0e9453771fbee8592d31e9
        // private key 0xe922354a3e5902b5ac474f3ff08a79cff43533826b8f451ae2190b65a9d26158
        let nonce = 0;
        make_dummy_transaction(nonce, TransactionType::Legacy)
    }

    fn dummy_eth_transaction_one() -> EthereumTransactionCommon {
        // corresponding caller's address is 0xf95abdf6ede4c3703e0e9453771fbee8592d31e9
        // private key 0xe922354a3e5902b5ac474f3ff08a79cff43533826b8f451ae2190b65a9d26158
        let nonce = 1;
        make_dummy_transaction(nonce, TransactionType::Legacy)
    }

    fn dummy_eth_transaction_value_above_balance() -> EthereumTransactionCommon {
        let mut tx = dummy_eth_gen_transaction(0, TransactionType::Legacy);
        // The poison shape: a value no balance can cover.
        tx.value = U256::from(2).pow(U256::from(200));
        sign_transaction(tx)
    }

    fn dummy_eth_transaction_deploy_from_nonce_and_pk(
        nonce: u64,
        private_key: &str,
    ) -> EthereumTransactionCommon {
        let gas_price = U256::from(DUMMY_BASE_FEE_PER_GAS);
        // gas limit was estimated using Remix on Shanghai network (256,842)
        // plus a safety margin for gas accounting discrepancies
        let gas_limit = 300_000u64;
        let value = U256::zero();
        // corresponding contract is kernel_benchmark/scripts/benchmarks/contracts/storage.sol
        let data: Vec<u8> = hex::decode("608060405234801561001057600080fd5b5061017f806100206000396000f3fe608060405234801561001057600080fd5b50600436106100415760003560e01c80634e70b1dc1461004657806360fe47b1146100645780636d4ce63c14610080575b600080fd5b61004e61009e565b60405161005b91906100d0565b60405180910390f35b61007e6004803603810190610079919061011c565b6100a4565b005b6100886100ae565b60405161009591906100d0565b60405180910390f35b60005481565b8060008190555050565b60008054905090565b6000819050919050565b6100ca816100b7565b82525050565b60006020820190506100e560008301846100c1565b92915050565b600080fd5b6100f9816100b7565b811461010457600080fd5b50565b600081359050610116816100f0565b92915050565b600060208284031215610132576101316100eb565b5b600061014084828501610107565b9150509291505056fea2646970667358221220ec57e49a647342208a1f5c9b1f2049bf1a27f02e19940819f38929bf67670a5964736f6c63430008120033").unwrap();

        let gas_for_fees =
            crate::fees::gas_for_fees(DUMMY_DA_FEE.into(), gas_price, &data, &[], 0)
                .unwrap();
        let gas_limit = gas_limit + gas_for_fees;

        let tx = EthereumTransactionCommon::new(
            tezos_ethereum::transaction::TransactionType::Legacy,
            Some(DUMMY_CHAIN_ID),
            nonce,
            gas_price,
            gas_price,
            gas_limit,
            None,
            value,
            data,
            vec![],
            None,
            None,
        );

        tx.sign_transaction(private_key.to_string()).unwrap()
    }

    fn dummy_eth_transaction_deploy() -> EthereumTransactionCommon {
        // corresponding caller's address is 0xaf1276cbb260bb13deddb4209ae99ae6e497f446
        dummy_eth_transaction_deploy_from_nonce_and_pk(
            0,
            "dcdff53b4f013dbcdc717f89fe3bf4d8b10512aae282b48e01d7530470382701",
        )
    }

    fn store_blueprints_from_number(
        base: &mut impl KeySpace,
        start_number: U256,
        blueprints: Vec<Blueprint>,
    ) {
        for (i, blueprint) in blueprints.into_iter().enumerate() {
            store_inbox_blueprint_by_number(
                base,
                blueprint,
                start_number + U256::from(i),
            )
            .expect("Should have stored blueprint");
        }
    }

    fn store_blueprints(base: &mut impl KeySpace, blueprints: Vec<Blueprint>) {
        store_blueprints_from_number(base, U256::zero(), blueprints)
    }

    fn store_block_fees(
        evm_world_state: &mut impl KeySpace,
        block_fees: &BlockFees,
    ) -> Result<(), KeySpaceError> {
        storage::store_minimum_base_fee_per_gas(
            evm_world_state,
            &block_fees.minimum_base_fee_per_gas(),
        )?;
        storage::store_da_fee(evm_world_state, &block_fees.da_fee_per_byte())?;
        Ok(())
    }

    fn produce_block_with_several_valid_txs<Host>(
        host: &mut Host,
        mut bk: BlueprintKeyspaces<impl KeySpace>,
    ) where
        Host: StorageV1 + HostReveal + WasmHost + WithGas + KeySpaceLoader,
    {
        let tx_hash_0 = [0; TRANSACTION_HASH_SIZE];
        let tx_hash_1 = [1; TRANSACTION_HASH_SIZE];

        let transactions = vec![
            Transaction {
                tx_hash: tx_hash_0,
                content: Ethereum(dummy_eth_transaction_zero()),
            },
            Transaction {
                tx_hash: tx_hash_1,
                content: Ethereum(dummy_eth_transaction_one()),
            },
        ];

        store_blueprints(bk.base_mut(), vec![blueprint(transactions)]);

        let mut eth_accounts = host
            .load_or_create(
                tezos_evm_runtime::runtime_keyspaces::ETH_ACCOUNTS_KEYSPACE_NAME,
            )
            .unwrap();
        let sender = dummy_eth_caller();
        set_balance(
            &mut eth_accounts,
            &sender,
            U256::from(10000000000000000000u64),
        );
        store_block_fees(bk.evm_world_state_mut(), &dummy_block_fees()).unwrap();
        drop(eth_accounts);

        produce(
            host,
            bk,
            &dummy_tezosx_config(SpecId::default()),
            &mut dummy_configuration(),
            None,
            None,
        )
        .expect("The block production failed.");
    }

    fn assert_current_block_reading_validity(evm_world_state: &impl KeySpace) {
        match block_storage::read_current_etherlink_block(evm_world_state) {
            Ok(Some(_)) => (),
            Ok(None) => panic!("No current block\n"),
            Err(e) => {
                panic!("Block reading failed: {e:?}\n")
            }
        }
    }

    fn dummy_tezosx_config_with_tezos_runtime(
        host: &mut impl StorageV1,
        base: &mut impl KeySpace,
    ) -> TezosXChainConfig {
        host.store_write(&crate::storage::ENABLE_TEZOS_RUNTIME, &[], 0)
            .expect("Should have written feature flag");
        let experimental_features = ExperimentalFeatures::read_from_storage(base);
        let debug_features = DebugFeatures::read_from_storage(base);
        TezosXChainConfig::create_config(
            DUMMY_CHAIN_ID,
            EvmLimits::default(),
            SpecId::default(),
            experimental_features,
            debug_features,
            ChainId::try_from_bytes(&1u32.to_le_bytes()).unwrap(),
        )
    }

    #[test]
    // Test that a TezBlock is created and stored when Tezos operations are executed via EVM chain config
    fn test_tezblock_stored_after_tezos_operation() {
        use tezos_execution::account_storage::TezosAccountInfo;

        let mut host = MockKernelHost::default();
        let bootstrap = bootstrap1();

        // The accounts are set up through `rk`, which is dropped before `bk`
        // loads the world states again.
        {
            let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();

            // Store bootstrap2 in the tezlink context to ensure the
            // Tezlink context is not empty and can thus be backed up
            context::implicit_from_public_key_hash(&bootstrap2().pkh)
                .expect("Account interface should be correct")
                .allocate(rk.tez_accounts_mut())
                .expect("Contract initialization should have succeed");

            // Initialize the Tezos account in the TezosX storage path
            // (read by the Michelson runtime in apply.rs for TezosDelayed operations)
            let account_info = TezosAccountInfo {
                balance: Mutez::try_from(10u64).unwrap(),
                nonce: 0,
                pub_key: None,
            };
            set_tezos_account_info(rk.tez_accounts_mut(), &bootstrap.pkh, account_info)
                .expect("Should have set account info");
        }

        let mut bk = load_keyspaces(&mut host).unwrap();
        let chain_config =
            dummy_tezosx_config_with_tezos_runtime(&mut host, bk.base_mut());
        let mut config = dummy_configuration();

        // Create a Tezos reveal operation wrapped as TezosDelayed for EVM chain
        let reveal = make_reveal_operation(1, 1, 500, 0, bootstrap);
        let tx_hash = reveal.hash().unwrap().into();
        let tezos_tx = Transaction {
            tx_hash,
            content: TransactionContent::TezosDelayed(reveal),
        };

        store_blueprints(bk.base_mut(), vec![blueprint(vec![tezos_tx])]);
        store_block_fees(bk.evm_world_state_mut(), &dummy_block_fees()).unwrap();

        // Produce the block
        produce(&mut host, bk, &chain_config, &mut config, None, None)
            .expect("The block production should have succeeded.");
        let bk = load_keyspaces(&mut host).unwrap();
        let computation = produce(&mut host, bk, &chain_config, &mut config, None, None)
            .expect("The block production should have succeeded.");
        assert_eq!(ComputationResult::Finished, computation);

        // Verify that a TezBlock was stored (under /tez/world_state)
        let bk = load_keyspaces(&mut host).unwrap();
        let tez_block_number = block_storage::read_current_number(bk.tez_world_state())
            .expect("TezBlock number should be readable");
        // Block number is 0 for the first block (same as EVM block numbering)
        assert_eq!(U256::from(0), tez_block_number);

        let tez_block_hash = block_storage::read_current_hash(bk.tez_world_state())
            .expect("TezBlock hash should be readable");
        // The hash should not be zero (it's computed from the block content)
        assert_ne!(H256::zero(), tez_block_hash);
    }

    #[test]
    fn test_tezblocks_are_chained() {
        use tezos_execution::account_storage::TezosAccountInfo;

        let mut host = MockKernelHost::default();
        let bootstrap = bootstrap1();

        // The accounts are set up through `rk`, which is dropped before `bk`
        // loads the world states again.
        {
            let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();

            // Store bootstrap2 in the tezlink context to ensure the
            // Tezlink context is not empty and can thus be backed up
            context::implicit_from_public_key_hash(&bootstrap2().pkh)
                .expect("Account interface should be correct")
                .allocate(rk.tez_accounts_mut())
                .expect("Contract initialization should have succeed");

            let account_info = TezosAccountInfo {
                balance: Mutez::try_from(100u64).unwrap(),
                nonce: 0,
                pub_key: None,
            };
            set_tezos_account_info(rk.tez_accounts_mut(), &bootstrap.pkh, account_info)
                .expect("Should have set account info");
        }

        let mut base = load_base(&mut host).unwrap();
        let chain_config = dummy_tezosx_config_with_tezos_runtime(&mut host, &mut base);
        let mut config = dummy_configuration();

        // Block 0: reveal operation
        let reveal = make_reveal_operation(1, 1, 500, 0, bootstrap.clone());
        let tx_hash = reveal.hash().unwrap().into();
        let tezos_tx = Transaction {
            tx_hash,
            content: TransactionContent::TezosDelayed(reveal),
        };

        store_blueprints(&mut base, vec![blueprint(vec![tezos_tx])]);
        drop(base);

        let mut bk = load_keyspaces(&mut host).unwrap();
        store_block_fees(bk.evm_world_state_mut(), &dummy_block_fees()).unwrap();
        produce(&mut host, bk, &chain_config, &mut config, None, None)
            .expect("The block production should have succeeded.");
        let bk = load_keyspaces(&mut host).unwrap();
        let computation = produce(&mut host, bk, &chain_config, &mut config, None, None)
            .expect("The block production should have succeeded.");
        assert_eq!(ComputationResult::Finished, computation);

        // Record block 0 hash
        let block_0_hash = {
            let rk = RuntimeKeyspaces::init(&mut host).unwrap();
            block_storage::read_current_hash(rk.tez_world_state())
        }
        .expect("TezBlock 0 hash should be readable");
        assert_ne!(H256::zero(), block_0_hash);

        // Block 1: transfer operation
        let bootstrap2 = bootstrap2();
        let transfer = make_transaction_operation(
            1,
            2,
            3000,
            0,
            bootstrap,
            10_u64.into(),
            Contract::Implicit(bootstrap2.pkh),
            Parameters::default(),
        );
        let tx_hash = transfer.hash().unwrap().into();
        let tezos_tx = Transaction {
            tx_hash,
            content: TransactionContent::TezosDelayed(transfer),
        };

        let mut base = load_base(&mut host).unwrap();
        store_inbox_blueprint_by_number(
            &mut base,
            blueprint(vec![tezos_tx]),
            U256::from(1),
        )
        .expect("Should have stored blueprint");
        drop(base);

        let bk = load_keyspaces(&mut host).unwrap();
        produce(&mut host, bk, &chain_config, &mut config, None, None)
            .expect("The block production should have succeeded.");
        let bk = load_keyspaces(&mut host).unwrap();
        let computation = produce(&mut host, bk, &chain_config, &mut config, None, None)
            .expect("The block production should have succeeded.");
        assert_eq!(ComputationResult::Finished, computation);

        // Block 1 hash should be different from block 0
        let block_1_hash = {
            let rk = RuntimeKeyspaces::init(&mut host).unwrap();
            block_storage::read_current_hash(rk.tez_world_state())
        }
        .expect("TezBlock 1 hash should be readable");
        assert_ne!(block_0_hash, block_1_hash);

        // Read block 1 from storage and check its previous_hash equals block 0's hash
        let block_bytes = {
            let rk = RuntimeKeyspaces::init(&mut host).unwrap();
            read_tez_current_block(rk.tez_world_state())
        }
        .expect("Should read block bytes");
        let rlp = rlp::Rlp::new(&block_bytes);
        // TezBlock RLP layout: [version, hash, number, previous_hash, timestamp, operations]
        let previous_hash: H256 = rlp
            .at(3)
            .expect("Should decode previous_hash element")
            .as_val()
            .expect("Should decode previous_hash");
        assert_eq!(
            block_0_hash, previous_hash,
            "Block 1's previous_hash should be block 0's hash"
        );
    }

    /// Makes sure that a failure of `init_address_registry` at activation
    /// fails the block before its promotion. The Tezos genesis block, the
    /// sunrise level and the alias implementation do not reach the live
    /// storage.
    #[test]
    fn failed_activation_write_commits_nothing() {
        let mut host = MockKernelHost::default();
        // A counter already in place makes `init_address_registry` fail.
        let registry_counter =
            RefPath::assert_from(b"/tez/tez_accounts/address_registry/counter");
        host.store_write_all(&registry_counter, &[1]).unwrap();
        let mut bk = load_keyspaces(&mut host).unwrap();
        let chain_config =
            dummy_tezosx_config_with_tezos_runtime(&mut host, bk.base_mut());
        let mut config = dummy_configuration();
        store_blueprints(bk.base_mut(), vec![blueprint(vec![])]);
        store_block_fees(bk.evm_world_state_mut(), &dummy_block_fees()).unwrap();

        let produced = produce(&mut host, bk, &chain_config, &mut config, None, None);

        assert!(produced.is_err());
        {
            let rk = RuntimeKeyspaces::init(&mut host).unwrap();
            assert!(crate::storage::read_michelson_runtime_sunrise_level(
                rk.tez_world_state()
            )
            .is_none());
            assert!(block_storage::read_current_number(rk.tez_world_state()).is_none());
        }
        let alias_implementation = RefPath::assert_from(
            b"/tez/tez_accounts/tezosx/__system__/alias_implementation",
        );
        assert!(host.store_has(&alias_implementation).unwrap().is_none());
    }

    /// Build a blueprint carrying Tezos operations wrapped as
    /// [`TransactionContent::TezosDelayed`] with an explicit timestamp.
    /// Mirrors the production path taken by delayed Tezos operations on
    /// the EVM chain config (see `apply.rs`), while letting a test pin the
    /// block timestamp observed by `NOW`.
    fn tezos_blueprint(operations: Vec<Operation>, timestamp: Timestamp) -> Blueprint {
        let transactions = operations
            .into_iter()
            .map(|op| {
                let tx_hash = op.hash().unwrap().into();
                Transaction {
                    tx_hash,
                    content: TransactionContent::TezosDelayed(op),
                }
            })
            .map(TezosXTransaction::from)
            .collect();
        Blueprint {
            transactions,
            timestamp,
        }
    }

    /// Ports the standalone `test_produce_tezlink_block_with_reveal_operation`
    /// to the TezosX (embedded Michelson runtime) path: a manager must go
    /// from `NotRevealed` to `Revealed` after a reveal operation is applied
    /// through the `produce` / `TezosDelayed` pipeline. Implicit-account
    /// state in TezosX lives in the RLP `/info` blob, so the manager is read
    /// back via `get_tezos_account_info`.
    #[test]
    fn test_tezosx_michelson_reveal_sets_manager() {
        use tezos_execution::account_storage::TezosAccountInfo;

        let mut host = MockKernelHost::default();
        let bootstrap = bootstrap1();
        let pkh = bootstrap.pkh.clone();
        let expected_pk = bootstrap.pk.clone();

        // The accounts are set up through `rk`, which is dropped before `bk`
        // loads the world states again.
        {
            let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();

            // Seed bootstrap1 in the TezosX storage with a small balance and no
            // revealed public key.
            set_tezos_account_info(
                rk.tez_accounts_mut(),
                &pkh,
                TezosAccountInfo {
                    balance: Mutez::try_from(10000u64).unwrap(),
                    nonce: 0,
                    pub_key: None,
                },
            )
            .expect("Should have set bootstrap1 account info");

            // Before the reveal, the manager is not revealed.
            let info_before = get_tezos_account_info(rk.tez_accounts(), &pkh)
                .expect("account info read should succeed")
                .expect("bootstrap1 should be allocated");
            assert_eq!(
                info_before.pub_key, None,
                "manager must be unrevealed before the reveal operation"
            );
        }

        let mut bk = load_keyspaces(&mut host).unwrap();
        // Disable DA fees so the low-fee reveal operation is not rejected.
        storage::store_da_fee(bk.evm_world_state_mut(), &U256::zero()).unwrap();
        let chain_config =
            { dummy_tezosx_config_with_tezos_runtime(&mut host, bk.base_mut()) };
        let mut config = dummy_configuration();

        let reveal = make_reveal_operation(1000, 1, 500, 0, bootstrap);
        store_blueprints(
            bk.base_mut(),
            vec![tezos_blueprint(vec![reveal], Timestamp::from(0i64))],
        );
        store_block_fees(bk.evm_world_state_mut(), &dummy_block_fees()).unwrap();

        produce(&mut host, bk, &chain_config, &mut config, None, None)
            .expect("The block production should have succeeded.");
        let bk = load_keyspaces(&mut host).unwrap();
        let computation = produce(&mut host, bk, &chain_config, &mut config, None, None)
            .expect("The block production should have succeeded.");
        assert_eq!(ComputationResult::Finished, computation);

        // After the reveal, the manager is the bootstrap's public key.
        let rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let info_after = get_tezos_account_info(rk.tez_accounts(), &pkh)
            .expect("account info read should succeed")
            .expect("bootstrap1 should still be allocated");
        assert_eq!(
            info_after.pub_key,
            Some(expected_pk),
            "manager must be revealed to bootstrap1's public key after the reveal"
        );
    }

    /// Ports the standalone `test_produce_tezlink_block_with_reveal_and_transfer`
    /// to the TezosX path: bootstrap1 reveals its manager and transfers 35
    /// mutez to a fresh bootstrap2. Asserts the exact post-execution balances
    /// of both implicit accounts (read from the TezosX `/info` blob) and that
    /// the manager is revealed.
    #[test]
    fn test_tezosx_michelson_reveal_and_transfer_balances() {
        use tezos_execution::account_storage::TezosAccountInfo;

        let mut host = MockKernelHost::default();

        let bootstrap1 = bootstrap1();
        let src_pkh = bootstrap1.pkh.clone();
        let expected_pk = bootstrap1.pk.clone();

        let bootstrap2 = bootstrap2();
        let dst_pkh = bootstrap2.pkh.clone();

        // Seed bootstrap1 with enough mutez to cover both fees and the
        // transfer. With DA fees disabled and the destination already
        // present in the TezosX storage, there is no slot burn:
        // bootstrap1 pays 1000 (reveal fee) + 1000 (transfer fee) + 35 (transfer).
        let initial_balance = 10000_u64;

        // The accounts are set up through `rk`, which is dropped before `bk`
        // loads the world states again.
        {
            let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();

            set_tezos_account_info(
                rk.tez_accounts_mut(),
                &src_pkh,
                TezosAccountInfo {
                    balance: Mutez::try_from(initial_balance).unwrap(),
                    nonce: 0,
                    pub_key: None,
                },
            )
            .expect("Should have set bootstrap1 account info");

            // bootstrap2 starts with a zero balance.
            set_tezos_account_info(
                rk.tez_accounts_mut(),
                &dst_pkh,
                TezosAccountInfo {
                    balance: Mutez::ZERO,
                    nonce: 0,
                    pub_key: None,
                },
            )
            .expect("Should have set bootstrap2 account info");

            // bootstrap1 is not revealed yet.
            let info_before = get_tezos_account_info(rk.tez_accounts(), &src_pkh)
                .expect("account info read should succeed")
                .expect("bootstrap1 should be allocated");
            assert_eq!(info_before.pub_key, None);
        }

        let mut bk = load_keyspaces(&mut host).unwrap();
        // Disable DA fees so the low-fee operations are not rejected.
        storage::store_da_fee(bk.evm_world_state_mut(), &U256::zero()).unwrap();
        let chain_config =
            dummy_tezosx_config_with_tezos_runtime(&mut host, bk.base_mut());
        let mut config = dummy_configuration();

        let reveal_fee = 1000_u64;
        let transfer_fee = 1000_u64;
        let transfer_amount = 35_u64;

        let reveal = make_reveal_operation(reveal_fee, 1, 500, 0, bootstrap1.clone());
        let transfer = make_transaction_operation(
            transfer_fee,
            2,
            3000,
            0,
            bootstrap1,
            transfer_amount.into(),
            Contract::Implicit(dst_pkh.clone()),
            Parameters::default(),
        );

        store_blueprints(
            bk.base_mut(),
            vec![tezos_blueprint(
                vec![reveal, transfer],
                Timestamp::from(0i64),
            )],
        );
        store_block_fees(bk.evm_world_state_mut(), &dummy_block_fees()).unwrap();

        produce(&mut host, bk, &chain_config, &mut config, None, None)
            .expect("The block production should have succeeded.");
        let bk = load_keyspaces(&mut host).unwrap();
        let computation = produce(&mut host, bk, &chain_config, &mut config, None, None)
            .expect("The block production should have succeeded.");
        assert_eq!(ComputationResult::Finished, computation);

        // bootstrap1 should be revealed.
        let rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let src_info = get_tezos_account_info(rk.tez_accounts(), &src_pkh)
            .expect("account info read should succeed")
            .expect("bootstrap1 should be allocated");
        assert_eq!(
            src_info.pub_key,
            Some(expected_pk),
            "bootstrap1 manager must be revealed after the reveal operation"
        );

        // bootstrap1 paid reveal fee + transfer fee + transfer amount.
        let expected_src_balance =
            initial_balance - reveal_fee - transfer_fee - transfer_amount;
        assert_eq!(
            src_info.balance,
            Mutez::try_from(expected_src_balance).unwrap(),
            "bootstrap1 balance must reflect fees and the transferred amount"
        );

        // bootstrap2 received exactly the transferred amount.
        let dst_info = get_tezos_account_info(rk.tez_accounts(), &dst_pkh)
            .expect("account info read should succeed")
            .expect("bootstrap2 should be allocated");
        assert_eq!(
            dst_info.balance,
            Mutez::try_from(transfer_amount).unwrap(),
            "bootstrap2 balance must equal the transferred amount"
        );
    }

    /// A delayed operation whose gas limits overflow `u64` when summed is
    /// dropped, and the next operations of the blueprint are applied.
    #[test]
    fn test_tezosx_delayed_op_gas_limit_sum_overflow_dropped() {
        use tezos_execution::account_storage::TezosAccountInfo;

        let mut host = MockKernelHost::default();

        let bootstrap1 = bootstrap1();
        let src_pkh = bootstrap1.pkh.clone();
        let bootstrap2 = bootstrap2();
        let dst_pkh = bootstrap2.pkh.clone();

        // The accounts are set up through `rk`, which is dropped before `bk`
        // loads the world states again.
        {
            let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();

            context::implicit_from_public_key_hash(&dst_pkh)
                .expect("Account interface should be correct")
                .allocate(rk.tez_accounts_mut())
                .expect("Contract initialization should have succeeded");

            set_tezos_account_info(
                rk.tez_accounts_mut(),
                &src_pkh,
                TezosAccountInfo {
                    balance: Mutez::try_from(10000_u64).unwrap(),
                    nonce: 0,
                    pub_key: None,
                },
            )
            .expect("Should have set bootstrap1 account info");
            set_tezos_account_info(
                rk.tez_accounts_mut(),
                &dst_pkh,
                TezosAccountInfo {
                    balance: Mutez::ZERO,
                    nonce: 0,
                    pub_key: None,
                },
            )
            .expect("Should have set bootstrap2 account info");
        }

        let mut bk = load_keyspaces(&mut host).unwrap();
        storage::store_da_fee(bk.evm_world_state_mut(), &U256::zero()).unwrap();
        let chain_config =
            dummy_tezosx_config_with_tezos_runtime(&mut host, bk.base_mut());
        let mut config = dummy_configuration();

        let transfer = |amount: u64| {
            OperationContent::Transfer(TransferContent {
                amount: amount.into(),
                destination: Contract::Implicit(dst_pkh.clone()),
                parameters: Parameters::default(),
            })
        };
        // Two contents of 2^63 gas each: each limit fits in u64, their sum
        // does not.
        let overflowing = make_operation(
            1000,
            1,
            1 << 63,
            0,
            bootstrap1.clone(),
            vec![transfer(1000), transfer(1000)],
        );
        let reveal = make_reveal_operation(1000, 1, 500, 0, bootstrap1.clone());
        let transfer_amount = 35_u64;
        let valid = make_operation(
            1000,
            2,
            3000,
            0,
            bootstrap1.clone(),
            vec![transfer(transfer_amount)],
        );

        store_blueprints(
            bk.base_mut(),
            vec![tezos_blueprint(
                vec![overflowing, reveal, valid],
                Timestamp::from(0i64),
            )],
        );
        store_block_fees(bk.evm_world_state_mut(), &dummy_block_fees()).unwrap();

        produce(&mut host, bk, &chain_config, &mut config, None, None)
            .expect("The block production should have succeeded.");
        let bk = load_keyspaces(&mut host).unwrap();
        let computation = produce(&mut host, bk, &chain_config, &mut config, None, None)
            .expect("The block production should have succeeded.");
        assert_eq!(ComputationResult::Finished, computation);

        // Only the valid transfer was applied.
        let rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let dst_info = get_tezos_account_info(rk.tez_accounts(), &dst_pkh)
            .expect("account info read should succeed")
            .expect("bootstrap2 should be allocated");
        assert_eq!(
            dst_info.balance,
            Mutez::try_from(transfer_amount).unwrap(),
            "bootstrap2 balance must equal the valid transfer's amount"
        );
    }

    /// Regression (L2-1748): delayed native operations are branch-checked only
    /// at delayed-inbox entry, not at inclusion. A transfer whose branch is a
    /// foreign hash (not a recent block of this instance) that reaches inclusion
    /// via the delayed inbox is still applied, so a branch aging out of the
    /// window cannot drop a force-included operation. The entry check itself is
    /// covered by `delayed_inbox::tests::test_delayed_inbox_tezos_dropped_on_stale_branch`.
    #[test]
    fn test_tezosx_delayed_op_foreign_branch_applied_at_inclusion() {
        use tezos_execution::account_storage::TezosAccountInfo;

        let mut host = MockKernelHost::default();

        let bootstrap1 = bootstrap1();
        let src_pkh = bootstrap1.pkh.clone();
        let bootstrap2 = bootstrap2();
        let dst_pkh = bootstrap2.pkh.clone();

        // The accounts are set up through `rk`, which is dropped before `bk`
        // loads the world states again.
        {
            let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
            context::implicit_from_public_key_hash(&dst_pkh)
                .expect("Account interface should be correct")
                .allocate(rk.tez_accounts_mut())
                .expect("Contract initialization should have succeeded");

            let initial_balance = 10000_u64;
            set_tezos_account_info(
                rk.tez_accounts_mut(),
                &src_pkh,
                TezosAccountInfo {
                    balance: Mutez::try_from(initial_balance).unwrap(),
                    nonce: 0,
                    pub_key: None,
                },
            )
            .expect("Should have set bootstrap1 account info");
            set_tezos_account_info(
                rk.tez_accounts_mut(),
                &dst_pkh,
                TezosAccountInfo {
                    balance: Mutez::ZERO,
                    nonce: 0,
                    pub_key: None,
                },
            )
            .expect("Should have set bootstrap2 account info");
        }

        let mut bk = load_keyspaces(&mut host).unwrap();
        storage::store_da_fee(bk.evm_world_state_mut(), &U256::zero()).unwrap();
        let chain_config =
            dummy_tezosx_config_with_tezos_runtime(&mut host, bk.base_mut());
        let mut config = dummy_configuration();

        let transfer_amount = 35_u64;
        let reveal = make_reveal_operation(1000, 1, 500, 0, bootstrap1.clone());
        let mut transfer = make_transaction_operation(
            1000,
            2,
            3000,
            0,
            bootstrap1.clone(),
            transfer_amount.into(),
            Contract::Implicit(dst_pkh.clone()),
            Parameters::default(),
        );
        // Re-branch the transfer on a foreign hash (not genesis, not a block of
        // this instance) and re-sign, so only its branch is stale.
        let foreign_branch = tezos_crypto_rs::hash::BlockHash::from([0x11u8; 32]);
        transfer.signature =
            sign_operation(&bootstrap1.sk, &foreign_branch, &transfer.content).unwrap();
        transfer.branch = foreign_branch;

        store_blueprints(
            bk.base_mut(),
            vec![tezos_blueprint(
                vec![reveal, transfer],
                Timestamp::from(0i64),
            )],
        );
        store_block_fees(bk.evm_world_state_mut(), &dummy_block_fees()).unwrap();

        produce(&mut host, bk, &chain_config, &mut config, None, None)
            .expect("The block production should have succeeded.");
        let bk = load_keyspaces(&mut host).unwrap();
        let computation = produce(&mut host, bk, &chain_config, &mut config, None, None)
            .expect("The block production should have succeeded.");
        assert_eq!(ComputationResult::Finished, computation);

        // The foreign-branch transfer was force-included and applied.
        let rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let dst_info = get_tezos_account_info(rk.tez_accounts(), &dst_pkh)
            .expect("account info read should succeed")
            .expect("bootstrap2 should be allocated");
        assert_eq!(
            dst_info.balance,
            Mutez::try_from(transfer_amount).unwrap(),
            "delayed foreign-branch transfer must be applied at inclusion"
        );
    }

    /// Ports the standalone `test_tezlink_level_now_chain_id_instructions` to
    /// the TezosX path: originate a Michelson contract whose code records the
    /// chain id, level and timestamp at the time of a call, then call it and
    /// assert the resulting contract storage. Originated (KT1) contracts share
    /// the unified `/tez/tez_accounts/contracts/` path in both modes, so the
    /// storage is read back through `context::originated_from_contract`.
    /// The chain id the contract observes is the `michelson_runtime_chain_id`
    /// (1u32 LE = 0x01000000).
    #[test]
    fn test_tezosx_michelson_chain_id_now_level() {
        use mir::gas::Gas;
        use tezos_execution::account_storage::TezosAccountInfo;

        let mut host = MockKernelHost::default();
        let bootstrap1 = bootstrap1();
        let src_pkh = bootstrap1.pkh.clone();

        // The accounts are set up through `rk`, which is dropped before `bk`
        // loads the world states again.
        {
            let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();

            // Seed bootstrap1 with mutez and a revealed manager so it can
            // originate and call without a separate reveal operation.
            set_tezos_account_info(
                rk.tez_accounts_mut(),
                &src_pkh,
                TezosAccountInfo {
                    balance: Mutez::try_from(500_000u64).unwrap(),
                    nonce: 0,
                    pub_key: Some(bootstrap1.pk.clone()),
                },
            )
            .expect("Should have set bootstrap1 account info");
        }

        let mut bk = load_keyspaces(&mut host).unwrap();
        // Disable DA fees so the test operations are not rejected.
        storage::store_da_fee(bk.evm_world_state_mut(), &U256::zero()).unwrap();
        let chain_config =
            dummy_tezosx_config_with_tezos_runtime(&mut host, bk.base_mut());
        let mut config = dummy_configuration();

        // A contract storing the chain id, the level and the timestamp of the
        // last call.
        let parser = mir::parser::Parser::new();
        let code = parser
            .parse_top_level(
                "
                   parameter unit;
                   storage (pair nat timestamp chain_id);
                   code { DROP; CHAIN_ID; NOW; LEVEL; PAIR 3; NIL operation; PAIR }
            ",
            )
            .expect("Should have succeeded to parse the script")
            .encode(&mut Gas::default())
            .unwrap()
            .unwrap();
        let storage = parser
            .parse("Pair 0 0 0x00000000")
            .expect("Should have succeeded to parse the storage")
            .encode(&mut Gas::default())
            .unwrap()
            .unwrap();

        let origination = make_origination_operation(
            1000,
            1,
            5000,
            500,
            bootstrap1.clone(),
            35_u64.into(),
            code,
            storage,
        );

        // Address generated by the origination (index 0, L1-canonical)
        let generated_contract = Contract::Originated(
            mir::interpreter::compute_contract_address(&origination.hash().unwrap(), 0),
        );

        let call = make_transaction_operation(
            1000,
            2,
            2000,
            300,
            bootstrap1,
            0.into(),
            generated_contract.clone(),
            Parameters::default(),
        );

        let timestamp_of_call = 10i64;
        store_blueprints(
            bk.base_mut(),
            vec![
                tezos_blueprint(vec![origination], Timestamp::from(0i64)),
                tezos_blueprint(vec![call], Timestamp::from(timestamp_of_call)),
            ],
        );
        store_block_fees(bk.evm_world_state_mut(), &dummy_block_fees()).unwrap();

        // Block 0 (origination), block 1 (call), then drain.
        produce(&mut host, bk, &chain_config, &mut config, None, None)
            .expect("The block production should have succeeded.");
        let bk = load_keyspaces(&mut host).unwrap();
        produce(&mut host, bk, &chain_config, &mut config, None, None)
            .expect("The block production should have succeeded.");
        let bk = load_keyspaces(&mut host).unwrap();
        let computation = produce(&mut host, bk, &chain_config, &mut config, None, None)
            .expect("The block production should have succeeded.");
        assert_eq!(ComputationResult::Finished, computation);

        let expected_level = 1;
        let rk = RuntimeKeyspaces::init(&mut host).unwrap();
        assert_eq!(
            U256::from(expected_level),
            read_current_number(rk.common_world_state()).unwrap()
        );
        drop(rk);
        let expected_timestamp = timestamp_of_call;
        // The chain id observed by the contract is the michelson runtime
        // chain id, set to 1u32 little-endian by
        // `dummy_tezosx_config_with_tezos_runtime`.
        let expected_chain_id = "0x01000000";
        let expected_storage = format!(
            "Pair {expected_level} (Pair {expected_timestamp} {expected_chain_id})"
        );

        let rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let stored = context::originated_from_contract(&generated_contract)
            .expect("originated account interface should be correct")
            .storage(rk.tez_accounts())
            .expect("contract storage should be readable");

        assert_eq!(
            parser.parse(&expected_storage).unwrap(),
            mir::ast::Micheline::decode_raw(&parser.arena, &stored, &mut Gas::default(),)
                .unwrap()
                .unwrap(),
            "contract storage must hold the call's (level, timestamp, chain_id)"
        )
    }

    /// L2-1727: a delayed-inbox Tezos operation is subject to L1's per-block
    /// internal-operation cap *cumulatively*. Delayed handling now lives in
    /// [`TezosXChainConfig::apply_transaction`] (chains.rs), which derives the
    /// block's prior internal-op count from
    /// [`BlockInProgress::cumulative_tezos_operation_receipts`] and threads it
    /// into the Michelson `BlockCtx`, so a sub-operation crossing the cap fails
    /// the delayed op *in isolation* (backtracked) instead of being applied.
    ///
    /// Fail-on-revert guard: with the base forced back to 0 the call below
    /// stays `Applied` even when seeded at 65_535, so this test goes red.
    /// A Michelson operation calling the gateway's `%materialize_alias`, with
    /// the real runtimes: the alias is created, its origination lands in the
    /// operation's receipt, the operation pays for its storage, and no
    /// snapshot of the accounts is left behind.
    #[test]
    fn materialize_alias_from_a_michelson_operation() {
        use crate::apply::RuntimeExecutionInfo;
        use crate::block_in_progress::BlockInProgress;
        use mir::gas::Gas;
        use revm_etherlink::storage::world_state_handler::AccountInfo;
        use tezos_crypto_rs::hash::ContractKt1Hash;
        use tezos_execution::account_storage::TezosAccountInfo;
        use tezos_tezlink::operation_result::{
            Balance, BalanceUpdate, ContentResult, InternalOperationSum,
            OperationDataAndMetadata, OperationResultSum, TransferTarget, UpdateOrigin,
        };
        use tezosx_interfaces::{AliasInfo, Origin, Registry, RuntimeId};

        let mut host = MockKernelHost::default();
        let mut bk = load_keyspaces(&mut host).unwrap();
        storage::store_da_fee(bk.evm_world_state_mut(), &U256::zero()).unwrap();
        store_block_fees(bk.evm_world_state_mut(), &dummy_block_fees()).unwrap();
        let chain_config =
            dummy_tezosx_config_with_tezos_runtime(&mut host, bk.base_mut());
        let base_ks = bk.into_base();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        context::implicit_from_public_key_hash(&bootstrap2().pkh)
            .unwrap()
            .allocate(rk.tez_accounts_mut())
            .unwrap();

        let bootstrap = bootstrap1();
        set_tezos_account_info(
            rk.tez_accounts_mut(),
            &bootstrap.pkh,
            TezosAccountInfo {
                balance: Mutez::try_from(500_000u64).unwrap(),
                nonce: 0,
                pub_key: Some(bootstrap.pk.clone()),
            },
        )
        .unwrap();
        // An EVM account provably native: it has sent a transaction.
        let native = "0x7e5f4552091a69125d5dfcb7b8c2659029395bdf";
        let mut account = StorageAccount::from_address(&h160_to_alloy(
            &address_from_str(&native[2..]).unwrap(),
        ))
        .unwrap();
        account
            .set_info(
                rk.eth_accounts_mut(),
                AccountInfo {
                    nonce: 1,
                    ..AccountInfo::default()
                },
            )
            .unwrap();

        let parser = mir::parser::Parser::new();
        let parameter = parser
            .parse(&format!(r#"Pair "ethereum" (Pair "{native}" None)"#))
            .unwrap()
            .encode(&mut Gas::default())
            .unwrap()
            .unwrap();
        let call = make_transaction_operation(
            1,
            1,
            10_000,
            1_000,
            bootstrap.clone(),
            0.into(),
            Contract::Originated(
                ContractKt1Hash::from_base58_check(
                    "KT18oDJJKXMKhfE1bSuAPGp92pYcwVDiqsPw",
                )
                .unwrap(),
            ),
            Parameters {
                entrypoint: mir::ast::Entrypoint::try_from("materialize_alias").unwrap(),
                value: parameter,
            },
        );
        let transaction = TezosXTransaction::Ethereum(Box::new(Transaction {
            tx_hash: call.hash().unwrap().into(),
            content: TransactionContent::TezosDelayed(call),
        }));

        drop(rk);
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let block_constants = first_block(&mut rk, &base_ks);
        let block_in_progress = BlockInProgress::new(
            block_constants.evm_runtime_block_constants.number,
            VecDeque::new(),
            U256::from(MINIMUM_BASE_FEE_PER_GAS),
        );
        let registry = RegistryImpl::default();
        let result = in_block(&mut rk, |scope| {
            chain_config.apply_transaction(
                &block_in_progress,
                scope,
                &registry,
                &block_constants,
                transaction,
                0,
                None,
                None,
                false,
                true,
                false,
            )
        })
        .expect("apply_transaction must not raise a kernel error");
        let ExecutionResult::Valid(RuntimeExecutionInfo::Tezos(info)) = result else {
            panic!("the operation must be valid");
        };
        let OperationDataAndMetadata::OperationWithMetadata(batch) =
            info.op.op_and_receipt;
        let OperationResultSum::Transfer(transfer) = &batch.operations[0].receipt else {
            panic!("expected a transfer receipt");
        };
        // The origination of the alias, then the event announcing it.
        let [InternalOperationSum::Origination(origination), InternalOperationSum::Event(event)] =
            transfer.internal_operation_results.as_slice()
        else {
            panic!(
                "expected the alias origination then the event, got {:?}",
                transfer.internal_operation_results
            );
        };
        let alias = registry
            .compute_alias(&AliasInfo {
                runtime: RuntimeId::Tezos,
                native_address: native.to_string(),
            })
            .unwrap();
        let kt1 = ContractKt1Hash::from_base58_check(&alias).unwrap();
        let ContentResult::Applied(originated) = &origination.result else {
            panic!("the alias origination must be applied");
        };
        assert_eq!(
            originated
                .originated_contracts
                .iter()
                .map(|originated| originated.contract.clone())
                .collect::<Vec<_>>(),
            vec![kt1.clone()]
        );
        assert_eq!(
            event.content.tag.as_ref().map(|tag| tag.to_string()),
            Some("alias_materialized".to_string())
        );

        // The alias is classified as the alias of the EVM account.
        assert_eq!(
            tezos_execution::account_storage::TezosOriginatedAccount::from_kt1(&kt1)
                .unwrap()
                .origin(rk.tez_accounts())
                .unwrap(),
            Some(Origin::Alias(AliasInfo {
                runtime: RuntimeId::Ethereum,
                native_address: native.to_string(),
            }))
        );

        // The operation pays for the storage of the alias.
        let storage_cost: i64 =
            tezos_execution::storage_fees::compute_internal_op_storage_fees(
                &transfer.internal_operation_results[0],
            )
            .unwrap()
            .into();
        assert!(storage_cost > 0);
        let ContentResult::Applied(TransferTarget::ToContract(success)) =
            &transfer.result
        else {
            panic!("the operation must be applied, got {:?}", transfer.result);
        };
        assert_eq!(
            success.balance_updates,
            vec![
                BalanceUpdate {
                    balance: Balance::Account(Contract::Implicit(bootstrap.pkh.clone())),
                    changes: -storage_cost,
                    update_origin: UpdateOrigin::BlockApplication,
                },
                BalanceUpdate {
                    balance: Balance::StorageFees,
                    changes: storage_cost,
                    update_origin: UpdateOrigin::BlockApplication,
                },
            ]
        );
        // 1 mutez of fees, and the storage.
        assert_eq!(
            get_tezos_account_info(rk.tez_accounts(), &bootstrap.pkh)
                .unwrap()
                .map(|info| info.balance),
            Some(Mutez::try_from(500_000 - 1 - storage_cost).unwrap())
        );

        // No backup of the accounts is left behind, in the safe copy or once
        // promoted.
        for backups in [&b"/tmp/__savepoint"[..], &b"/__savepoint"[..]] {
            let backups = tezos_smart_rollup_host::path::RefPath::assert_from(backups);
            assert_eq!(rk.host().store_has(&backups).unwrap(), None);
        }
    }

    #[test]
    fn delayed_internal_op_cap_is_cumulative() {
        use crate::apply::tests::dummy_crac_receipt;
        use crate::apply::RuntimeExecutionInfo;
        use crate::block_in_progress::BlockInProgress;
        use mir::gas::Gas;
        use mir::interpreter::{compute_contract_address, MAX_INTERNAL_OPERATIONS};
        use tezos_execution::account_storage::TezosAccountInfo;
        use tezos_tezlink::block::OperationsWithReceipts;
        use tezos_tezlink::operation_result::{
            ContentResult, OperationDataAndMetadata, OperationResult, OperationResultSum,
        };

        // Apply, via the real delayed-inbox dispatch
        // ([`TezosXChainConfig::apply_transaction`]), a call to a contract that
        // EMITs exactly one internal operation, with the block's prior
        // internal-op count seeded to `base`. Returns whether the top-level
        // operation was `Applied`.
        let contract = tezos_protocol::contract::Contract::Originated(
            ContractKt1Hash::from_base58_check("KT18amZmM5W7qDWVt2pH6uj7sCEd3kbzLrHT")
                .unwrap(),
        );

        let run = |base: u128| {
            let mut host = MockKernelHost::default();
            let bootstrap = bootstrap1();

            // The accounts are set up through `rk`, which is dropped before `bk`
            // loads the world states again.
            {
                let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();

                set_tezos_account_info(
                    rk.tez_accounts_mut(),
                    &bootstrap.pkh,
                    TezosAccountInfo {
                        balance: Mutez::try_from(500_000u64).unwrap(),
                        nonce: 0,
                        pub_key: Some(bootstrap.pk.clone()),
                    },
                )
                .unwrap();
            }

            let mut bk = load_keyspaces(&mut host).unwrap();
            storage::store_da_fee(bk.evm_world_state_mut(), &U256::zero()).unwrap();
            store_block_fees(bk.evm_world_state_mut(), &dummy_block_fees()).unwrap();
            let chain_config =
                dummy_tezosx_config_with_tezos_runtime(&mut host, bk.base_mut());
            let mut config = dummy_configuration();

            // A contract that emits exactly one internal Event operation.
            let parser = mir::parser::Parser::new();
            let code = parser
                .parse_top_level(
                    "parameter unit; storage unit;
                     code { CDR; PUSH string \"ping\"; EMIT %ping string;
                            NIL operation; SWAP; CONS; PAIR }",
                )
                .unwrap()
                .encode(&mut Gas::default())
                .unwrap()
                .unwrap();
            let storage = parser
                .parse("Unit")
                .unwrap()
                .encode(&mut Gas::default())
                .unwrap()
                .unwrap();

            // Originate the contract (block 0) through the production pipeline.
            // The origination is fee-checked by [produce], so it must cover the
            // execution fees a Tezos operation now pays.
            let origination = make_origination_operation(
                1000,
                1,
                5000,
                500,
                bootstrap.clone(),
                0_u64.into(),
                code,
                storage,
            );
            let emitter = Contract::Originated(compute_contract_address(
                &origination.hash().unwrap(),
                0,
            ));
            store_blueprints(
                bk.base_mut(),
                vec![tezos_blueprint(vec![origination], Timestamp::from(0i64))],
            );
            produce(&mut host, bk, &chain_config, &mut config, None, None)
                .expect("origination block must be produced");

            // Build the delayed call to the emitter (counter 2: after the
            // origination at counter 1).
            let call = make_transaction_operation(
                1,
                2,
                5000,
                300,
                bootstrap,
                0.into(),
                emitter,
                Parameters::default(),
            );
            let transaction = TezosXTransaction::Ethereum(Box::new(Transaction {
                tx_hash: call.hash().unwrap().into(),
                content: TransactionContent::TezosDelayed(call),
            }));

            let base_ks = load_base(&mut host).unwrap();
            let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
            let block_constants = first_block(&mut rk, &base_ks);

            // Seed the block's prior internal-op count to `base`: a single
            // synthetic applied operation carrying `base` internal results is
            // exactly what [`apply::count_internal_operations`] tallies when
            // the delayed dispatch derives the cumulative base.
            let mut block_in_progress = BlockInProgress::new(
                block_constants.evm_runtime_block_constants.number,
                VecDeque::new(),
                U256::from(MINIMUM_BASE_FEE_PER_GAS),
            );
            block_in_progress.cumulative_tezos_operation_receipts =
                OperationsWithReceipts {
                    list: vec![dummy_crac_receipt(
                        (0..base)
                            .map(|_| make_transfer_with_contract(contract.clone(), 0, 0))
                            .collect(),
                    )],
                };

            let registry = RegistryImpl::default();

            // skip_fees_check keeps the assertion focused on the internal-op
            // cap; fee payment on the delayed path is covered elsewhere.
            let result = in_block(&mut rk, |scope| {
                chain_config.apply_transaction(
                    &block_in_progress,
                    scope,
                    &registry,
                    &block_constants,
                    transaction,
                    0,
                    None,
                    None,
                    false, // skip_signature_check
                    true,  // skip_fees_check
                    false, // http_trace_enabled
                )
            })
            .expect("apply_transaction must not raise a kernel error");

            let info = match result {
                ExecutionResult::Valid(info) => info,
                ExecutionResult::Invalid => panic!("delayed op must be valid"),
            };
            let RuntimeExecutionInfo::Tezos(TezosExecutionInfo { op, .. }) = info else {
                panic!("delayed op must yield Tezos execution info");
            };
            let OperationDataAndMetadata::OperationWithMetadata(batch) =
                op.op_and_receipt;
            matches!(
                batch.operations[0].receipt,
                OperationResultSum::Transfer(OperationResult {
                    result: ContentResult::Applied(_),
                    ..
                })
            )
        };

        // Just below the cap: the EMIT takes a counter under the limit and the
        // delayed op is applied.
        assert!(
            run(MAX_INTERNAL_OPERATIONS - 1),
            "below the cap the delayed op must be applied"
        );
        // At the cap: the EMIT would allocate the limiting counter, so the
        // delayed op fails in isolation (backtracked), not applied.
        assert!(
            !run(MAX_INTERNAL_OPERATIONS),
            "at the cap the delayed op must fail in isolation"
        );
    }

    /// A failing EVM -> Michelson call records 4 receipt entries that are not
    /// MIR operations (begin/end markers, synthetic transfer, alias
    /// origination). On a block with room for only 3, the call must be
    /// rejected without a receipt, rather than abort the block at
    /// finalization (`renumber_nonces`).
    #[test]
    fn evm_failing_crac_receipts_count_towards_internal_operation_cap() {
        use crate::apply::tests::{dummy_crac_receipt, make_transfer};
        use crate::apply::{renumber_nonces, ExecutionResult, RuntimeExecutionInfo};
        use alloy_sol_types::SolCall;
        use mir::interpreter::MAX_INTERNAL_OPERATIONS;
        use revm_etherlink::precompiles::runtime_gateway::RuntimeGateway;

        let mut host = MockKernelHost::default();
        let mut bk = load_keyspaces(&mut host).unwrap();
        storage::store_da_fee(bk.evm_world_state_mut(), &U256::zero()).unwrap();
        store_block_fees(bk.evm_world_state_mut(), &dummy_block_fees()).unwrap();
        storage::tests::store_evm_chain_id(bk.evm_world_state_mut(), &DUMMY_CHAIN_ID)
            .unwrap();
        let chain_config =
            dummy_tezosx_config_with_tezos_runtime(&mut host, bk.base_mut());
        let base_ks = bk.into_base();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        tezosx_tezos_runtime::alias_forwarder::init_alias_implementation(
            rk.tez_accounts_mut(),
        )
        .unwrap();
        tezos_execution::mir_ctx::init_address_registry(rk.tez_accounts_mut()).unwrap();
        set_balance(
            rk.eth_accounts_mut(),
            &dummy_eth_caller(),
            U256::from(10u64).pow(U256::from(21)),
        );

        // The destination does not exist, so the call fails (catchably).
        let calldata = RuntimeGateway::callMichelsonCall {
            destination: "KT18amZmM5W7qDWVt2pH6uj7sCEd3kbzLrHT".to_string(),
            entrypoint: String::new(),
            parameters: Default::default(),
        }
        .abi_encode();
        let gas_price = U256::from(DUMMY_BASE_FEE_PER_GAS);
        let gas_for_fees =
            crate::fees::gas_for_fees(DUMMY_DA_FEE.into(), gas_price, &calldata, &[], 0)
                .unwrap();
        let tx = sign_transaction(EthereumTransactionCommon::new(
            TransactionType::Legacy,
            Some(DUMMY_CHAIN_ID),
            0,
            gas_price,
            gas_price,
            2_000_000 + gas_for_fees,
            Some(address_from_str("ff00000000000000000000000000000000000007").unwrap()),
            U256::zero(),
            calldata,
            vec![],
            None,
            None,
        ));

        drop(rk);
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let block_constants = first_block(&mut rk, &base_ks);
        let mut bip = BlockInProgress::new(
            block_constants.evm_runtime_block_constants.number,
            std::collections::VecDeque::new(),
            U256::from(MINIMUM_BASE_FEE_PER_GAS),
        );
        let base = (MAX_INTERNAL_OPERATIONS - 3) as usize;
        bip.cumulative_tezos_operation_receipts.list = vec![dummy_crac_receipt(
            (0..base).map(|_| make_transfer(0, 0)).collect(),
        )];

        let result = in_block(&mut rk, |scope| {
            chain_config.apply_transaction(
                &bip,
                scope,
                &RegistryImpl::default(),
                &block_constants,
                TezosXTransaction::Ethereum(Box::new(Transaction {
                    tx_hash: hash_from_nonce(0),
                    content: Ethereum(tx),
                })),
                0,
                None,
                None,
                false,
                false,
                false,
            )
        })
        .unwrap();
        let ExecutionResult::Valid(RuntimeExecutionInfo::Ethereum(info)) = result else {
            panic!("the EVM transaction must be applied");
        };
        assert!(info.pending_crac_receipts.is_empty());
        let mut receipts = bip.cumulative_tezos_operation_receipts.list;
        receipts.extend(info.pending_crac_receipts);
        renumber_nonces(&mut receipts).expect("the block must finalize");
    }

    /// An EVM transaction's HTTP trace is in `/common_world_state/__http_trace/traces`.
    #[test]
    fn http_trace_of_an_evm_transaction_is_in_common_world_state() {
        use alloy_sol_types::SolCall;
        use revm_etherlink::precompiles::runtime_gateway::RuntimeGateway;

        let mut host = MockKernelHost::default();
        let mut bk = load_keyspaces(&mut host).unwrap();
        storage::store_da_fee(bk.evm_world_state_mut(), &U256::zero()).unwrap();
        store_block_fees(bk.evm_world_state_mut(), &dummy_block_fees()).unwrap();
        storage::tests::store_evm_chain_id(bk.evm_world_state_mut(), &DUMMY_CHAIN_ID)
            .unwrap();
        let chain_config =
            dummy_tezosx_config_with_tezos_runtime(&mut host, bk.base_mut());
        let base_ks = bk.into_base();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        set_balance(
            rk.eth_accounts_mut(),
            &dummy_eth_caller(),
            U256::from(10u64).pow(U256::from(21)),
        );
        let calldata = RuntimeGateway::callMichelsonCall {
            destination: "KT18amZmM5W7qDWVt2pH6uj7sCEd3kbzLrHT".to_string(),
            entrypoint: String::new(),
            parameters: Default::default(),
        }
        .abi_encode();
        let gas_price = U256::from(DUMMY_BASE_FEE_PER_GAS);
        let gas_for_fees =
            crate::fees::gas_for_fees(DUMMY_DA_FEE.into(), gas_price, &calldata, &[], 0)
                .unwrap();
        let tx = sign_transaction(EthereumTransactionCommon::new(
            TransactionType::Legacy,
            Some(DUMMY_CHAIN_ID),
            0,
            gas_price,
            gas_price,
            2_000_000 + gas_for_fees,
            Some(address_from_str("ff00000000000000000000000000000000000007").unwrap()),
            U256::zero(),
            calldata,
            vec![],
            None,
            None,
        ));
        let tx_hash = hash_from_nonce(1);
        let block_constants = first_block(&mut rk, &base_ks);
        let block_in_progress = BlockInProgress::new(
            block_constants.evm_runtime_block_constants.number,
            VecDeque::new(),
            U256::from(MINIMUM_BASE_FEE_PER_GAS),
        );
        in_block(&mut rk, |scope| {
            chain_config.apply_transaction(
                &block_in_progress,
                scope,
                &RegistryImpl::default(),
                &block_constants,
                TezosXTransaction::Ethereum(Box::new(Transaction {
                    tx_hash,
                    content: Ethereum(tx),
                })),
                0,
                None,
                None,
                false,
                false,
                true, // http_trace_enabled
            )
        })
        .unwrap();
        drop(rk);
        drop(base_ks);
        assert!(has_value(
            &host,
            &format!(
                "/common_world_state/__http_trace/traces/{}",
                hex::encode(tx_hash)
            )
        ));
        assert!(host
            .store_has(&RefPath::assert_from(b"/evm/world_state/__http_trace"))
            .unwrap()
            .is_none());
    }

    /// A Tezos operation's HTTP trace is in `/common_world_state/__http_trace/traces`.
    #[test]
    fn http_trace_of_a_tezos_operation_is_in_common_world_state() {
        use mir::gas::Gas;
        use tezos_execution::account_storage::TezosAccountInfo;

        let mut host = MockKernelHost::default();
        let mut bk = load_keyspaces(&mut host).unwrap();
        storage::store_da_fee(bk.evm_world_state_mut(), &U256::zero()).unwrap();
        store_block_fees(bk.evm_world_state_mut(), &dummy_block_fees()).unwrap();
        let chain_config =
            dummy_tezosx_config_with_tezos_runtime(&mut host, bk.base_mut());
        let base_ks = bk.into_base();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let bootstrap = bootstrap1();
        set_tezos_account_info(
            rk.tez_accounts_mut(),
            &bootstrap.pkh,
            TezosAccountInfo {
                balance: Mutez::try_from(500_000u64).unwrap(),
                nonce: 0,
                pub_key: Some(bootstrap.pk.clone()),
            },
        )
        .unwrap();
        let destination = "0x7e5f4552091a69125d5dfcb7b8c2659029395bdf";
        let parameter = mir::parser::Parser::new()
            .parse(&format!(r#"Pair "{destination}" (Pair "" (Pair 0x None))"#))
            .unwrap()
            .encode(&mut Gas::default())
            .unwrap()
            .unwrap();
        let call = make_transaction_operation(
            1,
            1,
            10_000,
            1_000,
            bootstrap,
            0.into(),
            Contract::Originated(
                ContractKt1Hash::from_base58_check(
                    "KT18oDJJKXMKhfE1bSuAPGp92pYcwVDiqsPw",
                )
                .unwrap(),
            ),
            Parameters {
                entrypoint: mir::ast::Entrypoint::try_from("call_evm").unwrap(),
                value: parameter,
            },
        );
        let tx_hash: TransactionHash = call.hash().unwrap().into();
        let block_constants = first_block(&mut rk, &base_ks);
        let block_in_progress = BlockInProgress::new(
            block_constants.evm_runtime_block_constants.number,
            VecDeque::new(),
            U256::from(MINIMUM_BASE_FEE_PER_GAS),
        );
        in_block(&mut rk, |scope| {
            chain_config.apply_transaction(
                &block_in_progress,
                scope,
                &RegistryImpl::default(),
                &block_constants,
                TezosXTransaction::Ethereum(Box::new(Transaction {
                    tx_hash,
                    content: TransactionContent::TezosDelayed(call),
                })),
                0,
                None,
                None,
                false,
                true,
                true, // http_trace_enabled
            )
        })
        .unwrap();
        drop(rk);
        drop(base_ks);
        assert!(has_value(
            &host,
            &format!(
                "/common_world_state/__http_trace/traces/{}",
                hex::encode(tx_hash)
            )
        ));
        assert!(host
            .store_has(&RefPath::assert_from(b"/evm/world_state/__http_trace"))
            .unwrap()
            .is_none());
    }

    /// Runs, under Amsterdam, a Michelson batch whose first operation calls
    /// the EVM runtime through the gateway with some value, and whose
    /// second operation transfers `second_amount` mutez to another account:
    /// more than the source holds makes it fail, which backtracks the whole
    /// batch. Returns the EIP-7708 transfer logs the operation hands over
    /// for its fake EVM transaction, and whether the first operation was
    /// backtracked.
    fn amsterdam_call_evm_batch_logs(
        second_amount: u64,
    ) -> (Vec<revm::primitives::Log>, bool) {
        use crate::apply::{CrossRuntimeEffect, RuntimeExecutionInfo};
        use crate::block_in_progress::BlockInProgress;
        use mir::gas::Gas;
        use tezos_crypto_rs::hash::ContractKt1Hash;
        use tezos_execution::account_storage::TezosAccountInfo;
        use tezos_tezlink::operation_result::{
            ContentResult, OperationDataAndMetadata, OperationResult, OperationResultSum,
        };

        let mut host = MockKernelHost::default();
        let mut bk = load_keyspaces(&mut host).unwrap();
        storage::store_da_fee(bk.evm_world_state_mut(), &U256::zero()).unwrap();
        store_block_fees(bk.evm_world_state_mut(), &dummy_block_fees()).unwrap();
        host.store_write(&crate::storage::ENABLE_TEZOS_RUNTIME, &[], 0)
            .unwrap();
        let chain_config = TezosXChainConfig::create_config(
            DUMMY_CHAIN_ID,
            EvmLimits::default(),
            SpecId::AMSTERDAM,
            ExperimentalFeatures::read_from_storage(bk.base_mut()),
            DebugFeatures::read_from_storage(bk.base_mut()),
            ChainId::try_from_bytes(&1u32.to_le_bytes()).unwrap(),
        );
        let base_ks = bk.into_base();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        context::implicit_from_public_key_hash(&bootstrap2().pkh)
            .unwrap()
            .allocate(rk.tez_accounts_mut())
            .unwrap();
        let bootstrap = bootstrap1();
        set_tezos_account_info(
            rk.tez_accounts_mut(),
            &bootstrap.pkh,
            TezosAccountInfo {
                balance: Mutez::try_from(500_000u64).unwrap(),
                nonce: 0,
                pub_key: Some(bootstrap.pk.clone()),
            },
        )
        .unwrap();

        let parameter = mir::parser::Parser::new()
            .parse(
                r#"Pair "0x7e5f4552091a69125d5dfcb7b8c2659029395bdf" (Pair "" (Pair 0x None))"#,
            )
            .unwrap()
            .encode(&mut Gas::default())
            .unwrap()
            .unwrap();
        let branch = TezBlock::genesis_block_hash();
        let content = [
            OperationContent::Transfer(TransferContent {
                amount: 1_000.into(),
                destination: Contract::Originated(
                    ContractKt1Hash::from_base58_check(
                        "KT18oDJJKXMKhfE1bSuAPGp92pYcwVDiqsPw",
                    )
                    .unwrap(),
                ),
                parameters: Parameters {
                    entrypoint: mir::ast::Entrypoint::try_from("call_evm").unwrap(),
                    value: parameter,
                },
            }),
            OperationContent::Transfer(TransferContent {
                amount: second_amount.into(),
                destination: Contract::Implicit(bootstrap2().pkh),
                parameters: Parameters::default(),
            }),
        ]
        .into_iter()
        .zip(1u64..)
        .map(|(content, counter)| {
            ManagerOperation {
                source: bootstrap.pkh.clone(),
                fee: 1.into(),
                counter: counter.into(),
                operation: content,
                gas_limit: 100_000.into(),
                storage_limit: 1_000.into(),
            }
            .into_manager_operation_content()
        })
        .collect::<Vec<ManagerOperationContent>>();
        let signature = sign_operation(&bootstrap.sk, &branch, &content).unwrap();
        let operation = Operation {
            branch,
            content,
            signature,
        };
        let tx_hash: TransactionHash = operation.hash().unwrap().into();

        drop(rk);
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let mut block_constants = first_block(&mut rk, &base_ks);
        block_constants.evm_runtime_block_constants.spec_id = SpecId::AMSTERDAM;
        let block_in_progress = BlockInProgress::new(
            block_constants.evm_runtime_block_constants.number,
            VecDeque::new(),
            U256::from(MINIMUM_BASE_FEE_PER_GAS),
        );
        let result = in_block(&mut rk, |scope| {
            chain_config.apply_transaction(
                &block_in_progress,
                scope,
                &RegistryImpl::default(),
                &block_constants,
                TezosXTransaction::Ethereum(Box::new(Transaction {
                    tx_hash,
                    content: TransactionContent::TezosDelayed(operation),
                })),
                0,
                None,
                None,
                false,
                true,
                false,
            )
        })
        .expect("apply_transaction must not raise a kernel error");
        let ExecutionResult::Valid(RuntimeExecutionInfo::Tezos(info)) = result else {
            panic!("the operation must be valid");
        };
        let OperationDataAndMetadata::OperationWithMetadata(batch) =
            &info.op.op_and_receipt;
        let first_operation_backtracked = matches!(
            &batch.operations[0].receipt,
            OperationResultSum::Transfer(OperationResult {
                result: ContentResult::BackTracked(_),
                ..
            })
        );
        let logs = info
            .cross_runtime_effects
            .into_iter()
            .flat_map(|effect| match effect {
                CrossRuntimeEffect::Evm(effect) => effect.logs,
            })
            .filter(|log| {
                log.address == revm::primitives::eip7708::ETH_TRANSFER_LOG_ADDRESS
            })
            .collect();
        (logs, first_operation_backtracked)
    }

    #[test]
    fn amsterdam_michelson_call_evm_hands_over_its_credit_and_transfer_logs() {
        let (logs, backtracked) = amsterdam_call_evm_batch_logs(1);
        assert!(!backtracked);
        let destination = h160_to_alloy(
            &address_from_str("7e5f4552091a69125d5dfcb7b8c2659029395bdf").unwrap(),
        );
        // The credit of the alias of the source, then its transfer to the
        // destination.
        assert_eq!(logs.len(), 2, "{logs:?}");
        assert_eq!(logs[0].data.topics()[1], revm::primitives::B256::ZERO);
        let alias = logs[0].data.topics()[2];
        assert_eq!(logs[1].data.topics()[1], alias);
        assert_eq!(
            logs[1].data.topics()[2],
            revm::primitives::B256::left_padding_from(destination.as_slice())
        );
    }

    #[test]
    fn amsterdam_backtracked_michelson_batch_hands_over_no_crac_log() {
        // The second operation fails after the EVM leg of the first one
        // committed.
        let (logs, backtracked) = amsterdam_call_evm_batch_logs(100_000_000);
        assert!(backtracked);
        assert_eq!(logs, vec![]);
    }

    #[test]
    // Test if the invalid transactions are producing receipts
    fn test_invalid_transactions_receipt_status() {
        let mut host = MockKernelHost::default();
        let mut base = load_base(&mut host).unwrap();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        crate::storage::store_minimum_base_fee_per_gas(
            rk.evm_world_state_mut(),
            &DUMMY_BASE_FEE_PER_GAS.into(),
        )
        .unwrap();

        let tx_hash = [0; TRANSACTION_HASH_SIZE];

        let invalid_tx = Transaction {
            tx_hash,
            content: Ethereum(dummy_eth_transaction_zero()),
        };

        let transactions: Vec<Transaction> = vec![invalid_tx];
        store_blueprints(&mut base, vec![blueprint(transactions)]);

        let sender = dummy_eth_caller();
        set_balance(rk.eth_accounts_mut(), &sender, U256::from(30000u64));
        store_block_fees(rk.evm_world_state_mut(), &dummy_block_fees()).unwrap();
        drop(rk);
        drop(base);
        let bk = load_keyspaces(&mut host).unwrap();
        produce(
            &mut host,
            bk,
            &dummy_tezosx_config(SpecId::default()),
            &mut dummy_configuration(),
            None,
            None,
        )
        .expect("The block production failed.");
        let rk = RuntimeKeyspaces::init(&mut host).unwrap();

        assert!(
            read_transaction_receipt_status(rk.evm_world_state(), &tx_hash).is_err(),
            "Invalid transaction should not have a receipt"
        );
    }

    #[test]
    // Test if a valid transaction is producing a receipt with a success status
    fn test_valid_transactions_receipt_status() {
        let mut host = MockKernelHost::default();
        let mut base = load_base(&mut host).unwrap();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        crate::storage::store_minimum_base_fee_per_gas(
            rk.evm_world_state_mut(),
            &DUMMY_BASE_FEE_PER_GAS.into(),
        )
        .unwrap();

        let tx_hash = [0; TRANSACTION_HASH_SIZE];

        let valid_tx = Transaction {
            tx_hash,
            content: Ethereum(dummy_eth_transaction_zero()),
        };

        let transactions: Vec<Transaction> = vec![valid_tx];
        store_blueprints(&mut base, vec![blueprint(transactions)]);

        let sender = dummy_eth_caller();
        set_balance(
            rk.eth_accounts_mut(),
            &sender,
            U256::from(1_000_000_000_000_000_000u64),
        );
        store_block_fees(rk.evm_world_state_mut(), &dummy_block_fees()).unwrap();

        drop(rk);
        drop(base);
        let bk = load_keyspaces(&mut host).unwrap();
        produce(
            &mut host,
            bk,
            &dummy_tezosx_config(SpecId::default()),
            &mut dummy_configuration(),
            None,
            None,
        )
        .expect("The block production failed.");
        let rk = RuntimeKeyspaces::init(&mut host).unwrap();

        let status = read_transaction_receipt_status(rk.evm_world_state(), &tx_hash)
            .expect("Should have found receipt");
        assert_eq!(TransactionStatus::Success, status);
    }

    /// A delayed transaction whose gas limit is below its intrinsic gas is
    /// dropped without a receipt, and the next transactions of the blueprint
    /// are applied.
    #[test]
    fn test_delayed_tx_below_intrinsic_gas_dropped() {
        let mut host = MockKernelHost::default();
        let mut base = load_base(&mut host).unwrap();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        crate::storage::store_minimum_base_fee_per_gas(
            rk.evm_world_state_mut(),
            &DUMMY_BASE_FEE_PER_GAS.into(),
        )
        .unwrap();

        let mut below_intrinsic_gas =
            dummy_eth_gen_transaction(0, TransactionType::Eip1559);
        below_intrinsic_gas.gas_limit = 0;
        let below_hash = [1; TRANSACTION_HASH_SIZE];
        let below_tx = Transaction {
            tx_hash: below_hash,
            content: EthereumDelayed(sign_transaction(below_intrinsic_gas)),
        };
        // Same nonce as the dropped transaction, which must not consume it.
        let valid_hash = [2; TRANSACTION_HASH_SIZE];
        let valid_tx = Transaction {
            tx_hash: valid_hash,
            content: Ethereum(make_dummy_transaction(0, TransactionType::Eip1559)),
        };

        store_blueprints(&mut base, vec![blueprint(vec![below_tx, valid_tx])]);

        let sender = dummy_eth_caller();
        set_balance(
            rk.eth_accounts_mut(),
            &sender,
            U256::from(1_000_000_000_000_000_000u64),
        );
        store_block_fees(rk.evm_world_state_mut(), &dummy_block_fees()).unwrap();

        drop(rk);
        drop(base);
        let bk = load_keyspaces(&mut host).unwrap();
        produce(
            &mut host,
            bk,
            &dummy_tezosx_config(SpecId::default()),
            &mut dummy_configuration(),
            None,
            None,
        )
        .expect("The block production failed.");
        let rk = RuntimeKeyspaces::init(&mut host).unwrap();

        assert!(
            read_transaction_receipt_status(rk.evm_world_state(), &below_hash).is_err(),
            "The transaction below its intrinsic gas must be dropped without a receipt"
        );
        let status = read_transaction_receipt_status(rk.evm_world_state(), &valid_hash)
            .expect("The valid transaction should have a receipt");
        assert_eq!(TransactionStatus::Success, status);
    }

    /// A delayed transaction whose gas limit covers its intrinsic gas but not
    /// its calldata floor is dropped without a receipt, and the next
    /// transactions of the blueprint are applied.
    #[test]
    fn test_delayed_tx_below_calldata_floor_dropped() {
        use revm::interpreter::gas::calculate_initial_tx_gas;

        let mut host = MockKernelHost::default();
        let mut base = load_base(&mut host).unwrap();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        crate::storage::store_minimum_base_fee_per_gas(
            rk.evm_world_state_mut(),
            &DUMMY_BASE_FEE_PER_GAS.into(),
        )
        .unwrap();

        let mut below_floor = dummy_eth_gen_transaction(0, TransactionType::Eip1559);
        // Non-zero calldata costs more in the floor than in the intrinsic gas, so
        // that initial_gas < floor_gas.
        below_floor.data = vec![1u8; 1000];
        let gas = calculate_initial_tx_gas(
            SpecId::default(),
            &below_floor.data,
            false,
            0,
            0,
            0,
            None,
        );
        below_floor.gas_limit = gas.floor_gas - 1;
        assert!(gas.initial_regular_gas <= below_floor.gas_limit);
        let below_hash = [1; TRANSACTION_HASH_SIZE];
        let below_tx = Transaction {
            tx_hash: below_hash,
            content: EthereumDelayed(sign_transaction(below_floor)),
        };
        // Same nonce as the dropped transaction, which must not consume it.
        let valid_hash = [2; TRANSACTION_HASH_SIZE];
        let valid_tx = Transaction {
            tx_hash: valid_hash,
            content: Ethereum(make_dummy_transaction(0, TransactionType::Eip1559)),
        };

        store_blueprints(&mut base, vec![blueprint(vec![below_tx, valid_tx])]);

        let sender = dummy_eth_caller();
        set_balance(
            rk.eth_accounts_mut(),
            &sender,
            U256::from(1_000_000_000_000_000_000u64),
        );
        store_block_fees(rk.evm_world_state_mut(), &dummy_block_fees()).unwrap();

        drop(rk);
        drop(base);
        let bk = load_keyspaces(&mut host).unwrap();
        produce(
            &mut host,
            bk,
            &dummy_tezosx_config(SpecId::default()),
            &mut dummy_configuration(),
            None,
            None,
        )
        .expect("The block production failed.");
        let rk = RuntimeKeyspaces::init(&mut host).unwrap();

        assert!(
            read_transaction_receipt_status(rk.evm_world_state(), &below_hash).is_err(),
            "The transaction below its calldata floor must be dropped without a receipt"
        );
        let status = read_transaction_receipt_status(rk.evm_world_state(), &valid_hash)
            .expect("The valid transaction should have a receipt");
        assert_eq!(TransactionStatus::Success, status);
    }

    /// Before Prague there is no calldata floor: a delayed transaction below
    /// the floor Prague would set is applied.
    #[test]
    fn test_delayed_tx_below_calldata_floor_applied_before_prague() {
        use revm::interpreter::gas::calculate_initial_tx_gas;

        let mut host = MockKernelHost::default();
        let mut base = load_base(&mut host).unwrap();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        crate::storage::store_minimum_base_fee_per_gas(
            rk.evm_world_state_mut(),
            &DUMMY_BASE_FEE_PER_GAS.into(),
        )
        .unwrap();

        let mut below_floor = dummy_eth_gen_transaction(0, TransactionType::Eip1559);
        below_floor.data = vec![1u8; 1000];
        // The floor as Prague defines it, while the block runs Cancun.
        let gas = calculate_initial_tx_gas(
            SpecId::PRAGUE,
            &below_floor.data,
            false,
            0,
            0,
            0,
            None,
        );
        below_floor.gas_limit = gas.floor_gas - 1;
        let tx_hash = [1; TRANSACTION_HASH_SIZE];
        let tx = Transaction {
            tx_hash,
            content: EthereumDelayed(sign_transaction(below_floor)),
        };

        store_blueprints(&mut base, vec![blueprint(vec![tx])]);

        let sender = dummy_eth_caller();
        set_balance(
            rk.eth_accounts_mut(),
            &sender,
            U256::from(1_000_000_000_000_000_000u64),
        );
        store_block_fees(rk.evm_world_state_mut(), &dummy_block_fees()).unwrap();

        drop(rk);
        drop(base);
        let bk = load_keyspaces(&mut host).unwrap();
        produce(
            &mut host,
            bk,
            &dummy_tezosx_config(SpecId::CANCUN),
            &mut dummy_configuration(),
            None,
            None,
        )
        .expect("The block production failed.");
        let rk = RuntimeKeyspaces::init(&mut host).unwrap();

        let status = read_transaction_receipt_status(rk.evm_world_state(), &tx_hash)
            .expect("The transaction should have a receipt");
        assert_eq!(TransactionStatus::Success, status);
    }

    /// A delayed transaction whose gas limit covers its intrinsic gas but not
    /// its execution runs out of gas: it is included with a failed receipt.
    #[test]
    fn test_delayed_tx_at_intrinsic_gas_runs_out_of_gas() {
        use revm::interpreter::gas::calculate_initial_tx_gas;

        let mut host = MockKernelHost::default();
        let mut base = load_base(&mut host).unwrap();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        crate::storage::store_minimum_base_fee_per_gas(
            rk.evm_world_state_mut(),
            &DUMMY_BASE_FEE_PER_GAS.into(),
        )
        .unwrap();

        // PUSH1 0, PUSH1 0, RETURN: an initcode that needs gas to run.
        let initcode = vec![0x60, 0x00, 0x60, 0x00, 0xf3];
        let intrinsic_gas =
            calculate_initial_tx_gas(SpecId::default(), &initcode, true, 0, 0, 0, None)
                .initial_regular_gas;
        let gas_price = U256::from(DUMMY_BASE_FEE_PER_GAS);
        let creation = EthereumTransactionCommon::new(
            TransactionType::Eip1559,
            Some(DUMMY_CHAIN_ID),
            0,
            gas_price,
            gas_price,
            intrinsic_gas,
            None,
            U256::zero(),
            initcode,
            vec![],
            None,
            None,
        );
        let tx_hash = [1; TRANSACTION_HASH_SIZE];
        let creation_tx = Transaction {
            tx_hash,
            content: EthereumDelayed(sign_transaction(creation)),
        };

        store_blueprints(&mut base, vec![blueprint(vec![creation_tx])]);

        let sender = dummy_eth_caller();
        set_balance(
            rk.eth_accounts_mut(),
            &sender,
            U256::from(1_000_000_000_000_000_000u64),
        );
        store_block_fees(rk.evm_world_state_mut(), &dummy_block_fees()).unwrap();

        drop(rk);
        drop(base);
        let bk = load_keyspaces(&mut host).unwrap();
        produce(
            &mut host,
            bk,
            &dummy_tezosx_config(SpecId::default()),
            &mut dummy_configuration(),
            None,
            None,
        )
        .expect("The block production failed.");
        let rk = RuntimeKeyspaces::init(&mut host).unwrap();

        let status = read_transaction_receipt_status(rk.evm_world_state(), &tx_hash)
            .expect("The transaction should have a receipt");
        assert_eq!(TransactionStatus::Failure, status);
    }

    #[test]
    // Test if a valid transaction is producing a receipt with a contract address
    fn test_valid_transactions_receipt_contract_address() {
        let mut host = MockKernelHost::default();
        let mut base = load_base(&mut host).unwrap();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();

        let tx_hash = [0; TRANSACTION_HASH_SIZE];
        let tx = dummy_eth_transaction_deploy();
        assert_eq!(
            H160::from_str("af1276cbb260bb13deddb4209ae99ae6e497f446").unwrap(),
            tx.caller().unwrap()
        );
        let valid_tx = Transaction {
            tx_hash,
            content: Ethereum(dummy_eth_transaction_deploy()),
        };

        let transactions: Vec<Transaction> = vec![valid_tx];
        store_blueprints(&mut base, vec![blueprint(transactions)]);

        let sender = H160::from_str("af1276cbb260bb13deddb4209ae99ae6e497f446").unwrap();
        set_balance(
            rk.eth_accounts_mut(),
            &sender,
            U256::from(5000000000000000u64),
        );
        store_block_fees(rk.evm_world_state_mut(), &dummy_block_fees()).unwrap();

        drop(rk);
        drop(base);
        let bk = load_keyspaces(&mut host).unwrap();
        produce(
            &mut host,
            bk,
            &dummy_tezosx_config(SpecId::default()),
            &mut dummy_configuration(),
            None,
            None,
        )
        .expect("The block production failed.");
        let rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let receipt = read_transaction_receipt(rk.evm_world_state(), &tx_hash)
            .expect("should have found receipt");
        assert_eq!(TransactionStatus::Success, receipt.status);
        assert_eq!(
            H160::from_str("af1276cbb260bb13deddb4209ae99ae6e497f446").unwrap(),
            receipt.from
        );
        assert_eq!(
            Some(H160::from_str("d9d427235f5746ffd1d5a0d850e77880a94b668f").unwrap()),
            receipt.contract_address
        );
    }

    /// Produces a block with a deployment of hash `tx_hash`, traced by `tracer_input`.
    fn produce_traced_deployment(
        tx_hash: TransactionHash,
        tracer_input: TracerInput,
    ) -> MockKernelHost {
        let mut host = MockKernelHost::default();
        let mut base = load_base(&mut host).unwrap();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let deployment = Transaction {
            tx_hash,
            content: Ethereum(dummy_eth_transaction_deploy()),
        };
        store_blueprints(&mut base, vec![blueprint(vec![deployment])]);
        set_balance(
            rk.eth_accounts_mut(),
            &H160::from_str("af1276cbb260bb13deddb4209ae99ae6e497f446").unwrap(),
            U256::from(5000000000000000u64),
        );
        store_block_fees(rk.evm_world_state_mut(), &dummy_block_fees()).unwrap();
        drop(rk);
        drop(base);
        let bk = load_keyspaces(&mut host).unwrap();
        produce(
            &mut host,
            bk,
            &dummy_tezosx_config(SpecId::default()),
            &mut dummy_configuration(),
            None,
            Some(tracer_input),
        )
        .expect("The block production failed.");
        host
    }

    /// Whether the durable storage of `host` has a value at `path`.
    fn has_value(host: &MockKernelHost, path: &str) -> bool {
        let path =
            tezos_smart_rollup_host::path::OwnedPath::try_from(path.to_string()).unwrap();
        host.store_has(&path).unwrap().is_some()
    }

    /// A call-traced block transaction leaves its trace in `/common_world_state/trace`.
    #[test]
    fn call_trace_of_a_block_transaction_is_in_common_world_state() {
        let tx_hash = hash_from_nonce(1);
        let host = produce_traced_deployment(
            tx_hash,
            TracerInput::CallTracer(evm_inspectors::call_tracer::CallTracerInput {
                config: evm_inspectors::call_tracer::CallTracerConfig {
                    only_top_call: false,
                    with_logs: false,
                },
                transaction_hash: Some(tx_hash.into()),
            }),
        );
        let trace = format!("/common_world_state/trace/{}", hex::encode(tx_hash));
        assert!(has_value(&host, &format!("{trace}/call_trace/length")));
        assert!(has_value(&host, &format!("{trace}/call_trace/0")));
        assert!(host
            .store_has(&RefPath::assert_from(b"/evm/world_state/trace"))
            .unwrap()
            .is_none());
    }

    /// A struct-logged block transaction leaves its logs in `/common_world_state/trace`.
    #[test]
    fn struct_logs_of_a_block_transaction_are_in_common_world_state() {
        let tx_hash = hash_from_nonce(1);
        let host = produce_traced_deployment(
            tx_hash,
            TracerInput::StructLogger(evm_inspectors::struct_logger::StructLoggerInput {
                config: evm_inspectors::struct_logger::StructLoggerConfig {
                    enable_memory: false,
                    enable_return_data: false,
                    disable_stack: false,
                    disable_storage: false,
                },
                transaction_hash: Some(tx_hash.into()),
            }),
        );
        let trace = format!("/common_world_state/trace/{}", hex::encode(tx_hash));
        assert!(has_value(&host, &format!("{trace}/struct_logs/length")));
        assert!(has_value(&host, &format!("{trace}/struct_logs/0")));
        assert!(has_value(&host, &format!("{trace}/gas")));
        assert!(has_value(&host, &format!("{trace}/failed")));
        assert!(host
            .store_has(&RefPath::assert_from(b"/evm/world_state/trace"))
            .unwrap()
            .is_none());
    }

    #[test]
    // Test if several valid transactions can be performed
    fn test_several_valid_transactions() {
        let mut host = MockKernelHost::default();
        let mut bk = load_keyspaces(&mut host).unwrap();
        crate::storage::store_minimum_base_fee_per_gas(
            bk.evm_world_state_mut(),
            &DUMMY_BASE_FEE_PER_GAS.into(),
        )
        .unwrap();

        produce_block_with_several_valid_txs(&mut host, bk);

        let dest_address =
            H160::from_str("423163e58aabec5daa3dd1130b759d24bef0f6ea").unwrap();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let dest_balance = get_balance(rk.eth_accounts_mut(), &dest_address);

        assert_eq!(dest_balance, U256::from(1000000000u64))
    }

    #[test]
    // Test if several valid proposals can produce valid blocks
    fn test_several_valid_proposals() {
        let mut host = MockKernelHost::default();
        let mut base = load_base(&mut host).unwrap();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        crate::storage::store_minimum_base_fee_per_gas(
            rk.evm_world_state_mut(),
            &DUMMY_BASE_FEE_PER_GAS.into(),
        )
        .unwrap();

        let tx_hash_0 = [0; TRANSACTION_HASH_SIZE];
        let tx_hash_1 = [1; TRANSACTION_HASH_SIZE];

        let transaction_0 = vec![Transaction {
            tx_hash: tx_hash_0,
            content: Ethereum(dummy_eth_transaction_zero()),
        }];

        let transaction_1 = vec![Transaction {
            tx_hash: tx_hash_1,
            content: Ethereum(dummy_eth_transaction_one()),
        }];

        store_blueprints(
            &mut base,
            vec![blueprint(transaction_0), blueprint(transaction_1)],
        );

        let sender = dummy_eth_caller();
        set_balance(
            rk.eth_accounts_mut(),
            &sender,
            U256::from(10000000000000000000u64),
        );
        store_block_fees(rk.evm_world_state_mut(), &dummy_block_fees()).unwrap();

        // Produce block for blueprint containing transaction_0
        drop(rk);
        drop(base);
        let bk = load_keyspaces(&mut host).unwrap();
        produce(
            &mut host,
            bk,
            &dummy_tezosx_config(SpecId::default()),
            &mut dummy_configuration(),
            None,
            None,
        )
        .expect("The block production failed.");
        let rk = RuntimeKeyspaces::init(&mut host).unwrap();
        // Produce block for blueprint containing transaction_1
        drop(rk);
        let bk = load_keyspaces(&mut host).unwrap();
        produce(
            &mut host,
            bk,
            &dummy_tezosx_config(SpecId::default()),
            &mut dummy_configuration(),
            None,
            None,
        )
        .expect("The block production failed.");
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();

        let dest_address =
            H160::from_str("423163e58aabec5daa3dd1130b759d24bef0f6ea").unwrap();
        let dest_balance = get_balance(rk.eth_accounts_mut(), &dest_address);

        assert_eq!(dest_balance, U256::from(1000000000u64))
    }

    #[test]
    // Test transfers gas consumption consistency
    fn test_cumulative_transfers_gas_consumption() {
        let mut host = MockKernelHost::default();
        let mut base = load_base(&mut host).unwrap();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();

        let base_gas = U256::from(21000);
        let dummy_block_fees = dummy_block_fees();
        let gas_for_fees = crate::fees::gas_for_fees(
            dummy_block_fees.da_fee_per_byte(),
            dummy_block_fees.base_fee_per_gas(),
            &[],
            &[],
            0,
        )
        .unwrap();

        let tx_hash_0 = [0; TRANSACTION_HASH_SIZE];
        let tx_hash_1 = [1; TRANSACTION_HASH_SIZE];

        let transactions = vec![
            Transaction {
                tx_hash: tx_hash_0,
                content: Ethereum(dummy_eth_transaction_zero()),
            },
            Transaction {
                tx_hash: tx_hash_1,
                content: Ethereum(dummy_eth_transaction_one()),
            },
        ];

        store_blueprints(&mut base, vec![blueprint(transactions)]);

        let sender = dummy_eth_caller();
        set_balance(
            rk.eth_accounts_mut(),
            &sender,
            U256::from(10000000000000000000u64),
        );
        store_block_fees(rk.evm_world_state_mut(), &dummy_block_fees).unwrap();

        drop(rk);
        drop(base);
        let bk = load_keyspaces(&mut host).unwrap();
        produce(
            &mut host,
            bk,
            &dummy_tezosx_config(SpecId::default()),
            &mut dummy_configuration(),
            None,
            None,
        )
        .expect("The block production failed.");
        let rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let receipt0 = read_transaction_receipt(rk.evm_world_state(), &tx_hash_0)
            .expect("should have found receipt");
        let receipt1 = read_transaction_receipt(rk.evm_world_state(), &tx_hash_1)
            .expect("should have found receipt");

        assert_eq!(receipt0.cumulative_gas_used, base_gas + gas_for_fees);
        assert_eq!(
            receipt1.cumulative_gas_used,
            receipt0.cumulative_gas_used + base_gas + gas_for_fees
        );
    }

    #[test]
    // Test if we're able to read current block (with a filled queue) after
    // a block production
    fn test_read_storage_current_block_after_block_production_with_filled_queue() {
        let mut host = MockKernelHost::default();
        let bk = load_keyspaces(&mut host).unwrap();

        produce_block_with_several_valid_txs(&mut host, bk);

        let rk = RuntimeKeyspaces::init(&mut host).unwrap();
        assert_current_block_reading_validity(rk.evm_world_state());
    }

    #[test]
    // Test that the same transaction can not be replayed twice
    fn test_replay_attack() {
        let mut host = MockKernelHost::default();
        let mut base = load_base(&mut host).unwrap();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();

        let tx = Transaction {
            tx_hash: [0; TRANSACTION_HASH_SIZE],
            content: Ethereum(dummy_eth_transaction_zero()),
        };

        let transactions = vec![tx.clone(), tx];
        store_blueprints(
            &mut base,
            vec![blueprint(transactions.clone()), blueprint(transactions)],
        );

        let sender = dummy_eth_caller();
        let initial_sender_balance = U256::from(10000000000000000000u64);
        set_balance(rk.eth_accounts_mut(), &sender, initial_sender_balance);
        store_block_fees(rk.evm_world_state_mut(), &dummy_block_fees()).unwrap();

        drop(rk);
        drop(base);
        let bk = load_keyspaces(&mut host).unwrap();
        produce(
            &mut host,
            bk,
            &dummy_tezosx_config(SpecId::default()),
            &mut dummy_configuration(),
            None,
            None,
        )
        .expect("The block production failed.");
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();

        let dest_address =
            H160::from_str("423163e58aabec5daa3dd1130b759d24bef0f6ea").unwrap();
        let sender_balance = get_balance(rk.eth_accounts_mut(), &sender);
        let dest_balance = get_balance(rk.eth_accounts_mut(), &dest_address);

        let expected_dest_balance = U256::from(500000000u64);
        let expected_gas = 21000;
        let da_fee = crate::fees::da_fee(DUMMY_DA_FEE.into(), &[], &[], 0);
        let expected_fees =
            dummy_block_fees().base_fee_per_gas() * expected_gas + da_fee.as_u256();
        let expected_sender_balance =
            initial_sender_balance - expected_dest_balance - expected_fees;

        assert_eq!(dest_balance, expected_dest_balance);
        assert_eq!(sender_balance, expected_sender_balance, "sender balance");
    }

    fn first_block<Host>(
        rk: &mut RuntimeKeyspaces<'_, Host>,
        base: &Host::KeySpace,
    ) -> TezosXBlockConstants
    where
        Host: StorageV1 + KeySpaceLoader,
    {
        let timestamp =
            read_last_info_per_level_timestamp(base).unwrap_or(Timestamp::from(0));
        let timestamp = U256::from(timestamp.as_u64());
        let evm_chain_id = crate::storage::read_evm_chain_id(rk.evm_world_state())
            .unwrap_or_else(|_| U256::from(EVM_CHAIN_ID));
        crate::storage::tests::store_evm_chain_id(
            rk.evm_world_state_mut(),
            &evm_chain_id,
        )
        .unwrap();
        let block_fees = retrieve_block_fees(rk);
        assert!(block_fees.is_ok(), "block fees should be defined");
        TezosXBlockConstants {
            evm_runtime_block_constants: BlockConstants::first_block(
                timestamp,
                evm_chain_id,
                block_fees.unwrap(),
                crate::block::GAS_LIMIT,
                H160::zero(),
                &SpecId::default(),
            ),
            michelson_runtime_block_constants: TezlinkBlockConstants {
                level: (0.into()),
                da_fee_per_byte_mutez: tezosx_types::Mutez::ZERO,
                michelson_to_evm_gas_multiplier: DEFAULT_MICHELSON_TO_EVM_GAS_MULTIPLIER,
            },
        }
    }

    #[test]
    fn test_delayed_creation_above_initcode_limit_does_not_abort_block() {
        let mut host = MockKernelHost::default();
        let mut base = load_base(&mut host).unwrap();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        crate::storage::store_minimum_base_fee_per_gas(
            rk.evm_world_state_mut(),
            &DUMMY_BASE_FEE_PER_GAS.into(),
        )
        .unwrap();

        let mut creation = dummy_eth_gen_transaction(0, TransactionType::Legacy);
        creation.to = None;
        creation.value = U256::zero();
        creation.gas_limit = 10_000_000;
        creation.data = vec![0; MAX_INITCODE_SIZE + 1];
        let tx_hash = [0; TRANSACTION_HASH_SIZE];
        let poison_tx = Transaction {
            tx_hash,
            content: EthereumDelayed(sign_transaction(creation)),
        };
        // Same nonce as the poison transaction, which must not consume it.
        let valid_tx_hash = [1; TRANSACTION_HASH_SIZE];
        let valid_tx = Transaction {
            tx_hash: valid_tx_hash,
            content: Ethereum(dummy_eth_transaction_zero()),
        };

        store_blueprints(&mut base, vec![blueprint(vec![poison_tx, valid_tx])]);

        let sender = dummy_eth_caller();
        set_balance(
            rk.eth_accounts_mut(),
            &sender,
            U256::from(1_000_000_000_000_000_000u64),
        );
        store_block_fees(rk.evm_world_state_mut(), &dummy_block_fees()).unwrap();

        drop(rk);
        drop(base);
        let bk = load_keyspaces(&mut host).unwrap();
        produce(
            &mut host,
            bk,
            &dummy_tezosx_config(SpecId::default()),
            &mut dummy_configuration(),
            None,
            None,
        )
        .expect("The block production failed.");
        let rk = RuntimeKeyspaces::init(&mut host).unwrap();

        assert!(
            read_transaction_receipt_status(rk.evm_world_state(), &tx_hash).is_err(),
            "The poison delayed transaction must be skipped without a receipt"
        );
        // The block is produced: the next transaction is applied.
        let status =
            read_transaction_receipt_status(rk.evm_world_state(), &valid_tx_hash)
                .expect("The next transaction should have a receipt");
        assert_eq!(TransactionStatus::Success, status);
    }

    #[test]
    fn test_stop_computation() {
        // init host
        let mut host = MockKernelHost::default();
        let base = load_base(&mut host).unwrap();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let registry = RegistryImpl::default();
        let block_constants = first_block(&mut rk, &base);

        //provision sender account
        let sender = H160::from_str("af1276cbb260bb13deddb4209ae99ae6e497f446").unwrap();
        set_balance(
            rk.eth_accounts_mut(),
            &sender,
            U256::from(10000000000000000000u64),
        );

        // tx is valid because correct nonce and account provisionned
        let valid_tx = Transaction {
            tx_hash: [0; TRANSACTION_HASH_SIZE],
            content: TransactionContent::Ethereum(dummy_eth_transaction_zero()),
        }
        .into();
        let transactions = vec![valid_tx].into();

        // init block in progress
        let mut block_in_progress = BlockInProgress::new(
            U256::from(1),
            transactions,
            block_constants
                .evm_runtime_block_constants
                .block_fees
                .base_fee_per_gas(),
        );
        // run is almost full wrt gas consumption in the current run
        let limits = EvmLimits::default();
        let cumulative_gas_in_run = max_gas_per_reboot(&limits) - 1000;
        rk.host_mut().add_execution_gas(cumulative_gas_in_run);

        let chain_config = dummy_tezosx_config(SpecId::default());

        // act
        let result = in_block(&mut rk, |scope| {
            compute(
                scope,
                &registry,
                &chain_config,
                &mut block_in_progress,
                &block_constants,
                None,
                None,
                false,
            )
        })
        .expect("Should safely ask for a reboot");

        // assert

        assert_eq!(
            result,
            BlockInProgressComputationResult::RebootNeeded,
            "Should have asked for a reboot"
        );
        // block in progress should not have registered any gas or ticks
        assert_eq!(
            block_in_progress.cumulative_gas,
            U256::from(0),
            "should not have consumed any gas"
        );
        assert_eq!(
            rk.host_mut().executed_gas(),
            cumulative_gas_in_run,
            "should not have consumed any gas"
        );

        // the transaction should not have been processed
        let dest_address =
            H160::from_str("423163e58aabec5daa3dd1130b759d24bef0f6ea").unwrap();
        let sender_balance = get_balance(rk.eth_accounts_mut(), &sender);
        let dest_balance = get_balance(rk.eth_accounts_mut(), &dest_address);
        assert_eq!(sender_balance, U256::from(10000000000000000000u64));
        assert_eq!(dest_balance, U256::from(0u64))
    }

    #[test]
    fn test_two_tezos_ops_second_rejected_after_first_consumed_budget() {
        // Regression test for the consumption-tracking half of the
        // `Tezos X: Fix can_fit_in_reboot for the Michelson runtime`
        // MR. The Michelson branch of `register_valid_transaction`
        // must call `host.add_execution_gas(...)`; otherwise the
        // host's per-run counter never advances on Tezos ops and a
        // stream of medium-sized ops slips past the per-reboot budget.
        //
        // Setup: queue two Tezos ops sized so that exactly one fits
        // in the run's remaining capacity (against its declared
        // gas_limit). After op1 applies, its actual consumption must
        // push `host.executed_gas()` over the threshold so op2 is
        // rejected and repushed. Revert `host.add_execution_gas` and
        // op2 instead sees the original (still-fitting) counter and
        // is incorrectly applied — this test fails.
        use tezos_execution::account_storage::TezosAccountInfo;

        let mut host = MockKernelHost::default();
        let mut base = load_base(&mut host).unwrap();
        let chain_config = dummy_tezosx_config_with_tezos_runtime(&mut host, &mut base);
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();

        let registry = RegistryImpl::default();
        let block_constants = first_block(&mut rk, &base);

        // Allocate bootstrap1 in TezosX storage with enough balance to
        // cover fees for both ops.
        let bootstrap = bootstrap1();
        set_tezos_account_info(
            rk.tez_accounts_mut(),
            &bootstrap.pkh,
            TezosAccountInfo {
                balance: Mutez::try_from(1_000_000u64).unwrap(),
                nonce: 0,
                pub_key: None,
            },
        )
        .expect("Should have set bootstrap1 account info");

        // Two reveal ops with sequential counters. Each declared
        // gas_limit of 5_000 michelson maps to `5_000 * multiplier`
        // EVM gas via `michelson_gas_to_evm_gas`. The second op would
        // fail validation (account already revealed by op1), but it
        // never reaches apply — it gets repushed by
        // `can_fit_in_reboot`.
        //
        // `fee` must cover the required execution gas fees (which
        // scale with the multiplier), otherwise op1 is dropped for
        // insufficient fees and never advances the gas counter.
        let michelson_gas_limit = 5_000_u64;
        let fee = 10_000_u64;
        let evm_gas_limit_per_op =
            michelson_gas_limit * DEFAULT_MICHELSON_TO_EVM_GAS_MULTIPLIER;

        let op1 =
            make_reveal_operation(fee, 1, michelson_gas_limit, 0, bootstrap.clone());
        let tx_hash_1 = op1.hash().unwrap().into();
        let tezos_tx_1 = TezosXTransaction::Tezos(TezlinkOperation {
            tx_hash: tx_hash_1,
            content: TezlinkContent::Tezos(op1),
        });

        let op2 = make_reveal_operation(fee, 2, michelson_gas_limit, 0, bootstrap);
        let tx_hash_2 = op2.hash().unwrap().into();
        let tezos_tx_2 = TezosXTransaction::Tezos(TezlinkOperation {
            tx_hash: tx_hash_2,
            content: TezlinkContent::Tezos(op2),
        });

        let transactions = vec![tezos_tx_1, tezos_tx_2].into();
        let mut block_in_progress = BlockInProgress::new(
            U256::from(1),
            transactions,
            block_constants
                .evm_runtime_block_constants
                .block_fees
                .base_fee_per_gas(),
        );

        // Headroom = exactly op1's declared limit. Op1 fits at the
        // edge; once its actual consumption advances the host
        // counter, op2's declared limit no longer fits.
        let limits = EvmLimits::default();
        let cumulative_gas_in_run = max_gas_per_reboot(&limits) - evm_gas_limit_per_op;
        rk.host_mut().add_execution_gas(cumulative_gas_in_run);

        let result = in_block(&mut rk, |scope| {
            compute(
                scope,
                &registry,
                &chain_config,
                &mut block_in_progress,
                &block_constants,
                None,
                None,
                false,
            )
        })
        .expect("compute should not error");

        assert_eq!(
            result,
            BlockInProgressComputationResult::RebootNeeded,
            "second op must trigger a reboot once op1's consumption is \
             reflected in rk.host_mut().executed_gas()"
        );
        assert_eq!(
            block_in_progress.queue_length(),
            1,
            "the second op should have been re-pushed"
        );
        assert_eq!(
            block_in_progress.michelson_index, 1,
            "exactly one Tezos op should have been applied"
        );
        assert!(
            rk.host_mut().executed_gas() > cumulative_gas_in_run,
            "host gas counter must advance from op1's Tezos consumption \
             — this assertion fails if `rk.host_mut().add_execution_gas(...)` is \
             missing from the Michelson branch of \
             `register_valid_transaction`. Got executed_gas = {}, \
             started at {}",
            rk.host_mut().executed_gas(),
            cumulative_gas_in_run,
        );
    }

    #[test]
    fn invalid_transaction_should_bump_nonce() {
        let mut host = MockKernelHost::default();
        let mut base = load_base(&mut host).unwrap();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();

        let caller =
            address_from_str("f95abdf6ede4c3703e0e9453771fbee8592d31e9").unwrap();

        // Get the balance before the transaction, i.e. 0.
        let caller_account =
            StorageAccount::from_address(&h160_to_alloy(&caller)).unwrap();
        let info = caller_account.info(rk.eth_accounts_mut()).unwrap();
        let default_nonce = info.nonce;
        assert_eq!(default_nonce, 0, "default nonce should be 0");

        let tx = dummy_eth_transaction_zero();
        // Ensures the caller has enough balance to pay for the fees, but not
        // the transaction itself, otherwise the transaction will not even be
        // taken into account.
        let fees = U256::from(21000) * tx.gas_limit_with_fees();
        set_balance(rk.eth_accounts_mut(), &caller, fees);

        // Prepare a invalid transaction, i.e. with not enough funds.
        let tx_hash = [0; TRANSACTION_HASH_SIZE];
        let transaction = Transaction {
            tx_hash,
            content: Ethereum(tx),
        };
        store_blueprints(&mut base, vec![blueprint(vec![transaction])]);

        // Apply the transaction
        store_block_fees(rk.evm_world_state_mut(), &dummy_block_fees()).unwrap();
        drop(rk);
        drop(base);
        let bk = load_keyspaces(&mut host).unwrap();
        produce(
            &mut host,
            bk,
            &dummy_tezosx_config(SpecId::default()),
            &mut dummy_configuration(),
            None,
            None,
        )
        .expect("The block production failed.");
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        assert!(
            read_transaction_receipt(rk.evm_world_state(), &tx_hash).is_err(),
            "Transaction is invalid, so should not have a receipt"
        );

        // Nonce should not have been bumped
        let info = caller_account.info(rk.eth_accounts_mut()).unwrap();
        let nonce = info.nonce;
        assert_eq!(nonce, default_nonce, "nonce should not have been bumped");
    }

    /// A blueprint that should produce 1 block with an invalid transaction
    fn almost_empty_blueprint() -> Blueprint {
        let tx_hash = [0; TRANSACTION_HASH_SIZE];

        // transaction should be invalid
        let tx = Transaction {
            tx_hash,
            content: Ethereum(dummy_eth_transaction_one()),
        };

        let transactions = vec![tx];

        blueprint(transactions)
    }

    fn check_current_block_number(common_world_state: &impl KeySpace, nb: usize) {
        let current_nb = read_current_number(common_world_state)
            .expect("Should have manage to check block number");
        assert_eq!(current_nb, U256::from(nb), "Incorrect block number");
    }

    #[test]
    fn test_first_blocks() {
        let mut host = MockKernelHost::default();
        let mut base = load_base(&mut host).unwrap();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();

        let chain_config = dummy_tezosx_config(SpecId::default());
        // first block should be 0
        let blueprint = almost_empty_blueprint();
        store_inbox_blueprint(rk.common_world_state(), &mut base, blueprint)
            .expect("Should store a blueprint");
        store_block_fees(rk.evm_world_state_mut(), &dummy_block_fees()).unwrap();
        drop(rk);
        drop(base);
        let bk = load_keyspaces(&mut host).unwrap();
        produce(
            &mut host,
            bk,
            &chain_config,
            &mut dummy_configuration(),
            None,
            None,
        )
        .expect("Empty block should have been produced");
        let mut base = load_base(&mut host).unwrap();
        let rk = RuntimeKeyspaces::init(&mut host).unwrap();
        check_current_block_number(rk.common_world_state(), 0);

        // second block
        let blueprint = almost_empty_blueprint();
        store_inbox_blueprint(rk.common_world_state(), &mut base, blueprint)
            .expect("Should store a blueprint");
        drop(rk);
        drop(base);
        let bk = load_keyspaces(&mut host).unwrap();
        produce(
            &mut host,
            bk,
            &chain_config,
            &mut dummy_configuration(),
            None,
            None,
        )
        .expect("Empty block should have been produced");
        let mut base = load_base(&mut host).unwrap();
        let rk = RuntimeKeyspaces::init(&mut host).unwrap();
        check_current_block_number(rk.common_world_state(), 1);

        // third block
        let blueprint = almost_empty_blueprint();
        store_inbox_blueprint(rk.common_world_state(), &mut base, blueprint)
            .expect("Should store a blueprint");
        drop(rk);
        drop(base);
        let bk = load_keyspaces(&mut host).unwrap();
        produce(
            &mut host,
            bk,
            &chain_config,
            &mut dummy_configuration(),
            None,
            None,
        )
        .expect("Empty block should have been produced");
        let rk = RuntimeKeyspaces::init(&mut host).unwrap();
        assert_eq!(
            read_current_number(rk.common_world_state()).unwrap(),
            U256::from(2)
        );
    }

    /// Makes sure that a pending sequencer key change that does not decode
    /// does not stop the chain: the block is promoted, and `produce` returns
    /// the error.
    #[test]
    fn test_broken_sequencer_key_change_promotes_the_block() {
        let mut host = MockKernelHost::default();
        let mut base = load_base(&mut host).unwrap();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        store_inbox_blueprint(
            rk.common_world_state(),
            &mut base,
            almost_empty_blueprint(),
        )
        .expect("Should store a blueprint");
        store_block_fees(rk.evm_world_state_mut(), &dummy_block_fees()).unwrap();
        rk.common_world_state_mut()
            .set(&SEQUENCER_KEY_CHANGE_KEY, b"not a key change")
            .unwrap();
        drop(rk);
        drop(base);

        let bk = load_keyspaces(&mut host).unwrap();
        let err = produce(
            &mut host,
            bk,
            &dummy_tezosx_config(SpecId::default()),
            &mut dummy_configuration(),
            None,
            None,
        )
        .expect_err("The broken key change should have been returned");

        assert_eq!(
            err.to_string(),
            "at key /sequencer_key_change of key space /tmp/common_world_state: \
             value does not decode as rlp: RlpExpectedToBeList"
        );
        let rk = RuntimeKeyspaces::init(&mut host).unwrap();
        assert_eq!(
            read_current_number(rk.common_world_state()).unwrap(),
            U256::zero()
        );
    }

    fn hash_from_nonce(nonce: u64) -> TransactionHash {
        let nonce = u64::to_le_bytes(nonce);
        let mut hash = [0; 32];
        hash[..8].copy_from_slice(&nonce);
        hash
    }

    const CREATE_LOOP_DATA: &str = "608060405234801561001057600080fd5b506101d0806100206000396000f3fe608060405234801561001057600080fd5b506004361061002b5760003560e01c80630b7d796e14610030575b600080fd5b61004a600480360381019061004591906100c2565b61004c565b005b60005b81811015610083576001600080828254610069919061011e565b92505081905550808061007b90610152565b91505061004f565b5050565b600080fd5b6000819050919050565b61009f8161008c565b81146100aa57600080fd5b50565b6000813590506100bc81610096565b92915050565b6000602082840312156100d8576100d7610087565b5b60006100e6848285016100ad565b91505092915050565b7f4e487b7100000000000000000000000000000000000000000000000000000000600052601160045260246000fd5b60006101298261008c565b91506101348361008c565b925082820190508082111561014c5761014b6100ef565b5b92915050565b600061015d8261008c565b91507fffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffff820361018f5761018e6100ef565b5b60018201905091905056fea26469706673582212200cd6584173dbec22eba4ce6cc7cc4e702e00e018d340f84fc0ff197faf980ad264736f6c63430008150033";

    const LOOP_300: &str =
        "0b7d796e000000000000000000000000000000000000000000000000000000000000012c";

    const TEST_SK: &str =
        "84e147b8bc36d99cc6b1676318a0635d8febc9f02897b0563ad27358589ee502";

    const TEST_ADDR: &str = "f0affc80a5f69f4a9a3ee01a640873b6ba53e539";

    fn create_and_sign_transaction(
        data: &str,
        nonce: u64,
        gas_limit: u64,
        to: Option<H160>,
        secret_key: &str,
    ) -> EthereumTransactionCommon {
        let data = hex::decode(data).unwrap();

        let gas_for_fees = crate::fees::gas_for_fees(
            DUMMY_DA_FEE.into(),
            DUMMY_BASE_FEE_PER_GAS.into(),
            &data,
            &[],
            0,
        )
        .unwrap();

        let unsigned_tx = EthereumTransactionCommon::new(
            TransactionType::Eip1559,
            Some(DUMMY_CHAIN_ID),
            nonce,
            U256::from(DUMMY_BASE_FEE_PER_GAS),
            U256::from(DUMMY_BASE_FEE_PER_GAS),
            gas_limit + gas_for_fees,
            to,
            U256::zero(),
            data,
            vec![],
            None,
            None,
        );
        unsigned_tx
            .sign_transaction(String::from(secret_key))
            .unwrap()
    }

    fn wrap_transaction(nonce: u64, tx: EthereumTransactionCommon) -> Transaction {
        Transaction {
            tx_hash: hash_from_nonce(nonce),
            content: TransactionContent::Ethereum(tx),
        }
    }

    /// The `loop.sol` transactions of the reboot tests: create the contract,
    /// then call `loop(300)` twice.
    fn loop_contract_transactions() -> [EthereumTransactionCommon; 3] {
        let sender = H160::from_str(TEST_ADDR).unwrap();
        let create_transaction =
            create_and_sign_transaction(CREATE_LOOP_DATA, 0, 160_000, None, TEST_SK);
        let loop_addr: H160 = {
            let mut stream = rlp::RlpStream::new_list(2);
            stream.append(&sender);
            stream.append(&0u64);
            H256::from_slice(Keccak256::digest(stream.out()).as_slice()).into()
        };
        let loop_300_tx =
            create_and_sign_transaction(LOOP_300, 1, 230_000, Some(loop_addr), TEST_SK);
        let loop_300_tx2 =
            create_and_sign_transaction(LOOP_300, 2, 230_000, Some(loop_addr), TEST_SK);
        [create_transaction, loop_300_tx, loop_300_tx2]
    }

    #[test]
    fn test_reboot_many_tx_one_proposal() {
        // init host
        let mut host = MockKernelHost::default();
        let mut base = load_base(&mut host).unwrap();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();

        // sanity check: no current block
        assert!(
            read_current_number(rk.common_world_state()).is_err(),
            "Should not have found current block number"
        );

        //provision sender account
        let sender = H160::from_str(TEST_ADDR).unwrap();
        let sender_initial_balance = U256::from(10000000000000000000u64);
        set_balance(rk.eth_accounts_mut(), &sender, sender_initial_balance);

        let [create_transaction, loop_300_tx, loop_300_tx2] =
            loop_contract_transactions();

        let proposals = vec![
            wrap_transaction(0, create_transaction),
            wrap_transaction(1, loop_300_tx),
            wrap_transaction(2, loop_300_tx2),
        ];

        store_blueprints(&mut base, vec![blueprint(proposals)]);

        rk.host_mut()
            .reboot_left()
            .expect("should be some reboot left");

        let mut chain_config = dummy_tezosx_config(SpecId::default());
        chain_config.limits_mut().maximum_gas_limit = 560_000;
        let mut configuration = dummy_configuration();

        store_block_fees(rk.evm_world_state_mut(), &dummy_block_fees()).unwrap();
        drop(rk);
        drop(base);
        let bk = load_keyspaces(&mut host).unwrap();
        let computation_result =
            produce(&mut host, bk, &chain_config, &mut configuration, None, None)
                .expect("Should have produced");

        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        // test no new block
        assert!(
            read_current_number(rk.common_world_state()).is_err(),
            "Should not have found current block number"
        );

        // test reboot is set
        assert!(matches!(
            computation_result,
            ComputationResult::RebootNeeded
        ));

        // The block is in progress, therefore it is in the safe copy.
        let bip = block_in_progress_in_safe_copy(&mut rk);

        assert_eq!(
            bip.number,
            U256::zero(),
            "The block in progress should be number 0"
        );

        assert_eq!(bip.queue_length(), 1, "There should be a transaction left");

        assert_eq!(
            bip.valid_txs().len(),
            2,
            "Two transactions should have been already applied"
        );
    }

    #[test]
    fn test_reboot_many_tx_many_proposal() {
        // init host
        let mut host = MockKernelHost::default();
        let mut base = load_base(&mut host).unwrap();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();

        crate::storage::store_minimum_base_fee_per_gas(
            rk.evm_world_state_mut(),
            &DUMMY_BASE_FEE_PER_GAS.into(),
        )
        .unwrap();

        // sanity check: no current block
        assert!(
            read_current_number(rk.common_world_state()).is_err(),
            "Should not have found current block number"
        );
        //provision sender account
        let sender = H160::from_str(TEST_ADDR).unwrap();
        let sender_initial_balance = U256::from(10000000000000000000u64);
        set_balance(rk.eth_accounts_mut(), &sender, sender_initial_balance);

        let [create_transaction, loop_300_tx, loop_300_tx2] =
            loop_contract_transactions();

        let proposals = vec![
            blueprint(vec![wrap_transaction(0, create_transaction)]),
            blueprint(vec![
                wrap_transaction(1, loop_300_tx),
                wrap_transaction(2, loop_300_tx2),
            ]),
        ];

        store_blueprints(&mut base, proposals);

        let mut chain_config = dummy_tezosx_config(SpecId::default());
        chain_config.limits_mut().maximum_gas_limit = 560_000;
        let mut configuration = dummy_configuration();

        store_block_fees(rk.evm_world_state_mut(), &dummy_block_fees()).unwrap();
        drop(rk);
        drop(base);
        let bk = load_keyspaces(&mut host).unwrap();
        let computation_result =
            produce(&mut host, bk, &chain_config, &mut configuration, None, None)
                .expect("Should have produced");
        let rk = RuntimeKeyspaces::init(&mut host).unwrap();
        // test reboot is set
        assert!(matches!(
            computation_result,
            ComputationResult::RebootNeeded
        ));

        drop(rk);
        let bk = load_keyspaces(&mut host).unwrap();
        let computation_result =
            produce(&mut host, bk, &chain_config, &mut configuration, None, None)
                .expect("Should have produced");
        let base = load_base(&mut host).unwrap();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();

        // test no new block
        assert_eq!(
            read_current_number(rk.common_world_state())
                .expect("should have found a block number"),
            U256::zero(),
            "There should have been one block registered"
        );

        // test reboot is set again
        assert!(matches!(
            computation_result,
            ComputationResult::RebootNeeded
        ));

        // The block is in progress, therefore it is in the safe copy.
        let bip = block_in_progress_in_safe_copy(&mut rk);

        assert_eq!(
            bip.number,
            U256::from(1),
            "The block in progress should be number 1"
        );

        assert_eq!(bip.queue_length(), 1, "There should be a transaction left");

        assert_eq!(
            bip.valid_txs().len(),
            1,
            "One transaction should have been already applied"
        );

        // The resumed block finishes: it is registered and no block is in
        // progress anymore.
        drop(rk);
        drop(base);
        produce_until_finished(&mut host, &chain_config, &mut configuration);
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        assert_eq!(
            read_current_number(rk.common_world_state())
                .expect("should have found a block number"),
            U256::from(1),
            "The resumed block should have been registered"
        );
        let block = block_storage::read_current_etherlink_block(rk.evm_world_state())
            .unwrap()
            .expect("a current block");
        assert_eq!(block.transactions.len(), 2);
        assert!(!safe_copy_is_open(&mut rk));
        assert!(rk
            .host()
            .store_has(&PROMOTED_BLOCK_IN_PROGRESS)
            .unwrap()
            .is_none());
    }

    /// A migration drops the safe copy of a V70 kernel, then the block is rebuilt.
    #[test]
    fn migrated_block_in_progress_is_rebuilt() {
        let mut host = MockKernelHost::default();
        let mut base = load_base(&mut host).unwrap();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let sender = H160::from_str(TEST_ADDR).unwrap();
        set_balance(
            rk.eth_accounts_mut(),
            &sender,
            U256::from(10000000000000000000u64),
        );
        let [create_transaction, loop_300_tx, loop_300_tx2] =
            loop_contract_transactions();
        store_blueprints(
            &mut base,
            vec![blueprint(vec![
                wrap_transaction(0, create_transaction),
                wrap_transaction(1, loop_300_tx),
                wrap_transaction(2, loop_300_tx2),
            ])],
        );
        let mut chain_config = dummy_tezosx_config(SpecId::default());
        chain_config.limits_mut().maximum_gas_limit = 560_000;
        let mut configuration = dummy_configuration();
        store_block_fees(rk.evm_world_state_mut(), &dummy_block_fees()).unwrap();
        drop(rk);
        drop(base);

        let bk = load_keyspaces(&mut host).unwrap();
        let computation_result =
            produce(&mut host, bk, &chain_config, &mut configuration, None, None)
                .expect("Should have produced");
        assert!(matches!(
            computation_result,
            ComputationResult::RebootNeeded
        ));

        // Lay the block in progress out the way a V70 kernel left it, then run
        // the migration the way stage zero does.
        let legacy = RefPath::assert_from(b"/tmp/evm/world_state/blocks/in_progress");
        let current = RefPath::assert_from(b"/tmp/common_world_state/block_in_progress");
        host.store_move(&current, &legacy).unwrap();
        // A V70 kernel did not mark its safe copy as open.
        host.store_delete(&RefPath::assert_from(
            b"/tmp/common_world_state/__safe_copy",
        ))
        .unwrap();
        // As under a V70 kernel, the safe copy holds no `/common_world_state`.
        assert!(host
            .store_has(&RefPath::assert_from(b"/tmp/common_world_state"))
            .unwrap()
            .is_none());
        migrate_from(&mut host, StorageVersion::V70);
        assert!(host.store_has(&legacy).unwrap().is_none());
        assert!(host.store_has(&TMP_PATH).unwrap().is_none());

        // A rebuilt block starts a new safe copy, so the probe is not promoted.
        let probe = RefPath::assert_from(b"/tmp/evm/world_state/probe");
        host.store_write_all(&probe, b"probe").unwrap();
        produce_until_finished(&mut host, &chain_config, &mut configuration);
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        assert_eq!(
            read_current_number(rk.common_world_state()).unwrap(),
            U256::zero()
        );
        assert!(!safe_copy_is_open(&mut rk));
        assert!(rk
            .host()
            .store_has(&PROMOTED_BLOCK_IN_PROGRESS)
            .unwrap()
            .is_none());
        let block = block_storage::read_current_etherlink_block(rk.evm_world_state())
            .unwrap()
            .expect("a current block");
        assert_eq!(block.transactions.len(), 3);
        let promoted_probe = RefPath::assert_from(b"/evm/world_state/probe");
        assert!(rk.host().store_has(&promoted_probe).unwrap().is_none());
    }

    /// Runs `produce` until the block in progress finishes, a few reboots at
    /// most.
    fn produce_until_finished(
        host: &mut MockKernelHost,
        chain_config: &TezosXChainConfig,
        configuration: &mut Configuration,
    ) {
        for _ in 0..5 {
            // Each kernel run starts with no gas executed.
            host.execution_gas_used = 0;
            let bk = load_keyspaces(host).unwrap();
            let computation_result =
                produce(host, bk, chain_config, configuration, None, None)
                    .expect("Should have produced");
            if let ComputationResult::Finished = computation_result {
                return;
            }
        }
        panic!("The block in progress should have finished within five runs");
    }

    #[test]
    fn test_delayed_value_above_balance_does_not_abort_block() {
        let mut host = MockKernelHost::default();
        let mut base = load_base(&mut host).unwrap();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        crate::storage::store_minimum_base_fee_per_gas(
            rk.evm_world_state_mut(),
            &DUMMY_BASE_FEE_PER_GAS.into(),
        )
        .unwrap();

        let tx_hash = [0; TRANSACTION_HASH_SIZE];
        let poison_tx = Transaction {
            tx_hash,
            content: EthereumDelayed(dummy_eth_transaction_value_above_balance()),
        };
        // Same nonce as the poison transaction, which must not consume it.
        let valid_tx_hash = [1; TRANSACTION_HASH_SIZE];
        let valid_tx = Transaction {
            tx_hash: valid_tx_hash,
            content: Ethereum(dummy_eth_transaction_zero()),
        };

        store_blueprints(&mut base, vec![blueprint(vec![poison_tx, valid_tx])]);

        let sender = dummy_eth_caller();
        set_balance(
            rk.eth_accounts_mut(),
            &sender,
            U256::from(1_000_000_000_000_000_000u64),
        );
        store_block_fees(rk.evm_world_state_mut(), &dummy_block_fees()).unwrap();

        drop(rk);
        drop(base);
        let bk = load_keyspaces(&mut host).unwrap();
        produce(
            &mut host,
            bk,
            &dummy_tezosx_config(SpecId::default()),
            &mut dummy_configuration(),
            None,
            None,
        )
        .expect("The block production failed.");
        let rk = RuntimeKeyspaces::init(&mut host).unwrap();

        assert!(
            read_transaction_receipt_status(rk.evm_world_state(), &tx_hash).is_err(),
            "The poison delayed transaction must be skipped without a receipt"
        );
        // The block is produced: the next transaction is applied.
        let status =
            read_transaction_receipt_status(rk.evm_world_state(), &valid_tx_hash)
                .expect("The next transaction should have a receipt");
        assert_eq!(TransactionStatus::Success, status);
    }

    #[test]
    fn test_transaction_pre_eip155() {
        // This test injects a presigned transaction defined by
        // https://github.com/mds1/multicall#new-deployments, which is a well
        // known contract on multiple EVM chains. The transaction has been
        // signed without a chain id, so that it can be reproduced on multiple
        // networks (and the contract address is the same on any chain).
        //
        // The purpose of this test is to check the kernel accepts such a
        // transaction, with the expected hash and the expected contract
        // address.

        // init host
        let mut host = MockKernelHost::default();
        let mut base = load_base(&mut host).unwrap();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();

        // see
        // https://basescan.org/tx/0x07471adfe8f4ec553c1199f495be97fc8be8e0626ae307281c22534460184ed1
        // for example, as the transaction has the same hash on every EVM Chain.
        let expected_tx_hash = hex::decode(
            "07471adfe8f4ec553c1199f495be97fc8be8e0626ae307281c22534460184ed1",
        )
        .unwrap();

        // Extracted from https://github.com/mds1/multicall#new-deployments
        let signed_transaction = hex::decode("f90f538085174876e800830f42408080b90f00608060405234801561001057600080fd5b50610ee0806100206000396000f3fe6080604052600436106100f35760003560e01c80634d2301cc1161008a578063a8b0574e11610059578063a8b0574e1461025a578063bce38bd714610275578063c3077fa914610288578063ee82ac5e1461029b57600080fd5b80634d2301cc146101ec57806372425d9d1461022157806382ad56cb1461023457806386d516e81461024757600080fd5b80633408e470116100c65780633408e47014610191578063399542e9146101a45780633e64a696146101c657806342cbb15c146101d957600080fd5b80630f28c97d146100f8578063174dea711461011a578063252dba421461013a57806327e86d6e1461015b575b600080fd5b34801561010457600080fd5b50425b6040519081526020015b60405180910390f35b61012d610128366004610a85565b6102ba565b6040516101119190610bbe565b61014d610148366004610a85565b6104ef565b604051610111929190610bd8565b34801561016757600080fd5b50437fffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffff0140610107565b34801561019d57600080fd5b5046610107565b6101b76101b2366004610c60565b610690565b60405161011193929190610cba565b3480156101d257600080fd5b5048610107565b3480156101e557600080fd5b5043610107565b3480156101f857600080fd5b50610107610207366004610ce2565b73ffffffffffffffffffffffffffffffffffffffff163190565b34801561022d57600080fd5b5044610107565b61012d610242366004610a85565b6106ab565b34801561025357600080fd5b5045610107565b34801561026657600080fd5b50604051418152602001610111565b61012d610283366004610c60565b61085a565b6101b7610296366004610a85565b610a1a565b3480156102a757600080fd5b506101076102b6366004610d18565b4090565b60606000828067ffffffffffffffff8111156102d8576102d8610d31565b60405190808252806020026020018201604052801561031e57816020015b6040805180820190915260008152606060208201528152602001906001900390816102f65790505b5092503660005b8281101561047757600085828151811061034157610341610d60565b6020026020010151905087878381811061035d5761035d610d60565b905060200281019061036f9190610d8f565b6040810135958601959093506103886020850185610ce2565b73ffffffffffffffffffffffffffffffffffffffff16816103ac6060870187610dcd565b6040516103ba929190610e32565b60006040518083038185875af1925050503d80600081146103f7576040519150601f19603f3d011682016040523d82523d6000602084013e6103fc565b606091505b50602080850191909152901515808452908501351761046d577f08c379a000000000000000000000000000000000000000000000000000000000600052602060045260176024527f4d756c746963616c6c333a2063616c6c206661696c656400000000000000000060445260846000fd5b5050600101610325565b508234146104e6576040517f08c379a000000000000000000000000000000000000000000000000000000000815260206004820152601a60248201527f4d756c746963616c6c333a2076616c7565206d69736d6174636800000000000060448201526064015b60405180910390fd5b50505092915050565b436060828067ffffffffffffffff81111561050c5761050c610d31565b60405190808252806020026020018201604052801561053f57816020015b606081526020019060019003908161052a5790505b5091503660005b8281101561068657600087878381811061056257610562610d60565b90506020028101906105749190610e42565b92506105836020840184610ce2565b73ffffffffffffffffffffffffffffffffffffffff166105a66020850185610dcd565b6040516105b4929190610e32565b6000604051808303816000865af19150503d80600081146105f1576040519150601f19603f3d011682016040523d82523d6000602084013e6105f6565b606091505b5086848151811061060957610609610d60565b602090810291909101015290508061067d576040517f08c379a000000000000000000000000000000000000000000000000000000000815260206004820152601760248201527f4d756c746963616c6c333a2063616c6c206661696c656400000000000000000060448201526064016104dd565b50600101610546565b5050509250929050565b43804060606106a086868661085a565b905093509350939050565b6060818067ffffffffffffffff8111156106c7576106c7610d31565b60405190808252806020026020018201604052801561070d57816020015b6040805180820190915260008152606060208201528152602001906001900390816106e55790505b5091503660005b828110156104e657600084828151811061073057610730610d60565b6020026020010151905086868381811061074c5761074c610d60565b905060200281019061075e9190610e76565b925061076d6020840184610ce2565b73ffffffffffffffffffffffffffffffffffffffff166107906040850185610dcd565b60405161079e929190610e32565b6000604051808303816000865af19150503d80600081146107db576040519150601f19603f3d011682016040523d82523d6000602084013e6107e0565b606091505b506020808401919091529015158083529084013517610851577f08c379a000000000000000000000000000000000000000000000000000000000600052602060045260176024527f4d756c746963616c6c333a2063616c6c206661696c656400000000000000000060445260646000fd5b50600101610714565b6060818067ffffffffffffffff81111561087657610876610d31565b6040519080825280602002602001820160405280156108bc57816020015b6040805180820190915260008152606060208201528152602001906001900390816108945790505b5091503660005b82811015610a105760008482815181106108df576108df610d60565b602002602001015190508686838181106108fb576108fb610d60565b905060200281019061090d9190610e42565b925061091c6020840184610ce2565b73ffffffffffffffffffffffffffffffffffffffff1661093f6020850185610dcd565b60405161094d929190610e32565b6000604051808303816000865af19150503d806000811461098a576040519150601f19603f3d011682016040523d82523d6000602084013e61098f565b606091505b506020830152151581528715610a07578051610a07576040517f08c379a000000000000000000000000000000000000000000000000000000000815260206004820152601760248201527f4d756c746963616c6c333a2063616c6c206661696c656400000000000000000060448201526064016104dd565b506001016108c3565b5050509392505050565b6000806060610a2b60018686610690565b919790965090945092505050565b60008083601f840112610a4b57600080fd5b50813567ffffffffffffffff811115610a6357600080fd5b6020830191508360208260051b8501011115610a7e57600080fd5b9250929050565b60008060208385031215610a9857600080fd5b823567ffffffffffffffff811115610aaf57600080fd5b610abb85828601610a39565b90969095509350505050565b6000815180845260005b81811015610aed57602081850181015186830182015201610ad1565b81811115610aff576000602083870101525b50601f017fffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffe0169290920160200192915050565b600082825180855260208086019550808260051b84010181860160005b84811015610bb1578583037fffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffe001895281518051151584528401516040858501819052610b9d81860183610ac7565b9a86019a9450505090830190600101610b4f565b5090979650505050505050565b602081526000610bd16020830184610b32565b9392505050565b600060408201848352602060408185015281855180845260608601915060608160051b870101935082870160005b82811015610c52577fffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffa0888703018452610c40868351610ac7565b95509284019290840190600101610c06565b509398975050505050505050565b600080600060408486031215610c7557600080fd5b83358015158114610c8557600080fd5b9250602084013567ffffffffffffffff811115610ca157600080fd5b610cad86828701610a39565b9497909650939450505050565b838152826020820152606060408201526000610cd96060830184610b32565b95945050505050565b600060208284031215610cf457600080fd5b813573ffffffffffffffffffffffffffffffffffffffff81168114610bd157600080fd5b600060208284031215610d2a57600080fd5b5035919050565b7f4e487b7100000000000000000000000000000000000000000000000000000000600052604160045260246000fd5b7f4e487b7100000000000000000000000000000000000000000000000000000000600052603260045260246000fd5b600082357fffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffff81833603018112610dc357600080fd5b9190910192915050565b60008083357fffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffe1843603018112610e0257600080fd5b83018035915067ffffffffffffffff821115610e1d57600080fd5b602001915036819003821315610a7e57600080fd5b8183823760009101908152919050565b600082357fffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffc1833603018112610dc357600080fd5b600082357fffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffa1833603018112610dc357600080fdfea2646970667358221220bb2b5c71a328032f97c676ae39a1ec2148d3e5d6f73d95e9b17910152d61f16264736f6c634300080c00331ca0edce47092c0f398cebf3ffc267f05c8e7076e3b89445e0fe50f6332273d4569ba01b0b9d000e19b24c5869b0fc3b22b0d6fa47cd63316875cbbd577d76e6fde086").unwrap();

        let transaction = EthereumTransactionCommon::from_bytes(&signed_transaction)
            .expect("The MultiCall3 transaction shouldn't be unparsable");

        let mut tx_hash = [0; TRANSACTION_HASH_SIZE];
        tx_hash.copy_from_slice(&expected_tx_hash);

        // *NB*: due to the da fee, this will fail by default - so we inject it through the
        // delayed inbox instead, so that it doesn't pay the da fee.
        let tx = Transaction {
            tx_hash,
            content: EthereumDelayed(transaction),
        };

        let transactions: Vec<Transaction> = vec![tx];

        store_blueprints(&mut base, vec![blueprint(transactions)]);

        let sender = H160::from_str("05f32b3cc3888453ff71b01135b34ff8e41263f2").unwrap();
        set_balance(
            rk.eth_accounts_mut(),
            &sender,
            U256::from(1_000_000_000_000_000_000u64),
        );

        drop(rk);
        drop(base);
        let bk = load_keyspaces(&mut host).unwrap();
        produce(
            &mut host,
            bk,
            &dummy_tezosx_config(SpecId::default()),
            &mut dummy_configuration(),
            None,
            None,
        )
        .expect("The block production failed.");
        let rk = RuntimeKeyspaces::init(&mut host).unwrap();

        // See address at https://www.multicall3.com/ on in the github repository linked above
        let expected_created_contract =
            H160::from_str("0xcA11bde05977b3631167028862bE2a173976CA11").unwrap();

        let receipt = read_transaction_receipt(rk.evm_world_state(), &tx_hash)
            .expect("Should have found receipt");
        assert_eq!(TransactionStatus::Success, receipt.status);
        assert_eq!(Some(expected_created_contract), receipt.contract_address);
    }

    #[test]
    // Regression test for L2-1407 / F-1357: a forced-inclusion (delayed) type-4
    // transaction whose authorization list is present but empty must NOT abort
    // block production. Validation rejects the shape as an invalid
    // transaction (`Validity::InvalidRevm`), which is skipped without a
    // receipt and does not consume the nonce, so the forced blueprint stays
    // valid.
    fn test_delayed_empty_eip7702_authorization_list_does_not_abort_block() {
        let mut host = MockKernelHost::default();
        let mut base = load_base(&mut host).unwrap();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        crate::storage::store_minimum_base_fee_per_gas(
            rk.evm_world_state_mut(),
            &DUMMY_BASE_FEE_PER_GAS.into(),
        )
        .unwrap();

        let tx_hash = [0; TRANSACTION_HASH_SIZE];

        // Injected through the delayed inbox: a delayed transaction cannot be
        // dropped by the sequencer, so its failure must never revert the
        // blueprint.
        let poison_tx = Transaction {
            tx_hash,
            content: EthereumDelayed(dummy_eip7702_empty_authorization_list_tx()),
        };
        // Same nonce as the poison transaction, which must not consume it.
        let valid_tx_hash = [1; TRANSACTION_HASH_SIZE];
        let valid_tx = Transaction {
            tx_hash: valid_tx_hash,
            content: Ethereum(dummy_eth_transaction_zero()),
        };

        store_blueprints(&mut base, vec![blueprint(vec![poison_tx, valid_tx])]);

        let sender = dummy_eth_caller();
        set_balance(
            rk.eth_accounts_mut(),
            &sender,
            U256::from(1_000_000_000_000_000_000u64),
        );
        store_block_fees(rk.evm_world_state_mut(), &dummy_block_fees()).unwrap();

        // The block must be produced despite the poison transaction.
        drop(rk);
        drop(base);
        let bk = load_keyspaces(&mut host).unwrap();
        produce(
            &mut host,
            bk,
            &dummy_tezosx_config(SpecId::default()),
            &mut dummy_configuration(),
            None,
            None,
        )
        .expect("Block production must not be aborted by a delayed transaction");
        let rk = RuntimeKeyspaces::init(&mut host).unwrap();

        // The poison transaction is skipped as invalid: it leaves no receipt.
        assert!(
            read_transaction_receipt_status(rk.evm_world_state(), &tx_hash).is_err(),
            "The poison delayed transaction must be skipped without a receipt"
        );

        // The block is produced: the next transaction is applied.
        let status =
            read_transaction_receipt_status(rk.evm_world_state(), &valid_tx_hash)
                .expect("The next transaction should have a receipt");
        assert_eq!(TransactionStatus::Success, status);
    }

    #[test]
    fn uncomputable_fee_settlement_reverts_the_block() {
        let mut host = MockKernelHost::default();
        let mut base = load_base(&mut host).unwrap();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();

        let tx_hash = [0; TRANSACTION_HASH_SIZE];
        let transactions = vec![Transaction {
            tx_hash,
            content: EthereumDelayed(dummy_eth_transaction_zero()),
        }];
        store_blueprints(&mut base, vec![blueprint(transactions)]);

        set_balance(
            rk.eth_accounts_mut(),
            &dummy_eth_caller(),
            U256::from(10000000000000000000u64),
        );
        let zero_base_fee =
            BlockFees::new(U256::zero(), U256::zero(), U256::from(DUMMY_DA_FEE));
        store_block_fees(rk.evm_world_state_mut(), &zero_base_fee).unwrap();
        drop(rk);
        drop(base);

        let chain_config = TezosXChainConfig::create_config(
            DUMMY_CHAIN_ID,
            EvmLimits {
                minimum_base_fee_per_gas: U256::zero(),
                ..EvmLimits::default()
            },
            SpecId::default(),
            ExperimentalFeatures::default(),
            DebugFeatures::default(),
            ChainId::try_from_bytes(&1u32.to_le_bytes()).unwrap(),
        );
        let bk = load_keyspaces(&mut host).unwrap();
        let computation = produce(
            &mut host,
            bk,
            &chain_config,
            &mut dummy_configuration(),
            None,
            None,
        )
        .expect("A failed block is reverted, not propagated");

        assert_eq!(ComputationResult::RebootNeeded, computation);
        let rk = RuntimeKeyspaces::init(&mut host).unwrap();
        assert!(read_current_number(rk.common_world_state()).is_err());
        assert!(read_transaction_receipt_status(rk.evm_world_state(), &tx_hash).is_err());
    }

    // Comment out `ignore` when resigning the dummy transactions
    #[test]
    #[ignore = "Only run when re-signing required"]
    fn resign() {
        println!("Dummy eth transactions");
        // corresponding caller's address is 0xf95abdf6ede4c3703e0e9453771fbee8592d31e9
        let private_key =
            "e922354a3e5902b5ac474f3ff08a79cff43533826b8f451ae2190b65a9d26158";

        let zero = dummy_eth_transaction_zero();
        let one = dummy_eth_transaction_one();

        let zero_resigned = zero.sign_transaction(private_key.to_string()).unwrap();
        let one_resigned = one.sign_transaction(private_key.to_string()).unwrap();

        assert_eq!(zero, zero_resigned);
        assert_eq!(one, one_resigned);
    }

    #[test]
    // Test if a valid transaction is producing a receipt with a success status
    fn test_type_propagation() {
        let mut host = MockKernelHost::default();
        let mut base = load_base(&mut host).unwrap();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        crate::storage::store_minimum_base_fee_per_gas(
            rk.evm_world_state_mut(),
            &DUMMY_BASE_FEE_PER_GAS.into(),
        )
        .unwrap();

        let tx_hash = [0; TRANSACTION_HASH_SIZE];
        let tx_hash_eip1559 = [1; TRANSACTION_HASH_SIZE];
        let tx_hash_eip2930 = [2; TRANSACTION_HASH_SIZE];

        let valid_tx = Transaction {
            tx_hash,
            content: Ethereum(make_dummy_transaction(0, TransactionType::Legacy)),
        };

        let valid_tx_eip1559 = Transaction {
            tx_hash: tx_hash_eip1559,
            content: Ethereum(make_dummy_transaction(1, TransactionType::Eip1559)),
        };

        let valid_tx_eip2930 = Transaction {
            tx_hash: tx_hash_eip2930,
            content: Ethereum(make_dummy_transaction(2, TransactionType::Eip2930)),
        };

        let transactions: Vec<Transaction> =
            vec![valid_tx, valid_tx_eip1559, valid_tx_eip2930];
        store_blueprints(&mut base, vec![blueprint(transactions)]);

        let sender = dummy_eth_caller();
        set_balance(
            rk.eth_accounts_mut(),
            &sender,
            U256::from(1_000_000_000_000_000_000u64),
        );
        store_block_fees(rk.evm_world_state_mut(), &dummy_block_fees()).unwrap();

        drop(rk);
        drop(base);
        let bk = load_keyspaces(&mut host).unwrap();
        produce(
            &mut host,
            bk,
            &dummy_tezosx_config(SpecId::default()),
            &mut dummy_configuration(),
            None,
            None,
        )
        .expect("The block production failed.");
        let rk = RuntimeKeyspaces::init(&mut host).unwrap();

        let receipt = read_transaction_receipt(rk.evm_world_state(), &tx_hash)
            .expect("Should have found receipt");
        assert_eq!(receipt.type_, TransactionType::Legacy);

        let receipt_eip1559 =
            read_transaction_receipt(rk.evm_world_state(), &tx_hash_eip1559)
                .expect("Should have found receipt");
        assert_eq!(receipt_eip1559.type_, TransactionType::Eip1559);

        let receipt_eip2930 =
            read_transaction_receipt(rk.evm_world_state(), &tx_hash_eip2930)
                .expect("Should have found receipt");
        assert_eq!(receipt_eip2930.type_, TransactionType::Eip2930);
    }

    #[test]
    fn test_tezos_x_upgrade_tez_protocol() {
        fn read_protocol_and_next_protocol(tez_block: &[u8]) -> (Protocol, Protocol) {
            let rlp = rlp::Rlp::new(tez_block);
            let protocol: Protocol = rlp.val_at(5).unwrap();
            let next_protocol: Protocol = rlp.val_at(6).unwrap();
            (protocol, next_protocol)
        }

        let mut host = MockKernelHost::default();
        let mut base = load_base(&mut host).unwrap();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();

        let chain_config = {
            let (host, base) = (rk.host_mut(), &mut base);
            dummy_tezosx_config_with_tezos_runtime(host, base)
        };
        let mut config = dummy_configuration();

        // The oldest still-supported protocol upgrading to the target one.
        let previous_protocol = INITIAL_PROTOCOL;
        let current_protocol = TARGET_TEZOS_PROTOCOL;
        assert_ne!(
            previous_protocol, current_protocol,
            "the test needs two distinct protocols to observe an upgrade"
        );

        // Store a TezBlockHeader with next_protocol set to the previous
        // protocol to simulate that the previous block was produced from
        // a kernel whose protocol is the previous one.
        let header = TezBlockHeader {
            hash: H256(*TezBlock::genesis_block_hash()),
            next_protocol: previous_protocol,
        };
        store_current_tez_block_header(rk.tez_world_state_mut(), &header).unwrap();

        // First block: protocol = previous (from stored header),
        // next_protocol = current (TARGET_TEZOS_PROTOCOL)
        store_blueprints(&mut base, vec![blueprint(vec![])]);
        store_block_fees(rk.evm_world_state_mut(), &dummy_block_fees()).unwrap();

        drop(rk);
        drop(base);
        let bk = load_keyspaces(&mut host).unwrap();
        produce(&mut host, bk, &chain_config, &mut config, None, None)
            .expect("The block production should have succeeded.");
        let rk = RuntimeKeyspaces::init(&mut host).unwrap();
        drop(rk);
        let bk = load_keyspaces(&mut host).unwrap();
        let computation = produce(&mut host, bk, &chain_config, &mut config, None, None)
            .expect("The block production should have succeeded.");
        let mut base = load_base(&mut host).unwrap();
        let rk = RuntimeKeyspaces::init(&mut host).unwrap();
        assert_eq!(ComputationResult::Finished, computation);

        let block = read_tez_current_block(rk.tez_world_state()).unwrap();
        let (protocol, next_protocol) = read_protocol_and_next_protocol(&block);
        assert_eq!(protocol, previous_protocol);
        assert_eq!(next_protocol, current_protocol);

        // Second block: both protocol and next_protocol should be current
        store_inbox_blueprint_by_number(&mut base, blueprint(vec![]), U256::from(1))
            .expect("Should have stored blueprint");

        drop(rk);
        drop(base);
        let bk = load_keyspaces(&mut host).unwrap();
        produce(&mut host, bk, &chain_config, &mut config, None, None)
            .expect("The block production should have succeeded.");
        let rk = RuntimeKeyspaces::init(&mut host).unwrap();
        drop(rk);
        let bk = load_keyspaces(&mut host).unwrap();
        let computation = produce(&mut host, bk, &chain_config, &mut config, None, None)
            .expect("The block production should have succeeded.");
        let rk = RuntimeKeyspaces::init(&mut host).unwrap();
        assert_eq!(ComputationResult::Finished, computation);

        let block = read_tez_current_block(rk.tez_world_state()).unwrap();
        let (protocol, next_protocol) = read_protocol_and_next_protocol(&block);
        assert_eq!(protocol, current_protocol);
        assert_eq!(next_protocol, current_protocol);
    }

    #[test]
    fn test_can_fit_in_reboot_tezos_operation() {
        // Test that can_fit_in_reboot accounts for the gas of Tezos
        // operations.  Before the fix, TezosXChainConfig::can_fit_in_reboot
        // returned Ok(true) for all Tezos operations regardless of gas,
        // so this test would see Finished instead of RebootNeeded.

        let mut host = MockKernelHost::default();
        let mut base = load_base(&mut host).unwrap();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let registry = RegistryImpl::default();
        let block_constants = first_block(&mut rk, &base);

        // Build a Tezos reveal operation with gas_limit = 500.
        let reveal = make_reveal_operation(1, 1, 500, 0, bootstrap1());
        let tx_hash = reveal.hash().unwrap().into();
        let tezos_op = TezlinkOperation {
            tx_hash,
            content: TezlinkContent::Tezos(reveal),
        };
        let tezos_tx = TezosXTransaction::Tezos(tezos_op);

        let transactions = vec![tezos_tx].into();
        let mut block_in_progress = BlockInProgress::new(
            U256::from(1),
            transactions,
            block_constants
                .evm_runtime_block_constants
                .block_fees
                .base_fee_per_gas(),
        );

        // Fill the run's gas to just below the reboot limit so that
        // the Tezos operation's converted gas pushes it over.
        let limits = EvmLimits::default();
        let cumulative_gas_in_run = max_gas_per_reboot(&limits) - 1;
        rk.host_mut().add_execution_gas(cumulative_gas_in_run);

        let chain_config = {
            let (host, base) = (rk.host_mut(), &mut base);
            dummy_tezosx_config_with_tezos_runtime(host, base)
        };

        let result = in_block(&mut rk, |scope| {
            compute(
                scope,
                &registry,
                &chain_config,
                &mut block_in_progress,
                &block_constants,
                None,
                None,
                false,
            )
        })
        .expect("compute should succeed");

        assert_eq!(
            result,
            BlockInProgressComputationResult::RebootNeeded,
            "Tezos operation should not fit when gas is nearly exhausted"
        );
    }

    fn genesis_block_header() -> BlockHeader<ChainHeader> {
        BlockHeader {
            blueprint_header: BlueprintHeader {
                number: U256::zero(),
                timestamp: Timestamp::from(0),
            },
            chain_header: ChainHeader::Eth(EVMBlockHeader::genesis_header()),
        }
    }

    /// Makes sure that recording a promoted block flushes, once each, the
    /// message left in the live queue before the block and the message that
    /// the block queued in its safe copy.
    #[test]
    fn record_flushes_the_promoted_queue() {
        let mut host = MockKernelHost::default();
        let level = host.host.level();
        let mut base = load_base(&mut host).unwrap();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        queue_outbox_message(&mut rk, message(vec![0])).unwrap();
        let mut safe_rk = rk.start_safe().unwrap();
        queue_outbox_message(&mut safe_rk, message(vec![1])).unwrap();
        let safe_keyspaces = safe_rk.into_keyspaces().unwrap();
        rk.promote_from(safe_keyspaces).unwrap();

        record_applied_block(
            &mut rk,
            &mut base,
            genesis_block_header(),
            &mut dummy_configuration(),
            vec![],
        )
        .unwrap();

        assert_eq!(
            rk.host_mut()
                .unprefixed_mut()
                .unwrap()
                .host
                .outbox_at(level),
            vec![output(0), output(1)]
        );
    }

    /// Makes sure that a failed flush does not fail the record of a block,
    /// and that the record deletes the delayed transactions of the block from
    /// the delayed inbox.
    #[test]
    fn failed_flush_cleans_the_delayed_inbox() {
        let mut host = MockKernelHost::default();
        let mut bk = load_keyspaces(&mut host).unwrap();
        let mut delayed_inbox = DelayedInbox::from_base(bk.base()).unwrap();
        let tx = Transaction {
            tx_hash: [7; TRANSACTION_HASH_SIZE],
            content: EthereumDelayed(dummy_eth_gen_transaction(
                0,
                TransactionType::Eip1559,
            )),
        };
        delayed_inbox
            .save_transaction(
                &mut bk,
                tx.clone().into(),
                Timestamp::from(0i64),
                0,
                &CommonConfig::default(),
            )
            .unwrap();
        let mut base = bk.into_base();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        // The metadata counts one message that the queue does not hold: the
        // flush fails on it.
        let meta_key = Key::from_static(b"/__outbox_queue/meta");
        rk.common_world_state_mut()
            .set(&meta_key, [0, 0, 0, 0, 1, 0, 0, 0])
            .unwrap();
        let mut config = Configuration {
            mode: ConfigurationMode::Sequencer(SequencerConfig {
                delayed_bridge: ContractKt1Hash::from_base58_check(
                    "KT18amZmM5W7qDWVt2pH6uj7sCEd3kbzLrHT",
                )
                .unwrap(),
                delayed_inbox: Box::new(delayed_inbox),
                sequencer: PublicKey::from_b58check(
                    "edpkuDMUm7Y53wp4gxeLBXuiAhXZrLn8XB1R83ksvvesH8Lp8bmCfK",
                )
                .unwrap(),
                dal: None,
                max_blueprint_lookahead_in_seconds: 0,
            }),
            ..dummy_configuration()
        };

        record_applied_block(
            &mut rk,
            &mut base,
            genesis_block_header(),
            &mut config,
            vec![tx.tx_hash],
        )
        .unwrap();

        assert_eq!(
            rk.common_world_state().get(&meta_key),
            Some(vec![0, 0, 0, 0, 1, 0, 0, 0])
        );
        let ConfigurationMode::Sequencer(SequencerConfig { delayed_inbox, .. }) =
            &config.mode
        else {
            panic!("the configuration is in sequencer mode")
        };
        assert!(delayed_inbox
            .find_transaction(&base, tx.tx_hash.into())
            .unwrap()
            .is_none());
    }

    fn get_tezos_account_info(
        tez_accounts: &impl tezos_smart_rollup_keyspace::KeySpace,
        pub_key_hash: &PublicKeyHash,
    ) -> Result<
        Option<tezos_execution::account_storage::TezosAccountInfo>,
        tezosx_types::TezosXRuntimeError,
    > {
        use tezos_execution::account_storage::{
            get_tezos_account_info_at, key_to_tezos_account,
        };
        Ok(get_tezos_account_info_at(
            tez_accounts,
            &key_to_tezos_account(pub_key_hash)?,
        )?)
    }

    fn set_tezos_account_info(
        tez_accounts: &mut impl tezos_smart_rollup_keyspace::KeySpace,
        pub_key_hash: &PublicKeyHash,
        info: tezos_execution::account_storage::TezosAccountInfo,
    ) -> Result<(), tezosx_types::TezosXRuntimeError> {
        use tezos_execution::account_storage::{
            key_to_tezos_account, set_tezos_account_info_at,
        };
        Ok(set_tezos_account_info_at(
            tez_accounts,
            &key_to_tezos_account(pub_key_hash)?,
            info,
        )?)
    }

    #[test]
    fn test_delayed_eip7702_creation_does_not_abort_block() {
        let mut host = MockKernelHost::default();
        let mut base = load_base(&mut host).unwrap();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        crate::storage::store_minimum_base_fee_per_gas(
            rk.evm_world_state_mut(),
            &DUMMY_BASE_FEE_PER_GAS.into(),
        )
        .unwrap();

        let tx_hash = [0; TRANSACTION_HASH_SIZE];
        let poison_tx = Transaction {
            tx_hash,
            content: EthereumDelayed(dummy_eip7702_creation_tx()),
        };
        // Same nonce as the poison transaction, which must not consume it.
        let valid_tx_hash = [1; TRANSACTION_HASH_SIZE];
        let valid_tx = Transaction {
            tx_hash: valid_tx_hash,
            content: Ethereum(dummy_eth_transaction_zero()),
        };

        store_blueprints(&mut base, vec![blueprint(vec![poison_tx, valid_tx])]);

        let sender = dummy_eth_caller();
        set_balance(
            rk.eth_accounts_mut(),
            &sender,
            U256::from(1_000_000_000_000_000_000u64),
        );
        store_block_fees(rk.evm_world_state_mut(), &dummy_block_fees()).unwrap();

        drop(rk);
        drop(base);
        let bk = load_keyspaces(&mut host).unwrap();
        produce(
            &mut host,
            bk,
            &dummy_tezosx_config(SpecId::default()),
            &mut dummy_configuration(),
            None,
            None,
        )
        .expect("The block production failed.");
        let rk = RuntimeKeyspaces::init(&mut host).unwrap();

        assert!(
            read_transaction_receipt_status(rk.evm_world_state(), &tx_hash).is_err(),
            "The poison delayed transaction must be skipped without a receipt"
        );
        // The block is produced: the next transaction is applied.
        let status =
            read_transaction_receipt_status(rk.evm_world_state(), &valid_tx_hash)
                .expect("The next transaction should have a receipt");
        assert_eq!(TransactionStatus::Success, status);
    }
}
