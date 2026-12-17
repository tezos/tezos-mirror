// SPDX-FileCopyrightText: 2023 Marigold <contact@marigold.dev>
// SPDX-FileCopyrightText: 2023, 2025-2026 Functori <contact@functori.com>
// SPDX-FileCopyrightText: 2022-2024 TriliTech <contact@trili.tech>
// SPDX-FileCopyrightText: 2023 Nomadic Labs <contact@nomadic-labs.com>
// SPDX-FileCopyrightText: 2023-2024 PK Lab <contact@pklab.io>
//
// SPDX-License-Identifier: MIT

use alloy_sol_types::{sol, SolCall};
use evm_inspectors::TracerInput;
use primitive_types::{H160, U256};
use revm::context::result::ExecutionResult as EvmExecutionResult;
use revm::primitives::hardfork::SpecId;
use revm::primitives::{Address, Bytes, B256};
use revm_etherlink::helpers::legacy::{
    access_list_to_revm, alloy_to_h160, FaDeposit, FaDepositWithProxy,
};
use revm_etherlink::precompiles::constants::{
    FA_BRIDGE_SOL_ADDR, FA_DEPOSIT_EXECUTION_COST, FEED_DEPOSIT_ADDR,
    XTZ_BRIDGE_SOL_ADDR, XTZ_DEPOSIT_EXECUTION_COST,
};
use revm_etherlink::precompiles::send_outbox_message::{
    FastWithdrawalInterface, RouterInterface, Withdrawal,
};
use revm_etherlink::storage::block_scope::BlockScope;
use revm_etherlink::storage::world_state_handler::StorageAccount;
use revm_etherlink::{
    helpers::legacy::{alloy_to_wei, h160_to_alloy, u256_to_alloy, wei_to_alloy},
    ExecutionOutcome, TransactionOrigin,
};
use revm_etherlink::{GasData, RevmTxRefusal, TxValidation};
use tezos_ethereum::block::{BlockConstants, BlockFees};
use tezos_ethereum::transaction::{
    TransactionHash, TransactionObject, TransactionType, TRANSACTION_HASH_SIZE,
};
use tezos_ethereum::tx_common::{
    signed_authorization, AuthorizationList, EthereumTransactionCommon,
};
use tezos_evm_logging::{log, tracing::instrument, Level::*};
use tezos_evm_runtime::runtime_keyspaces::RuntimeKeyspaces;
use tezos_smart_rollup::outbox::OutboxMessage;
use tezos_smart_rollup_keyspace::{KeySpace, KeySpaceLoader};
use tezos_tezlink::block::AppliedOperation;
use tezos_tezlink::operation_result::{
    ApplyOperationError, ContentResult, OperationDataAndMetadata, OperationResultSum,
};
use tezos_tracing::trace_kernel;
use tezosx_interfaces::{Registry, RuntimeId};
use tezosx_journal::{CracId, TezosXJournal};
use tezosx_token::{EvmHolder, Giver, Receiver, Token};
use tezosx_types::Wei;

use crate::bridge::{apply_tezosx_xtz_deposit, Deposit};
use crate::chains::{
    michelson_milligas_to_evm_gas, DebugFeatures, EvmLimits, TezlinkBlockConstants,
};
use crate::error::Error;
use crate::fees::{tx_execution_gas_limit, FeeUpdates};
use crate::journal;
use crate::outbox_queue::{queue_outbox_message, OutboxQueueError};
use crate::transaction::{Transaction, TransactionContent};

pub struct TransactionReceiptInfo {
    pub tx_hash: TransactionHash,
    pub index: u32,
    pub execution_outcome: ExecutionOutcome,
    pub caller: H160,
    pub to: Option<H160>,
    pub effective_gas_price: U256,
    pub type_: TransactionType,
    /// The gas reported in the receipt of the transaction.
    pub overall_gas_used: U256,
    /// The gas the transaction adds to the gas used by its block, DA fee
    /// included.
    pub block_gas_used: U256,
    /// The execution gas of the transaction before refunds, which counts
    /// towards the host execution budget and the base fee backlog.
    pub block_execution_gas_used: u64,
}

#[inline(always)]
#[allow(clippy::too_many_arguments)]
fn make_receipt_info(
    tx_hash: TransactionHash,
    index: u32,
    execution_outcome: ExecutionOutcome,
    caller: H160,
    to: Option<H160>,
    effective_gas_price: U256,
    type_: TransactionType,
    overall_gas_used: U256,
    block_gas_used: U256,
    block_execution_gas_used: u64,
) -> TransactionReceiptInfo {
    TransactionReceiptInfo {
        tx_hash,
        index,
        execution_outcome,
        caller,
        to,
        effective_gas_price,
        type_,
        overall_gas_used,
        block_gas_used,
        block_execution_gas_used,
    }
}

#[inline(always)]
fn make_object(
    block_number: U256,
    transaction: Transaction,
    from: H160,
    index: u32,
    fee_updates: &FeeUpdates,
) -> Result<TransactionObject, anyhow::Error> {
    let (gas, gas_price) = match &transaction.content {
        TransactionContent::Ethereum(e) | TransactionContent::EthereumDelayed(e) => {
            (e.gas_limit_with_fees().into(), e.max_fee_per_gas)
        }
        TransactionContent::Deposit(_) | TransactionContent::FaDeposit(_) => {
            // The gas and gas_price fields of the operation object
            // represent the gas limit and max fee per gas of the
            // input transaction; since deposits and FA deposits are
            // crafted ex nihilo, we don't have a gas limit nor a max
            // fee per gas in these cases. For lack of a better
            // alternative, we put the used gas and the actual gas
            // price instead.
            (fee_updates.overall_gas_used, fee_updates.overall_gas_price)
        }
        TransactionContent::TezosDelayed(_) => {
            // Gas and gas price are not yet part of the Michelson
            // runtime cost model.
            (fee_updates.overall_gas_used, fee_updates.overall_gas_price)
        }
    };

    let hash = transaction.tx_hash;
    let nonce = transaction.nonce();
    let to = transaction.to()?;
    let value = transaction.value();
    let signature = transaction.signature();

    Ok(TransactionObject {
        block_number,
        from,
        gas,
        gas_price,
        hash,
        input: transaction.data(),
        nonce,
        to,
        index,
        value,
        signature,
    })
}

#[derive(Debug, PartialEq)]
pub enum Validity {
    Valid(H160, u64),
    InvalidChainId,
    InvalidSignature,
    InvalidNonce,
    InvalidPrePay,
    InvalidCode,
    InvalidMaxBaseFee,
    InvalidNotEnoughGasForFees,
    /// REVM would refuse the transaction before executing it.
    InvalidRevm(RevmTxRefusal),
}

// TODO: https://gitlab.com/tezos/tezos/-/issues/6812
//       arguably, effective_gas_price should be set on EthereumTransactionCommon
//       directly - initialised when constructed.
#[instrument(skip_all)]
pub fn is_valid_ethereum_transaction_common(
    eth_accounts: &mut impl KeySpace,
    transaction: &EthereumTransactionCommon,
    block_constant: &BlockConstants,
    effective_gas_price: U256,
    // See `TransactionContent::da_fee`.
    da_fee: Wei,
    limits: &EvmLimits,
) -> Result<Validity, Error> {
    // Chain id is correct.
    if transaction.chain_id.is_some()
        && Some(block_constant.chain_id) != transaction.chain_id
    {
        log!(Benchmarking, "Transaction status: ERROR_CHAINID");
        return Ok(Validity::InvalidChainId);
    }

    // ensure that the user was willing to at least pay the base fee
    if transaction.max_fee_per_gas < block_constant.base_fee_per_gas() {
        log!(Benchmarking, "Transaction status: ERROR_MAX_BASE_FEE");
        return Ok(Validity::InvalidMaxBaseFee);
    }

    // The transaction signature is valid.
    let caller = match transaction.caller() {
        Ok(caller) => caller,
        Err(_err) => {
            log!(Benchmarking, "Transaction status: ERROR_SIGNATURE.");
            // Transaction with undefined caller are ignored, i.e. the caller
            // could not be derived from the signature.
            return Ok(Validity::InvalidSignature);
        }
    };

    let account = StorageAccount::from_address(&h160_to_alloy(&caller))?;
    let info = account.info(eth_accounts)?;

    // The transaction nonce is valid.
    if info.nonce != transaction.nonce {
        log!(Benchmarking, "Transaction status: ERROR_NONCE.");
        return Ok(Validity::InvalidNonce);
    };

    // The sender account balance contains at least the cost.
    let total_gas_limit = U256::from(transaction.gas_limit_with_fees());
    let cost = Wei::from_u256(total_gas_limit.saturating_mul(effective_gas_price));
    // The sender can afford the max gas fee he set, see EIP-1559
    let max_fee =
        Wei::from_u256(total_gas_limit.saturating_mul(transaction.max_fee_per_gas));
    let balance = alloy_to_wei(&info.balance);

    if balance < cost || balance < max_fee {
        log!(Benchmarking, "Transaction status: ERROR_PRE_PAY.");
        return Ok(Validity::InvalidPrePay);
    }

    if let Some(code) = revm_etherlink::storage::code::CodeStorage::new(&info.code_hash)?
        .get_code(eth_accounts)?
    {
        // The sender does not have code (EIP-3607) or isn't an EIP-7702 authorized account.
        if !code.is_empty()
            && !code.original_byte_slice().starts_with(&[0xef, 0x01, 0x00])
        {
            log!(Benchmarking, "Transaction status: ERROR_CODE.");
            return Ok(Validity::InvalidCode);
        }
    }

    // check that enough gas is provided to cover fees
    let Ok(gas_limit) =
        tx_execution_gas_limit(transaction, &block_constant.block_fees, da_fee)
    else {
        log!(Benchmarking, "Transaction status: ERROR_GAS_FEE.");
        return Ok(Validity::InvalidNotEnoughGasForFees);
    };
    let capped_gas_limit = u64::min(gas_limit, limits.maximum_gas_limit);

    // Replay REVM's own validation with the exact inputs the run will
    // get, so a transaction REVM refuses is dropped here, before the DA
    // fee is charged and the journal is opened, instead of aborting the
    // block. The run validates again; the duplication is accepted to
    // keep the refusal path free of any state to undo.
    // The DA fee is debited before the run (see
    // `apply_ethereum_transaction_common`). `InvalidPrePay` above ensures it
    // does not exceed the balance.
    let balance_for_execution = info.balance.saturating_sub(wei_to_alloy(da_fee));
    let gas_data = revm_gas_data(
        capped_gas_limit,
        effective_gas_price,
        limits.maximum_gas_limit,
    )?;
    if let TxValidation::Refused(refusal) = revm_etherlink::validate_user_transaction(
        block_constant,
        h160_to_alloy(&caller),
        transaction.to.as_ref().map(h160_to_alloy),
        Bytes::from(transaction.data.clone()),
        &gas_data,
        u256_to_alloy(&transaction.value),
        info.nonce,
        balance_for_execution,
        access_list_to_revm(transaction.access_list.clone()),
        transaction
            .authorization_list
            .clone()
            .map(signed_authorization),
    )
    .map_err(Error::InvalidRunTransaction)?
    {
        log!(
            Benchmarking,
            "Transaction status: ERROR_REVM_VALIDATION ({refusal})."
        );
        return Ok(Validity::InvalidRevm(refusal));
    }

    Ok(Validity::Valid(caller, capped_gas_limit))
}

/// Result of executing an Ethereum transaction.
pub struct EthereumTransactionResult {
    pub caller: H160,
    pub execution_outcome: ExecutionOutcome,
    /// CRAC receipts for Michelson operations triggered during this EVM tx.
    pub crac_receipts: Vec<AppliedOperation>,
}

/// Enum distinguishing between Ethereum and Tezos transaction results.
pub enum RuntimeTransactionResult {
    Ethereum(EthereumTransactionResult),
    Tezos {
        op: AppliedOperation,
        etherlink_withdrawals: Vec<Withdrawal>,
        cross_runtime_effects: Vec<CrossRuntimeEffect>,
        /// Total milligas consumed by the batch (from gas tracker).
        consumed_milligas: u64,
    },
}

/// Extract cross-runtime side effects accumulated in the journal
/// during a Michelson transaction that may have CRACed into EVM.
///
/// Returns an EVM effect iff at least one crossing was recorded,
/// read-only `staticcall_evm` crossings included, so every op that
/// crossed into the EVM runtime is mirrored by a fake tx.
pub fn extract_cross_runtime_effects(
    journal: &mut TezosXJournal,
    consumed_milligas: u64,
    block_constants: &TezlinkBlockConstants,
) -> Vec<CrossRuntimeEffect> {
    let mut effects = Vec::new();

    if let Some(tx_info) = journal.evm.take_crac_data() {
        let tx_hash = journal.evm.tx_hash().0;
        let logs = std::mem::take(&mut journal.evm.inner.logs);

        effects.push(CrossRuntimeEffect::Evm(EvmCracEffect {
            tx_hash,
            logs,
            source: H160(*tx_info.source.0),
            gas_used: U256::from(michelson_milligas_to_evm_gas(
                consumed_milligas,
                block_constants.michelson_to_evm_gas_multiplier,
            )),
        }));
    }

    effects
}

/// Drain CRAC receipts from the journal, merging all CRACs from the same
/// EVM transaction into a single manager operation.
///
/// All CRAC sub-calls within one EVM transaction share one CRAC-ID and
/// therefore produce a single top-level Michelson operation with all
/// internal operations merged.  Each frame retains its own begin/end
/// marker pair so indexers can bracket individual frames inside the
/// merged op.
///
/// Both successful and failed receipts must be merged: failed receipts
/// alone (e.g. several `try { CRAC(); } catch {}` blocks all reverting on
/// the Michelson side) are otherwise emitted as separate top-level
/// operations, breaking the one-top-level-per-crac_id invariant.
///
/// Receipts carry a monotonic sequence number assigned at push time
/// (shared across the pending and failed lists), so sorting by that
/// sequence recovers the original execution order regardless of which
/// list each receipt landed in.  This matters when an EVM transaction
/// interleaves the two kinds, e.g.
/// `try { CRAC_1 } catch {}; CRAC_2; try { CRAC_3 } catch {}`:
/// without the sort, a merged operation would expose internals in
/// bucket order (failed first) rather than execution order, and
/// `renumber_nonces` would then assign nonces to internals out of
/// order as well.
pub fn drain_pending_crac_receipts(journal: &mut TezosXJournal) -> Vec<AppliedOperation> {
    // Tri-state captured before draining so the merged top-level
    // status can be reconciled below.  `has_applied` reflects CRACs
    // currently still Applied (pending list); `has_failed` reflects
    // CRACs that hit a Michelson-side failure; receipts in the
    // backtracked list contribute neither flag — they record what
    // was attempted but rolled back via an EVM revert.
    let has_applied = !journal.michelson.pending_crac_receipts.is_empty();
    let has_failed = !journal.michelson.failed_crac_receipts.is_empty();

    let mut all = std::mem::take(&mut journal.michelson.failed_crac_receipts);
    all.extend(std::mem::take(
        &mut journal.michelson.backtracked_crac_receipts,
    ));
    all.extend(std::mem::take(&mut journal.michelson.pending_crac_receipts));
    all.sort_by_key(|(seq, _)| *seq);

    let mut iter = all.into_iter().map(|(_, receipt)| receipt);
    let Some(mut merged) = iter.next() else {
        return Vec::new();
    };
    for other in iter {
        merge_crac_internals(&mut merged, other);
    }
    // `merge_crac_internals` only touches internals — the top-level
    // `ContentResult` is inherited from the first-executed receipt.
    // Reconcile so the merged top-level reflects the EVM tx's overall
    // CRAC outcome and respects the L1 invariant that internals under
    // a Failed top-level must be Backtracked/Failed/Skipped:
    //
    //   has_applied                       → Applied (force).
    //   else has_failed                   → Failed  (force, even if
    //                                       first-by-seq was a
    //                                       Backtracked-on-revert
    //                                       receipt).
    //   else (all entries Backtracked)    → keep the inherited
    //                                       Backtracked top-level
    //                                       (no-op).
    if has_applied {
        force_top_level_applied(&mut merged);
    } else if has_failed {
        force_top_level_failed(&mut merged);
    }
    vec![merged]
}

/// Overwrite the top-level `ContentResult` of a merged CRAC receipt with
/// `Applied`, preserving the synthetic handler→alias transfer shape.
/// Called after merging when at least one successful CRAC participated,
/// to avoid the L1-invalid combination of `Applied` internals under a
/// `Failed` parent.  Individual internals keep their own statuses.
///
/// The success shape is shared with `build_crac_receipt` via
/// `tezosx_tezos_runtime::crac_top_level_applied_result` so the two
/// producers cannot drift.
fn force_top_level_applied(receipt: &mut AppliedOperation) {
    let OperationDataAndMetadata::OperationWithMetadata(ref mut batch) =
        receipt.op_and_receipt;
    // A merged CRAC receipt is always a single-op batch (every CRAC
    // receipt is built that way by `build_crac_receipt` /
    // `build_failed_crac_receipt`, and merging only rewrites internals).
    debug_assert_eq!(batch.operations.len(), 1);
    if let Some(op) = batch.operations.first_mut() {
        if let OperationResultSum::Transfer(ref mut result) = op.receipt {
            if !matches!(result.result, ContentResult::Applied(_)) {
                result.result = tezosx_tezos_runtime::crac_top_level_applied_result();
            }
        }
    }
}

/// Overwrite the top-level `ContentResult` of a merged CRAC receipt
/// with `Failed`.  Mirror of `force_top_level_applied` for the case
/// where no currently-Applied CRAC contributed to the merge but at
/// least one Michelson-side failure did and the seq-first receipt
/// happens to be a Backtracked-on-revert one — without this, the
/// inherited Backtracked top-level would understate the EVM tx's
/// actual outcome (a CRAC failure surfaced).
///
/// The failed shape is shared with `build_failed_crac_receipt` via
/// `tezosx_tezos_runtime::crac_top_level_failed_result` so the two
/// producers cannot drift.
fn force_top_level_failed(receipt: &mut AppliedOperation) {
    let OperationDataAndMetadata::OperationWithMetadata(ref mut batch) =
        receipt.op_and_receipt;
    debug_assert_eq!(batch.operations.len(), 1);
    if let Some(op) = batch.operations.first_mut() {
        if let OperationResultSum::Transfer(ref mut result) = op.receipt {
            if !matches!(result.result, ContentResult::Failed(_)) {
                result.result = tezosx_tezos_runtime::crac_top_level_failed_result();
            }
        }
    }
}

/// Count the internal operations already recorded in a block's receipts.
/// Used as the cumulative base folded into the per-block internal-operation cap
/// on every path — native and delayed-inbox via `BlockCtx`, EVM-origin
/// cross-runtime (CRAC) via the seeded Michelson journal counter.
///
/// It counts *every* `internal_operation_results` entry, matching exactly what
/// [`renumber_nonces`] numbers. That includes CRAC synthetic markers (begin/end
/// events, synthetic transfers, alias originations), which the Michelson
/// runtime reserves on the journal counter before running an inbound CRAC, and
/// the entries of failed or backtracked CRAC receipts, which the journal
/// counter keeps on revert. So the apply-time cap (fail the op in isolation)
/// is reached no later than the finalization backstop (fail the block), on
/// every path.
pub fn count_internal_operations(operations: &[AppliedOperation]) -> u128 {
    let mut count: u128 = 0;
    for op in operations {
        let OperationDataAndMetadata::OperationWithMetadata(batch) = &op.op_and_receipt;
        for op_with_meta in &batch.operations {
            let internals = match &op_with_meta.receipt {
                OperationResultSum::Transfer(result) => {
                    &result.internal_operation_results
                }
                OperationResultSum::Origination(result) => {
                    &result.internal_operation_results
                }
                OperationResultSum::Reveal(_) => continue,
            };
            count += internals.len() as u128;
        }
    }
    count
}

/// Assign block-sequential nonces to all internal operations across
/// all applied operations, matching Tezos L1 semantics where nonces
/// are shared across all operations in a block and never reset.
///
/// Called once at block finalization so that individual operations can
/// use 0-based local nonces during execution.
///
/// Backstop for L1's internal-operation cap: rejects with
/// [`ApplyOperationError::InternalOperationNonceOverflow`] at
/// [`MAX_INTERNAL_OPERATIONS`] instead of saturating the `u16` nonce (which
/// would duplicate nonce `65535`). Unreachable once every path threads the
/// per-block cap; guards a future path that bypasses it.
pub fn renumber_nonces(
    operations: &mut [AppliedOperation],
) -> Result<(), ApplyOperationError> {
    use mir::interpreter::MAX_INTERNAL_OPERATIONS;
    let mut counter: u16 = 0;
    for op in operations.iter_mut() {
        let OperationDataAndMetadata::OperationWithMetadata(ref mut batch) =
            op.op_and_receipt;
        for op_with_meta in batch.operations.iter_mut() {
            let internals = match &mut op_with_meta.receipt {
                OperationResultSum::Transfer(ref mut result) => {
                    &mut result.internal_operation_results
                }
                OperationResultSum::Origination(ref mut result) => {
                    &mut result.internal_operation_results
                }
                OperationResultSum::Reveal(_) => continue,
            };
            for iop in internals.iter_mut() {
                if u128::from(counter) >= MAX_INTERNAL_OPERATIONS {
                    return Err(ApplyOperationError::InternalOperationNonceOverflow(
                        format!(
                            "block exceeded internal-operation cap of \
                             {MAX_INTERNAL_OPERATIONS}"
                        ),
                    ));
                }
                iop.set_nonce(counter);
                // Bounded by the check above (counter <= MAX - 1), so this
                // never overflows the u16.
                counter += 1;
            }
        }
    }
    Ok(())
}

/// Merge `other`'s internal operations into `target` by appending them
/// after `target`'s existing operations.
///
/// Each CRAC receipt carries its own complete bracket pair (begin/end
/// markers) so inner frames are self-describing; no marker manipulation
/// is needed here.  User EMITs and all other internal ops are preserved
/// in execution order.
///
/// Nonces are left as-is; `renumber_nonces` reassigns them block-wide
/// at finalization.  The shell discarding, seq-sorting at drain time,
/// and top-level status reconciliation are handled by the caller.
fn merge_crac_internals(target: &mut AppliedOperation, other: AppliedOperation) {
    use tezos_tezlink::operation_result::{OperationDataAndMetadata, OperationResultSum};
    let other_internals: Vec<_> = match other.op_and_receipt {
        OperationDataAndMetadata::OperationWithMetadata(batch) => batch
            .operations
            .into_iter()
            .flat_map(|op| match op.receipt {
                OperationResultSum::Transfer(result) => result.internal_operation_results,
                _ => vec![],
            })
            .collect(),
    };
    let OperationDataAndMetadata::OperationWithMetadata(ref mut batch) =
        target.op_and_receipt;
    {
        debug_assert!(
            !batch.operations.is_empty(),
            "CRAC receipt must have at least one operation"
        );
        if let Some(op) = batch.operations.first_mut() {
            debug_assert!(
                matches!(op.receipt, OperationResultSum::Transfer(_)),
                "CRAC receipt operation must be a Transfer"
            );
            if let OperationResultSum::Transfer(ref mut result) = op.receipt {
                result.internal_operation_results.extend(other_internals);
            }
        }
    }
}

/// Technically incorrect: it is possible to do a call without sending any data,
/// however it's done for benchmarking only, and benchmarking doesn't include
/// such a scenario
fn log_transaction_type(to: Option<H160>, data: &[u8]) {
    if to.is_none() {
        log!(Benchmarking, "Transaction type: CREATE");
    } else if data.is_empty() {
        log!(Benchmarking, "Transaction type: TRANSFER");
    } else {
        log!(Benchmarking, "Transaction type: CALL");
    }
}

fn revm_gas_data(
    gas_limit: u64,
    effective_gas_price: U256,
    maximum_gas_per_transaction: u64,
) -> Result<GasData, Error> {
    let effective_gas_price = u128::from_le_bytes(if effective_gas_price.bits() < 128 {
        effective_gas_price.low_u128().to_le_bytes()
    } else {
        return Err(Error::Overflow(
            "Given amount does not fit in a u128".to_string(),
        ));
    });
    Ok(GasData::new(
        gas_limit,
        effective_gas_price,
        maximum_gas_per_transaction,
    ))
}

#[trace_kernel]
#[allow(clippy::too_many_arguments)]
#[instrument(skip_all)]
pub fn revm_run_transaction<Host>(
    rk: &mut RuntimeKeyspaces<'_, Host>,
    registry: &impl Registry<Journal = tezosx_journal::TezosXJournal>,
    journal: &mut TezosXJournal,
    block_constants: &BlockConstants,
    transaction_hash: Option<[u8; TRANSACTION_HASH_SIZE]>,
    caller: H160,
    to: Option<H160>,
    value: U256,
    call_data: Vec<u8>,
    gas_limit: u64,
    effective_gas_price: U256,
    maximum_gas_per_transaction: u64,
    authorization_list: Option<AuthorizationList>,
    is_simulation: bool,
    origin: revm_etherlink::TransactionOrigin,
) -> Result<ExecutionOutcome, Error>
where
    Host: KeySpaceLoader,
{
    // Disclaimer:
    // The following code is over-complicated because we maintain
    // two sets of primitives inside the kernel's codebase.
    // There's a lot of dummy conversions that are
    // needed to make the translation from our type to the
    // ones from REVM (and the other way round).
    //
    // NB:
    // None of the revm primitives are imported globally on purpose to
    // avoid disturbing the workflow of other engineers. This part of the
    // code is extremely self-contained on purpose.
    //
    // TODO: Simplify all the base structures to avoid these translations
    // once we fully make the switch to REVM.
    let mut bytes = vec![0u8; 32];
    value.to_little_endian(&mut bytes);
    let gas_data =
        revm_gas_data(gas_limit, effective_gas_price, maximum_gas_per_transaction)?;
    revm_etherlink::run_transaction(
        rk,
        registry,
        journal,
        block_constants,
        transaction_hash,
        Address::from_slice(&caller.0),
        to.map(|to| Address::from_slice(&to.0)),
        Bytes::from(call_data),
        gas_data,
        revm::primitives::U256::from_le_slice(&bytes),
        authorization_list.map(signed_authorization),
        is_simulation,
        origin,
    )
    .map_err(Error::InvalidRunTransaction)
}

#[allow(clippy::too_many_arguments)]
#[instrument(skip_all)]
fn apply_ethereum_transaction_common<Host>(
    scope: &mut BlockScope<'_, '_, Host>,
    registry: &impl Registry<Journal = tezosx_journal::TezosXJournal>,
    block_constants: &BlockConstants,
    transaction: &EthereumTransactionCommon,
    transaction_hash: [u8; TRANSACTION_HASH_SIZE],
    // See `TransactionContent::da_fee`.
    da_fee: Wei,
    tracer_input: Option<TracerInput>,
    limits: &EvmLimits,
    crac_id: CracId,
    http_trace_enabled: bool,
    // Block's prior internal-op count; seeded into the journal so EVM-origin
    // CRAC sub-operations enforce L1's per-block cap cumulatively.
    internal_operations_base: u128,
    debug_features: &DebugFeatures,
) -> Result<ExecutionResult<RuntimeTransactionResult>, anyhow::Error>
where
    Host: KeySpaceLoader,
{
    let effective_gas_price = block_constants.base_fee_per_gas();
    let (caller, gas_limit) = match is_valid_ethereum_transaction_common(
        scope.rk_mut().eth_accounts_mut(),
        transaction,
        block_constants,
        effective_gas_price,
        da_fee,
        limits,
    )? {
        Validity::Valid(caller, gas_limit) => (caller, gas_limit),
        _reason => {
            log!(Benchmarking, "Transaction type: INVALID");
            return Ok(ExecutionResult::Invalid);
        }
    };

    // Move the DA fee into `DaFees` before EVM execution, so that the
    // caller cannot transfer it out during execution (which would make
    // the post-execution fee settlement fail and revert the entire
    // block). Delayed transactions pay no DA fee but the Token module
    // knows how to handle null amounts as noops.
    //
    // Safety: `is_valid_ethereum_transaction_common` (above) already
    // verified that `balance >= gas_limit_with_fees * base_fee_per_gas`.
    // Since `gas_for_fees = ceil(da_fee / minimum_base_fee_per_gas)` and
    // `base_fee_per_gas >= minimum_base_fee_per_gas`, we have:
    //   balance >= gas_limit_with_fees * base_fee_per_gas
    //           >= gas_for_fees * base_fee_per_gas
    //           >= gas_for_fees * minimum_base_fee_per_gas
    //           >= da_fee
    // Nothing modifies the caller's balance between the validation check
    // and this point, so the debit cannot fail. The validation also
    // replayed REVM's balance check against the balance left after
    // this debit.
    Token::transfer_wei(
        scope,
        Giver::Holder(EvmHolder::Account(caller)),
        Receiver::Holder(EvmHolder::DaFees),
        da_fee,
    )
    .map_err(|e| {
        anyhow::anyhow!("Failed to charge {caller} the DA fee of {da_fee}: {e}")
    })?;

    let to = transaction.to;
    let call_data = transaction.data.clone();
    log_transaction_type(to, &call_data);
    let value = transaction.value;
    // An EVM-entered synthetic Michelson manager operation has no real
    // Tezos operation hash, so the origination-nonce seed is derived from
    // this transaction's hash; the tracer keys off that same hash, which
    // is what the receipt reports.
    let operation_hashes =
        journal::TezosXHashes::from_evm_transaction(B256::from(transaction_hash));

    let (execution_outcome, crac_receipts) = journal::with_tezosx_journal(
        scope.rk_mut(),
        crac_id,
        &operation_hashes,
        block_constants,
        http_trace_enabled,
        debug_features,
        internal_operations_base,
        tracer_input,
        |rk, journal| -> anyhow::Result<_> {
            let run_result = revm_run_transaction(
                rk,
                registry,
                journal,
                block_constants,
                Some(transaction_hash),
                caller,
                to,
                value,
                call_data,
                gas_limit,
                effective_gas_price,
                limits.maximum_gas_limit,
                transaction.authorization_list.clone(),
                false,
                TransactionOrigin::UserInput {
                    access_list: access_list_to_revm(transaction.access_list.clone()),
                },
            );

            // Capture HTTP traces before branching on the execution outcome so that
            // partial traces from a transaction that failed mid-execution remain
            // observable through the [http_trace*] RPCs. Matches the behavior of the
            // other two journal sites (Tezos / TezosDelayed).
            crate::storage::maybe_store_http_traces_for_tx(
                rk.common_world_state_mut(),
                http_trace_enabled,
                &transaction_hash,
                journal,
            );

            let execution_outcome = run_result?;

            // Drain any CRAC receipts produced by EVM→Michelson calls during
            // this transaction so they can be included in the Michelson runtime block.
            let crac_receipts = drain_pending_crac_receipts(journal);

            Ok((execution_outcome, crac_receipts))
        },
    )?;

    let transaction_result =
        RuntimeTransactionResult::Ethereum(EthereumTransactionResult {
            caller,
            execution_outcome,
            crac_receipts,
        });

    Ok(ExecutionResult::Valid(transaction_result))
}

sol! {
    struct SolXTZDeposit {
        address receiver;
        uint256 inbox_level;
        uint256 inbox_msg_id;
    }

    function handle_xtz_deposit(SolXTZDeposit memory deposit) external;
}

impl From<&Deposit> for SolXTZDeposit {
    fn from(deposit: &Deposit) -> Self {
        SolXTZDeposit {
            receiver: h160_to_alloy(&deposit.receiver.to_h160().unwrap_or_default()),
            inbox_level: u256_to_alloy(&U256::from(deposit.inbox_level)),
            inbox_msg_id: u256_to_alloy(&U256::from(deposit.inbox_msg_id)),
        }
    }
}

#[allow(clippy::too_many_arguments)]
pub fn pure_xtz_deposit<Host>(
    rk: &mut RuntimeKeyspaces<'_, Host>,
    registry: &impl Registry<Journal = tezosx_journal::TezosXJournal>,
    deposit: &Deposit,
    block_constants: &BlockConstants,
    transaction_hash: [u8; TRANSACTION_HASH_SIZE],
    maximum_gas_limit: u64,
    tracer_input: Option<TracerInput>,
) -> Result<ExecutionOutcome, Error>
where
    Host: KeySpaceLoader,
{
    // Fees are set to zero, this is an internal call to the XTZ bridge
    // solidity contract.
    // It isn't required for anyone to pay for the execution cost.
    let block_constants = BlockConstants {
        block_fees: BlockFees::new(U256::zero(), U256::zero(), U256::zero()),
        ..*block_constants
    };

    let caller = alloy_to_h160(&FEED_DEPOSIT_ADDR);
    let to = Some(alloy_to_h160(&XTZ_BRIDGE_SOL_ADDR));
    let gas_limit = XTZ_DEPOSIT_EXECUTION_COST;
    let value = deposit.amount;
    let call_data = handle_xtz_depositCall {
        deposit: SolXTZDeposit::from(deposit),
    }
    .abi_encode();
    let effective_gas_price = block_constants.base_fee_per_gas();
    // The deposit's own transaction hash is what its receipt reports, so
    // the tracer keys off it and the origination-nonce seed derives from
    // it — same rule as any other EVM-entered operation, even though the
    // kernel-managed XTZ bridge does not NAC into Michelson today.
    let operation_hashes = journal::TezosXHashes::from_deposit(transaction_hash);
    journal::with_tezosx_journal(
        rk,
        CracId::mock(RuntimeId::Ethereum),
        &operation_hashes,
        &block_constants,
        false, // http_trace_enabled,
        &DebugFeatures::default(),
        0,
        tracer_input,
        |rk, journal| {
            revm_run_transaction(
                rk,
                registry,
                journal,
                &block_constants,
                Some(transaction_hash),
                caller,
                to,
                value.as_u256(),
                call_data,
                gas_limit,
                effective_gas_price,
                maximum_gas_limit,
                None,
                false,
                TransactionOrigin::L1Deposit,
            )
        },
    )
}

sol! {
    struct SolFaDepositWithProxy {
        uint256 amount;
        address receiver;
        address proxy;
        uint256 ticket_hash;
        uint256 inbox_level;
        uint256 inbox_msg_id;
    }

    struct SolFaDepositWithoutProxy {
        uint256 amount;
        address receiver;
        uint256 ticket_hash;
        uint256 inbox_level;
        uint256 inbox_msg_id;
    }

    function queue(SolFaDepositWithProxy memory deposit) external;

    function execute_without_proxy(SolFaDepositWithoutProxy memory deposit);
}

impl From<&FaDepositWithProxy> for SolFaDepositWithProxy {
    fn from(deposit: &FaDepositWithProxy) -> Self {
        SolFaDepositWithProxy {
            amount: u256_to_alloy(&deposit.amount),
            receiver: h160_to_alloy(&deposit.receiver),
            proxy: h160_to_alloy(&deposit.proxy),
            inbox_level: u256_to_alloy(&U256::from(deposit.inbox_level)),
            inbox_msg_id: u256_to_alloy(&U256::from(deposit.inbox_msg_id)),
            ticket_hash: u256_to_alloy(&U256::from_big_endian(
                deposit.ticket_hash.as_bytes(),
            )),
        }
    }
}

impl From<&FaDeposit> for SolFaDepositWithoutProxy {
    fn from(deposit: &FaDeposit) -> Self {
        SolFaDepositWithoutProxy {
            amount: u256_to_alloy(&deposit.amount),
            receiver: h160_to_alloy(&deposit.receiver),
            inbox_level: u256_to_alloy(&U256::from(deposit.inbox_level)),
            inbox_msg_id: u256_to_alloy(&U256::from(deposit.inbox_msg_id)),
            ticket_hash: u256_to_alloy(&U256::from_big_endian(
                deposit.ticket_hash.as_bytes(),
            )),
        }
    }
}

#[allow(clippy::too_many_arguments)]
#[trace_kernel]
pub fn pure_fa_deposit<Host>(
    rk: &mut RuntimeKeyspaces<'_, Host>,
    registry: &impl Registry<Journal = tezosx_journal::TezosXJournal>,
    fa_deposit: &FaDeposit,
    block_constants: &BlockConstants,
    transaction_hash: [u8; TRANSACTION_HASH_SIZE],
    maximum_gas_limit: u64,
    tracer_input: Option<TracerInput>,
) -> Result<ExecutionOutcome, Error>
where
    Host: KeySpaceLoader,
{
    // Fees are set to zero, this is an internal call from the system address to the FA bridge solidity contract.
    // We do not require the system address to pay for the execution cost.
    let block_constants = BlockConstants {
        block_fees: BlockFees::new(U256::zero(), U256::zero(), U256::zero()),
        ..*block_constants
    };

    // A specific address is allocated for queue call
    // System address can only be used as caller for simulations
    let caller = alloy_to_h160(&FEED_DEPOSIT_ADDR);
    let to = Some(alloy_to_h160(&FA_BRIDGE_SOL_ADDR));
    let value = U256::zero();
    let gas_limit = FA_DEPOSIT_EXECUTION_COST;
    let call_data = match fa_deposit.to_fa_deposit_with_proxy() {
        Some(deposit) => queueCall {
            deposit: SolFaDepositWithProxy::from(&deposit),
        }
        .abi_encode(),
        None => execute_without_proxyCall {
            deposit: SolFaDepositWithoutProxy::from(fa_deposit),
        }
        .abi_encode(),
    };
    let effective_gas_price = block_constants.base_fee_per_gas();
    // As in `pure_xtz_deposit`.
    let operation_hashes = journal::TezosXHashes::from_deposit(transaction_hash);
    journal::with_tezosx_journal(
        rk,
        CracId::mock(RuntimeId::Ethereum),
        &operation_hashes,
        &block_constants,
        false, // http_trace_enabled,
        &DebugFeatures::default(),
        0,
        tracer_input,
        |rk, journal| {
            let outcome = revm_run_transaction(
                rk,
                registry,
                journal,
                &block_constants,
                Some(transaction_hash),
                caller,
                to,
                value,
                call_data,
                gas_limit,
                effective_gas_price,
                maximum_gas_limit,
                None,
                false,
                TransactionOrigin::UserInput {
                    access_list: revm::context::transaction::AccessList::default(),
                },
            )?;

            Ok(outcome)
        },
    )
}

#[allow(clippy::too_many_arguments)]
fn apply_fa_deposit<Host>(
    rk: &mut RuntimeKeyspaces<'_, Host>,
    registry: &impl Registry<Journal = tezosx_journal::TezosXJournal>,
    fa_deposit: &FaDeposit,
    block_constants: &BlockConstants,
    transaction_hash: [u8; TRANSACTION_HASH_SIZE],
    tracer_input: Option<TracerInput>,
    limits: &EvmLimits,
) -> Result<ExecutionResult<RuntimeTransactionResult>, Error>
where
    Host: KeySpaceLoader,
{
    let execution_outcome = pure_fa_deposit(
        rk,
        registry,
        fa_deposit,
        block_constants,
        transaction_hash,
        limits.maximum_gas_limit,
        tracer_input,
    )?;

    // A specific address is allocated for queue call
    // System address can only be used as caller for simulations
    let transaction_result =
        RuntimeTransactionResult::Ethereum(EthereumTransactionResult {
            caller: alloy_to_h160(&FEED_DEPOSIT_ADDR),
            execution_outcome,
            crac_receipts: vec![],
        });

    Ok(ExecutionResult::Valid(transaction_result))
}

/// Execution info for an Ethereum transaction.
pub struct EthereumExecutionInfo {
    pub receipt_info: TransactionReceiptInfo,
    pub tx_object: TransactionObject,
    /// CRAC receipts for Michelson operations triggered during this EVM tx.
    pub pending_crac_receipts: Vec<AppliedOperation>,
}

/// Side effect from a cross-runtime call that needs to be registered
/// in the target runtime's derived block.
pub enum CrossRuntimeEffect {
    /// EVM logs accumulated from CRAC executions that need to appear
    /// as a fake transaction in the EVM block.
    Evm(EvmCracEffect),
}

/// Data needed to construct a fake EVM transaction mirroring the
/// incoming CRACs of one foreign-runtime op.
///
/// The fake tx is a neutral envelope: it carries only the invariant
/// originator (`source`, used as both `from` and `to`), no value, and
/// the accumulated gas. The per-crossing sender/target/amount facts are
/// in `logs` (the `CrossRuntimeCallReceived` events), not in the envelope — see
/// L2-1408.
pub struct EvmCracEffect {
    /// Hash of the fake EVM transaction mirroring this operation,
    /// derived once at journal preparation from the Michelson operation
    /// hash and carried here so it is not recomputed at registration.
    pub tx_hash: TransactionHash,
    /// Logs accumulated from all `serve()` calls.
    pub logs: Vec<revm::primitives::Log>,
    /// EVM address (alias) of the top-level originator (from
    /// X-Tezos-Source). Invariant across all crossings in the op.
    pub source: H160,
    /// Cumulative gas used across all CRAC executions.
    pub gas_used: U256,
}

pub struct TezosExecutionInfo {
    pub op: AppliedOperation,
    pub cross_runtime_effects: Vec<CrossRuntimeEffect>,
    /// Total milligas consumed by the batch, computed from the gas
    /// tracker (correct for all outcomes including Failed).
    pub consumed_milligas: u64,
}

impl TezosExecutionInfo {
    /// Whether every operation in the batch was applied successfully.
    pub fn is_success(&self) -> bool {
        let OperationDataAndMetadata::OperationWithMetadata(ref batch) =
            self.op.op_and_receipt;
        batch.operations.iter().all(|op| op.receipt.is_applied())
    }
    /// Build the EVM [`revm::context::result::ExecutionResult`] describing this applied Tezos
    /// operation, to feed the journal-owned tracer in [`crate::journal::with_tezosx_journal`].
    pub fn to_execution_result(
        &self,
        michelson_to_evm_gas_multiplier: u64,
    ) -> revm::context::result::ExecutionResult {
        use revm::context::result::{ExecutionResult, Output, ResultGas, SuccessReason};
        let gas_used = crate::chains::michelson_milligas_to_evm_gas(
            self.consumed_milligas,
            michelson_to_evm_gas_multiplier,
        );
        if self.is_success() {
            ExecutionResult::Success {
                reason: SuccessReason::Stop,
                gas: ResultGas::default().with_total_gas_spent(gas_used),
                logs: vec![],
                output: Output::Call(Bytes::new()),
            }
        } else {
            ExecutionResult::Revert {
                gas: ResultGas::default().with_total_gas_spent(gas_used),
                logs: vec![],
                output: Bytes::new(),
            }
        }
    }
}

/// Enum distinguishing between Ethereum and Tezos execution info.
#[allow(clippy::large_enum_variant)]
pub enum RuntimeExecutionInfo {
    Ethereum(EthereumExecutionInfo),
    Tezos(TezosExecutionInfo),
}

pub enum ExecutionResult<T> {
    Valid(T),
    Invalid,
}

impl<T> From<Option<T>> for ExecutionResult<T> {
    fn from(opt: Option<T>) -> ExecutionResult<T> {
        match opt {
            Some(v) => ExecutionResult::Valid(v),
            None => ExecutionResult::Invalid,
        }
    }
}

/// Appends `withdrawals`, in order, to the withdrawal outbox queue of `rk`.
///
/// Fails with the first error of [`queue_outbox_message`], after the
/// withdrawals before it are appended.
pub fn push_withdrawals_to_outbox<Host: KeySpaceLoader>(
    rk: &mut RuntimeKeyspaces<'_, Host>,
    withdrawals: Vec<Withdrawal>,
) -> Result<(), OutboxQueueError> {
    for message in withdrawals {
        match message {
            Withdrawal::Standard(message) => {
                let outbox_message: OutboxMessage<RouterInterface> = message;
                let len = queue_outbox_message(rk, outbox_message)?;
                log!(Debug, "Length of the outbox queue: {}", len);
            }
            Withdrawal::Fast(message) => {
                let outbox_message: OutboxMessage<FastWithdrawalInterface> = message;
                let len = queue_outbox_message(rk, outbox_message)?;
                log!(Debug, "Length of the outbox queue: {}", len);
            }
        }
    }
    Ok(())
}

/// The gas an Ethereum transaction adds to the gas used by its block, and
/// to the base fee backlog.
struct BlockGas {
    /// Gas added to the block, DA fee included.
    overall: U256,
    /// Execution gas added to the backlog.
    execution: u64,
}

impl BlockGas {
    /// From Amsterdam on, the block accounts for the gas a transaction
    /// consumed before refunds, never below its calldata floor. Before, it
    /// accounts for the gas the user is charged for.
    ///
    /// `overall_gas_used` is the gas of the receipt, DA fee included.
    fn of_result(
        spec_id: SpecId,
        result: &EvmExecutionResult,
        overall_gas_used: U256,
    ) -> Self {
        let charged = result.tx_gas_used();
        let execution = if spec_id >= SpecId::AMSTERDAM {
            let gas = result.gas();
            // TODO: L2-2411
            // Revisit the block gas (state gas) with the Amsterdam gas table.
            gas.total_gas_spent().max(gas.floor_gas())
        } else {
            charged
        };
        // The gas before refunds is never below the charged gas.
        let refunded = U256::from(execution.saturating_sub(charged));
        BlockGas {
            overall: overall_gas_used.saturating_add(refunded),
            execution,
        }
    }
}

#[instrument(skip_all)]
pub fn handle_transaction_result<Host>(
    scope: &mut BlockScope<'_, '_, Host>,
    block_constants: &BlockConstants,
    transaction: Transaction,
    index: u32,
    transaction_result: RuntimeTransactionResult,
    sequencer_pool_address: Option<H160>,
) -> Result<RuntimeExecutionInfo, anyhow::Error>
where
    Host: KeySpaceLoader,
{
    match transaction_result {
        RuntimeTransactionResult::Ethereum(EthereumTransactionResult {
            caller,
            mut execution_outcome,
            crac_receipts,
        }) => {
            let to = transaction.to()?;

            let tx_hash = transaction.tx_hash;
            let tx_type = transaction.type_();
            let gas_used = execution_outcome.result.tx_gas_used();

            // The validation and the u64 gas used and base fee ensure the fee
            // amounts stay in bounds. Fails only if the base fee is zero.
            let fee_updates = transaction
                .content
                .fee_updates(&block_constants.block_fees, gas_used.into())?;
            let block_gas = BlockGas::of_result(
                block_constants.spec_id,
                &execution_outcome.result,
                fee_updates.overall_gas_used,
            );

            log!(
                Debug,
                "Transaction executed, outcome: {:?}",
                execution_outcome
            );
            log!(Benchmarking, "gas_used: {:?}", gas_used);
            log!(Benchmarking, "reason: {:?}", execution_outcome.result);

            let withdrawals = std::mem::take(&mut execution_outcome.withdrawals);
            push_withdrawals_to_outbox(scope.rk_mut(), withdrawals)?;

            fee_updates.apply(scope, sequencer_pool_address)?;

            let tx_object = make_object(
                block_constants.number,
                transaction,
                caller,
                index,
                &fee_updates,
            )?;

            let receipt_info = make_receipt_info(
                tx_hash,
                index,
                execution_outcome,
                caller,
                to,
                fee_updates.overall_gas_price,
                tx_type,
                fee_updates.overall_gas_used,
                block_gas.overall,
                block_gas.execution,
            );

            Ok(RuntimeExecutionInfo::Ethereum(EthereumExecutionInfo {
                receipt_info,
                tx_object,
                pending_crac_receipts: crac_receipts,
            }))
        }
        RuntimeTransactionResult::Tezos {
            op,
            etherlink_withdrawals,
            cross_runtime_effects,
            consumed_milligas,
        } => {
            push_withdrawals_to_outbox(scope.rk_mut(), etherlink_withdrawals)?;
            Ok(RuntimeExecutionInfo::Tezos(TezosExecutionInfo {
                op,
                cross_runtime_effects,
                consumed_milligas,
            }))
        }
    }
}

#[allow(clippy::too_many_arguments)]
#[instrument(skip_all)]
pub fn apply_transaction<Host>(
    scope: &mut BlockScope<'_, '_, Host>,
    registry: &impl Registry<Journal = tezosx_journal::TezosXJournal>,
    block_constants: &BlockConstants,
    transaction: Transaction,
    crac_id: CracId,
    index: u32,
    sequencer_pool_address: Option<H160>,
    tracer_input: Option<TracerInput>,
    limits: &EvmLimits,
    http_trace_enabled: bool,
    // Block's prior internal-op count, threaded so the EVM-origin delayed and
    // CRAC paths enforce the per-block cap cumulatively (like the native path).
    internal_operations_base: u128,
    debug_features: &DebugFeatures,
) -> Result<ExecutionResult<RuntimeExecutionInfo>, anyhow::Error>
where
    Host: KeySpaceLoader,
{
    let da_fee = transaction.content.da_fee(&block_constants.block_fees);
    let apply_result = match &transaction.content {
        TransactionContent::Ethereum(tx) | TransactionContent::EthereumDelayed(tx) => {
            apply_ethereum_transaction_common(
                scope,
                registry,
                block_constants,
                tx,
                transaction.tx_hash,
                da_fee,
                tracer_input,
                limits,
                crac_id,
                http_trace_enabled,
                internal_operations_base,
                debug_features,
            )?
        }
        TransactionContent::Deposit(deposit) => {
            log!(Benchmarking, "Transaction type: DEPOSIT");
            apply_tezosx_xtz_deposit(
                scope.rk_mut(),
                registry,
                deposit,
                block_constants,
                transaction.tx_hash,
                tracer_input,
                limits,
            )?
        }
        TransactionContent::FaDeposit(fa_deposit) => {
            log!(Benchmarking, "Transaction type: FA_DEPOSIT");
            apply_fa_deposit(
                scope.rk_mut(),
                registry,
                fa_deposit,
                block_constants,
                transaction.tx_hash,
                tracer_input,
                limits,
            )?
        }
        TransactionContent::TezosDelayed(_op) => {
            // TezosDelayed operations are applied through the Michelson
            // runtime path, never here, so this branch is an invariant
            // violation rather than a recoverable condition.
            return Err(Error::Internal(String::from(
                "Unreachable case that should have been handled by the caller function",
            ))
            .into());
        }
    };

    match apply_result {
        ExecutionResult::Valid(tx_result) => {
            let execution_result = handle_transaction_result(
                scope,
                block_constants,
                transaction,
                index,
                tx_result,
                sequencer_pool_address,
            )?;
            Ok(ExecutionResult::Valid(execution_result))
        }
        ExecutionResult::Invalid => Ok(ExecutionResult::Invalid),
    }
}

#[cfg(test)]
pub(crate) mod tests {
    #![allow(clippy::disallowed_methods)]

    use crate::{
        apply::{is_valid_ethereum_transaction_common, Validity},
        chains::EvmLimits,
        fees::gas_for_fees,
    };
    use primitive_types::{H160, U256};
    use revm::context::{
        result::InvalidTransaction,
        tx::{DeriveTxTypeError, TxEnvBuildError},
    };
    use revm::interpreter::gas::calculate_initial_tx_gas;
    use revm::primitives::{eip3860::MAX_INITCODE_SIZE, hardfork::SpecId};
    use revm_etherlink::storage::block_scope::{BlockScope, Close, Opening};
    use revm_etherlink::{
        helpers::legacy::{h160_to_alloy, u256_to_alloy},
        storage::world_state_handler::StorageAccount,
        RevmTxRefusal,
    };
    use tezos_ethereum::{
        block::{BlockConstants, BlockFees},
        transaction::TransactionType,
        tx_common::{
            AuthorizationList, EthereumTransactionCommon, WrappedSignedAuthorization,
        },
    };
    use tezos_evm_runtime::runtime::MockKernelHost;
    use tezos_evm_runtime::runtime_keyspaces::{
        BigMapsTreeHost, MockRuntimeKeyspaces, RuntimeKeyspaces, SafeCopyError,
    };
    use tezos_smart_rollup_encoding::timestamp::Timestamp;
    use tezos_smart_rollup_keyspace::KeySpace;
    use tezosx_journal::TezosXHashes;
    use tezosx_types::{Wei, ONE_MUTEZ_WEI};

    const CHAIN_ID: u32 = 1337;

    /// Runs `body` on the block scope over a safe copy of `rk`, then promotes
    /// the copy, as a finished block does.
    pub(crate) fn in_block<Host, T>(
        rk: &mut RuntimeKeyspaces<'_, Host>,
        body: impl FnOnce(&mut BlockScope<'_, '_, Host>) -> T,
    ) -> T
    where
        Host: BigMapsTreeHost,
    {
        BlockScope::run(rk, Opening::Start, |scope| {
            Ok::<_, SafeCopyError>(Close::Commit(body(scope)))
        })
        .unwrap()
    }

    fn mock_block_constants() -> BlockConstants {
        let block_fees = BlockFees::new(
            U256::from(12345),
            U256::from(12345),
            U256::from(2 * ONE_MUTEZ_WEI),
        );
        BlockConstants::first_block(
            U256::from(Timestamp::from(0).as_u64()),
            CHAIN_ID.into(),
            block_fees,
            crate::block::GAS_LIMIT,
            H160::zero(),
            &SpecId::default(),
        )
    }

    fn address_from_str(s: &str) -> H160 {
        let data = &hex::decode(s).unwrap();
        H160::from_slice(data)
    }

    fn set_balance(eth_accounts: &mut impl KeySpace, address: &H160, balance: U256) {
        let mut account = StorageAccount::from_address(&h160_to_alloy(address)).unwrap();
        let mut info = account.info(eth_accounts).unwrap_or_default();
        info.balance = u256_to_alloy(&balance);
        account.set_info(eth_accounts, info).unwrap();
    }

    fn resign(transaction: EthereumTransactionCommon) -> EthereumTransactionCommon {
        // corresponding caller's address is 0xaf1276cbb260bb13deddb4209ae99ae6e497f446
        let private_key =
            "dcdff53b4f013dbcdc717f89fe3bf4d8b10512aae282b48e01d7530470382701";
        transaction
            .sign_transaction(private_key.to_string())
            .expect("Should have been able to sign")
    }

    fn valid_tx(gas_limit: u64) -> EthereumTransactionCommon {
        let transaction = EthereumTransactionCommon::new(
            TransactionType::Eip1559,
            Some(CHAIN_ID.into()),
            0,
            U256::zero(),
            U256::from(21000),
            gas_limit,
            Some(H160::zero()),
            U256::zero(),
            vec![],
            vec![],
            None,
            None,
        );
        // sign tx
        resign(transaction)
    }

    fn gas_for_fees_no_data(block_constants: &BlockConstants) -> u64 {
        gas_for_fees(
            block_constants.block_fees.da_fee_per_byte(),
            block_constants.block_fees.minimum_base_fee_per_gas(),
            vec![].as_slice(),
            vec![].as_slice(),
            0,
        )
        .expect("should have been able to calculate fees")
    }

    /// The validity of a transaction REVM refuses with `err`.
    fn revm_refusal(err: InvalidTransaction) -> Validity {
        Validity::InvalidRevm(RevmTxRefusal::Transaction(err))
    }

    /// DA fee charged to a non-delayed transaction before its execution.
    pub(crate) fn transaction_da_fee(
        transaction: &EthereumTransactionCommon,
        block_constants: &BlockConstants,
    ) -> Wei {
        crate::fees::da_fee(
            block_constants.block_fees.da_fee_per_byte(),
            &transaction.data,
            &transaction.access_list,
            transaction
                .authorization_list
                .as_ref()
                .map_or(0, |al| al.len()),
        )
    }

    #[test]
    fn test_tx_is_valid() {
        let mut host = MockKernelHost::default();
        let mut rk = MockRuntimeKeyspaces::init(&mut host).unwrap();
        let eth_accounts = rk.eth_accounts_mut();
        let block_constants = mock_block_constants();
        // setup
        let address = address_from_str("af1276cbb260bb13deddb4209ae99ae6e497f446");
        let gas_price = U256::from(21000);
        let fee_gas = gas_for_fees_no_data(&block_constants);
        let balance = U256::from(fee_gas + 21000) * gas_price;
        let gas_limit = 21000 + fee_gas;
        let transaction = valid_tx(gas_limit);
        // fund account
        set_balance(eth_accounts, &address, balance);

        // act
        let res = is_valid_ethereum_transaction_common(
            eth_accounts,
            &transaction,
            &block_constants,
            gas_price,
            transaction_da_fee(&transaction, &block_constants),
            &EvmLimits::default(),
        );
        assert_eq!(
            Validity::Valid(address, 21000),
            res.expect("Verification should not have raise an error"),
            "Transaction should have been rejected"
        );
    }

    fn eip7702_tx(authorization_list: AuthorizationList) -> EthereumTransactionCommon {
        let transaction = EthereumTransactionCommon::new(
            TransactionType::Eip7702,
            Some(CHAIN_ID.into()),
            0,
            U256::zero(),
            U256::from(21000),
            100_000,
            Some(H160::zero()),
            U256::zero(),
            vec![],
            vec![],
            Some(authorization_list),
            None,
        );
        resign(transaction)
    }

    fn authorization() -> WrappedSignedAuthorization {
        let mut stream = rlp::RlpStream::new_list(6);
        stream
            .append(&U256::from(CHAIN_ID))
            .append(&H160::zero())
            .append(&0u64)
            .append(&0u8)
            .append(&U256::one())
            .append(&U256::one());
        rlp::decode(&stream.out()).expect("Should have decoded the authorization")
    }

    #[test]
    fn test_tx_invalid_empty_authorization_list() {
        let mut host = MockKernelHost::default();
        let mut rk = MockRuntimeKeyspaces::init(&mut host).unwrap();
        let eth_accounts = rk.eth_accounts_mut();
        let block_constants = mock_block_constants();

        let address = address_from_str("af1276cbb260bb13deddb4209ae99ae6e497f446");
        let gas_price = U256::from(21000);
        set_balance(eth_accounts, &address, U256::from(100_000) * gas_price);

        for (is_delayed, expected) in [
            (
                true,
                Validity::InvalidRevm(RevmTxRefusal::EmptyAuthorizationList),
            ),
            // The REVM checks come last: the gas for fees is missing first.
            (false, Validity::InvalidNotEnoughGasForFees),
        ] {
            let res = is_valid_ethereum_transaction_common(
                eth_accounts,
                &eip7702_tx(vec![]),
                &block_constants,
                gas_price,
                if is_delayed {
                    Wei::ZERO
                } else {
                    transaction_da_fee(&eip7702_tx(vec![]), &block_constants)
                },
                &EvmLimits::default(),
            );
            assert_eq!(
                expected,
                res.expect("Verification should not have raise an error"),
                "Transaction should have been rejected (delayed: {is_delayed})"
            );
        }
    }

    #[test]
    fn test_tx_with_authorization_is_valid() {
        let mut host = MockKernelHost::default();
        let mut rk = MockRuntimeKeyspaces::init(&mut host).unwrap();
        let eth_accounts = rk.eth_accounts_mut();
        let block_constants = mock_block_constants();

        let address = address_from_str("af1276cbb260bb13deddb4209ae99ae6e497f446");
        let gas_price = U256::from(21000);
        set_balance(eth_accounts, &address, U256::from(100_000) * gas_price);

        let res = is_valid_ethereum_transaction_common(
            eth_accounts,
            &eip7702_tx(vec![authorization()]),
            &block_constants,
            gas_price,
            Wei::ZERO,
            &EvmLimits::default(),
        );
        assert_eq!(
            Validity::Valid(address, 100_000),
            res.expect("Verification should not have raise an error"),
            "Transaction with an authorization should have been accepted"
        );
    }

    #[test]
    fn test_tx_is_invalid_cannot_prepay() {
        let mut host = MockKernelHost::default();
        let mut rk = MockRuntimeKeyspaces::init(&mut host).unwrap();
        let eth_accounts = rk.eth_accounts_mut();
        let block_constants = mock_block_constants();

        // setup
        let address = address_from_str("af1276cbb260bb13deddb4209ae99ae6e497f446");
        let gas_price = U256::from(21000);
        let fee_gas = gas_for_fees_no_data(&block_constants);
        // account doesnt have enough funds for execution
        let balance = U256::from(fee_gas) * gas_price;
        let gas_limit = 21000 + fee_gas;
        let transaction = valid_tx(gas_limit);
        // fund account
        set_balance(eth_accounts, &address, balance);

        // act
        let res = is_valid_ethereum_transaction_common(
            eth_accounts,
            &transaction,
            &block_constants,
            gas_price,
            transaction_da_fee(&transaction, &block_constants),
            &EvmLimits::default(),
        );
        assert_eq!(
            Validity::InvalidPrePay,
            res.expect("Verification should not have raise an error"),
            "Transaction should have been rejected"
        );
    }

    #[test]
    fn test_tx_is_invalid_value_above_balance() {
        let mut host = MockKernelHost::default();
        let mut rk = MockRuntimeKeyspaces::init(&mut host).unwrap();
        let eth_accounts = rk.eth_accounts_mut();
        let block_constants = mock_block_constants();

        // setup
        let address = address_from_str("af1276cbb260bb13deddb4209ae99ae6e497f446");
        let gas_price = U256::from(21000);
        let fee_gas = gas_for_fees_no_data(&block_constants);
        // account has enough funds for the gas, not for the value
        let balance = U256::from(fee_gas + 21000) * gas_price;
        let gas_limit = 21000 + fee_gas;
        // fund account
        set_balance(eth_accounts, &address, balance);

        for is_delayed in [false, true] {
            // REVM checks the balance it is handed against the gas it
            // executes with at the gas price, plus the value:
            // - non-delayed: the balance left after the DA fee (priced at
            //   the minimum base fee) and the gas left after the gas for
            //   fees;
            // - delayed: the whole balance and the gas limit capped to the
            //   maximum.
            let (available, execution_gas) = if is_delayed {
                (balance, EvmLimits::default().maximum_gas_limit)
            } else {
                let da_fee = transaction_da_fee(&valid_tx(gas_limit), &block_constants);
                (balance - da_fee.as_u256(), 21000)
            };
            // One wei more than what the balance covers.
            let value_above = available - U256::from(execution_gas) * gas_price + 1;

            for value in [value_above, U256::MAX] {
                let mut transaction = valid_tx(gas_limit);
                transaction.value = value;
                let transaction = resign(transaction);

                // act
                let expected = if value == U256::MAX {
                    revm_refusal(InvalidTransaction::OverflowPaymentInTransaction)
                } else {
                    revm_refusal(InvalidTransaction::LackOfFundForMaxFee {
                        fee: Box::new(u256_to_alloy(&(available + 1))),
                        balance: Box::new(u256_to_alloy(&available)),
                    })
                };
                let res = is_valid_ethereum_transaction_common(
                    eth_accounts,
                    &transaction,
                    &block_constants,
                    gas_price,
                    if is_delayed {
                        Wei::ZERO
                    } else {
                        transaction_da_fee(&transaction, &block_constants)
                    },
                    &EvmLimits::default(),
                );
                assert_eq!(
                    expected,
                    res.expect("Verification should not have raise an error"),
                    "Unexpected validity (value: {value}, delayed: {is_delayed})"
                );
            }
        }
    }

    #[test]
    fn test_tx_is_valid_value_within_balance() {
        let mut host = MockKernelHost::default();
        let mut rk = MockRuntimeKeyspaces::init(&mut host).unwrap();
        let eth_accounts = rk.eth_accounts_mut();
        let block_constants = mock_block_constants();

        // setup
        let address = address_from_str("af1276cbb260bb13deddb4209ae99ae6e497f446");
        let gas_price = U256::from(21000);
        let fee_gas = gas_for_fees_no_data(&block_constants);
        let value = U256::from(1_000_000);
        // account has exactly enough funds for the gas and the value
        let balance = U256::from(fee_gas + 21000) * gas_price + value;
        let gas_limit = 21000 + fee_gas;
        let mut transaction = valid_tx(gas_limit);
        transaction.value = value;
        let transaction = resign(transaction);
        // fund account
        set_balance(eth_accounts, &address, balance);

        // act
        let res = is_valid_ethereum_transaction_common(
            eth_accounts,
            &transaction,
            &block_constants,
            gas_price,
            transaction_da_fee(&transaction, &block_constants),
            &EvmLimits::default(),
        );
        assert_eq!(
            Validity::Valid(address, 21000),
            res.expect("Verification should not have raise an error"),
            "Transaction should have been accepted"
        );
    }

    #[test]
    fn test_tx_is_invalid_signature() {
        let mut host = MockKernelHost::default();
        let mut rk = MockRuntimeKeyspaces::init(&mut host).unwrap();
        let eth_accounts = rk.eth_accounts_mut();
        let block_constants = mock_block_constants();

        // setup
        let address = address_from_str("af1276cbb260bb13deddb4209ae99ae6e497f446");
        let gas_price = U256::from(21000);
        let fee_gas = gas_for_fees_no_data(&block_constants);
        let balance = U256::from(fee_gas + 21000) * gas_price;
        let gas_limit = 21000 + fee_gas;
        let mut transaction = valid_tx(gas_limit);
        transaction.signature = None;
        // fund account
        set_balance(eth_accounts, &address, balance);

        // act
        let res = is_valid_ethereum_transaction_common(
            eth_accounts,
            &transaction,
            &block_constants,
            gas_price,
            transaction_da_fee(&transaction, &block_constants),
            &EvmLimits::default(),
        );
        assert_eq!(
            Validity::InvalidSignature,
            res.expect("Verification should not have raise an error"),
            "Transaction should have been rejected"
        );
    }

    #[test]
    fn test_tx_is_invalid_wrong_nonce() {
        let mut host = MockKernelHost::default();
        let mut rk = MockRuntimeKeyspaces::init(&mut host).unwrap();
        let eth_accounts = rk.eth_accounts_mut();
        let block_constants = mock_block_constants();

        // setup
        let address = address_from_str("af1276cbb260bb13deddb4209ae99ae6e497f446");
        let gas_price = U256::from(21000);
        let fee_gas = gas_for_fees_no_data(&block_constants);
        let balance = U256::from(fee_gas + 21000) * gas_price;
        let gas_limit = 21000 + fee_gas;
        let mut transaction = valid_tx(gas_limit);
        transaction.nonce = 42;
        transaction = resign(transaction);

        // fund account
        set_balance(eth_accounts, &address, balance);

        // act
        let res = is_valid_ethereum_transaction_common(
            eth_accounts,
            &transaction,
            &block_constants,
            gas_price,
            transaction_da_fee(&transaction, &block_constants),
            &EvmLimits::default(),
        );
        assert_eq!(
            Validity::InvalidNonce,
            res.expect("Verification should not have raise an error"),
            "Transaction should have been rejected"
        );
    }

    fn funded_tx_with_data(
        eth_accounts: &mut impl KeySpace,
        block_constants: &BlockConstants,
        to: Option<H160>,
        data: Vec<u8>,
    ) -> EthereumTransactionCommon {
        let address = address_from_str("af1276cbb260bb13deddb4209ae99ae6e497f446");
        let fee_gas = gas_for_fees(
            block_constants.block_fees.da_fee_per_byte(),
            block_constants.block_fees.minimum_base_fee_per_gas(),
            &data,
            &[],
            0,
        )
        .expect("should have been able to calculate fees");
        let gas_limit = fee_gas + 10_000_000;
        set_balance(
            eth_accounts,
            &address,
            U256::from(gas_limit) * U256::from(21000),
        );
        let mut transaction = valid_tx(gas_limit);
        transaction.to = to;
        transaction.data = data;
        resign(transaction)
    }

    #[test]
    fn test_tx_is_invalid_creation_above_initcode_limit() {
        let mut host = MockKernelHost::default();
        let mut rk = MockRuntimeKeyspaces::init(&mut host).unwrap();
        let eth_accounts = rk.eth_accounts_mut();
        let block_constants = mock_block_constants();
        let transaction = funded_tx_with_data(
            eth_accounts,
            &block_constants,
            None,
            vec![0; MAX_INITCODE_SIZE + 1],
        );

        for is_delayed in [false, true] {
            let res = is_valid_ethereum_transaction_common(
                eth_accounts,
                &transaction,
                &block_constants,
                U256::from(21000),
                if is_delayed {
                    Wei::ZERO
                } else {
                    transaction_da_fee(&transaction, &block_constants)
                },
                &EvmLimits::default(),
            );
            assert_eq!(
                revm_refusal(InvalidTransaction::CreateInitCodeSizeLimit),
                res.expect("Verification should not have raise an error"),
                "Transaction should have been rejected (delayed: {is_delayed})"
            );
        }
    }

    #[test]
    fn test_tx_is_valid_creation_at_initcode_limit() {
        let mut host = MockKernelHost::default();
        let mut rk = MockRuntimeKeyspaces::init(&mut host).unwrap();
        let eth_accounts = rk.eth_accounts_mut();
        let block_constants = mock_block_constants();
        let transaction = funded_tx_with_data(
            eth_accounts,
            &block_constants,
            None,
            vec![0; MAX_INITCODE_SIZE],
        );

        for is_delayed in [false, true] {
            let res = is_valid_ethereum_transaction_common(
                eth_accounts,
                &transaction,
                &block_constants,
                U256::from(21000),
                if is_delayed {
                    Wei::ZERO
                } else {
                    transaction_da_fee(&transaction, &block_constants)
                },
                &EvmLimits::default(),
            );
            assert!(
                matches!(
                    res.expect("Verification should not have raise an error"),
                    Validity::Valid(_, _)
                ),
                "Transaction should have been accepted (delayed: {is_delayed})"
            );
        }
    }

    #[test]
    fn test_tx_is_valid_call_above_initcode_limit() {
        let mut host = MockKernelHost::default();
        let mut rk = MockRuntimeKeyspaces::init(&mut host).unwrap();
        let eth_accounts = rk.eth_accounts_mut();
        let block_constants = mock_block_constants();
        let transaction = funded_tx_with_data(
            eth_accounts,
            &block_constants,
            Some(H160::zero()),
            vec![0; MAX_INITCODE_SIZE + 1],
        );

        for is_delayed in [false, true] {
            let res = is_valid_ethereum_transaction_common(
                eth_accounts,
                &transaction,
                &block_constants,
                U256::from(21000),
                if is_delayed {
                    Wei::ZERO
                } else {
                    transaction_da_fee(&transaction, &block_constants)
                },
                &EvmLimits::default(),
            );
            assert!(
                matches!(
                    res.expect("Verification should not have raise an error"),
                    Validity::Valid(_, _)
                ),
                "Transaction should have been accepted (delayed: {is_delayed})"
            );
        }
    }

    #[test]
    fn test_tx_is_invalid_wrong_chain_id() {
        let mut host = MockKernelHost::default();
        let mut rk = MockRuntimeKeyspaces::init(&mut host).unwrap();
        let eth_accounts = rk.eth_accounts_mut();
        let block_constants = mock_block_constants();

        // setup
        let address = address_from_str("af1276cbb260bb13deddb4209ae99ae6e497f446");
        let gas_price = U256::from(21000);
        let balance = U256::from(21000) * gas_price;
        let mut transaction = valid_tx(1);
        transaction.chain_id = Some(U256::from(42));
        transaction = resign(transaction);

        // fund account
        set_balance(eth_accounts, &address, balance);

        // act
        let res = is_valid_ethereum_transaction_common(
            eth_accounts,
            &transaction,
            &block_constants,
            gas_price,
            transaction_da_fee(&transaction, &block_constants),
            &EvmLimits::default(),
        );
        assert_eq!(
            Validity::InvalidChainId,
            res.expect("Verification should not have raise an error"),
            "Transaction should have been rejected"
        );
    }

    fn dummy_authorization() -> WrappedSignedAuthorization {
        let mut stream = rlp::RlpStream::new_list(6);
        stream
            .append(&U256::from(CHAIN_ID))
            .append(&H160::zero())
            .append(&0u64)
            .append(&0u8)
            .append(&U256::one())
            .append(&U256::one());
        rlp::decode(&stream.out()).expect("Should have decoded the authorization")
    }

    fn gas_for_fees_one_authorization(block_constants: &BlockConstants) -> u64 {
        gas_for_fees(
            block_constants.block_fees.da_fee_per_byte(),
            block_constants.block_fees.minimum_base_fee_per_gas(),
            vec![].as_slice(),
            vec![].as_slice(),
            1,
        )
        .expect("should have been able to calculate fees")
    }

    #[test]
    fn test_tx_is_invalid_eip7702_creation() {
        let mut host = MockKernelHost::default();
        let mut rk = MockRuntimeKeyspaces::init(&mut host).unwrap();
        let eth_accounts = rk.eth_accounts_mut();
        let block_constants = mock_block_constants();

        // setup
        let address = address_from_str("af1276cbb260bb13deddb4209ae99ae6e497f446");
        let gas_price = U256::from(21000);
        let fee_gas = gas_for_fees_one_authorization(&block_constants);
        let balance = U256::from(fee_gas + 100_000) * gas_price;
        let gas_limit = 100_000 + fee_gas;
        let mut transaction = valid_tx(gas_limit);
        transaction.type_ = TransactionType::Eip7702;
        transaction.authorization_list = Some(vec![dummy_authorization()]);
        transaction.to = None;
        transaction = resign(transaction);

        // fund account
        set_balance(eth_accounts, &address, balance);

        // act
        for is_delayed in [false, true] {
            let res = is_valid_ethereum_transaction_common(
                eth_accounts,
                &transaction,
                &block_constants,
                gas_price,
                if is_delayed {
                    Wei::ZERO
                } else {
                    transaction_da_fee(&transaction, &block_constants)
                },
                &EvmLimits::default(),
            );
            assert_eq!(
                Validity::InvalidRevm(RevmTxRefusal::TxEnvBuild(
                    TxEnvBuildError::DeriveErr(
                        DeriveTxTypeError::MissingTargetForEip7702
                    )
                )),
                res.expect("Verification should not have raise an error"),
                "Transaction should have been rejected (delayed: {is_delayed})"
            );
        }
    }

    #[test]
    fn test_tx_is_valid_eip7702_call() {
        let mut host = MockKernelHost::default();
        let mut rk = MockRuntimeKeyspaces::init(&mut host).unwrap();
        let eth_accounts = rk.eth_accounts_mut();
        let block_constants = mock_block_constants();

        // setup
        let address = address_from_str("af1276cbb260bb13deddb4209ae99ae6e497f446");
        let gas_price = U256::from(21000);
        let fee_gas = gas_for_fees_one_authorization(&block_constants);
        let balance = U256::from(fee_gas + 100_000) * gas_price;
        let gas_limit = 100_000 + fee_gas;
        let mut transaction = valid_tx(gas_limit);
        transaction.type_ = TransactionType::Eip7702;
        transaction.authorization_list = Some(vec![dummy_authorization()]);
        transaction = resign(transaction);

        // fund account
        set_balance(eth_accounts, &address, balance);

        // act
        let res = is_valid_ethereum_transaction_common(
            eth_accounts,
            &transaction,
            &block_constants,
            gas_price,
            transaction_da_fee(&transaction, &block_constants),
            &EvmLimits::default(),
        );
        assert_eq!(
            Validity::Valid(address, 100_000),
            res.expect("Verification should not have raise an error"),
            "Transaction should have been accepted"
        );
    }

    #[test]
    fn test_tx_is_valid_creation() {
        let mut host = MockKernelHost::default();
        let mut rk = MockRuntimeKeyspaces::init(&mut host).unwrap();
        let eth_accounts = rk.eth_accounts_mut();
        let block_constants = mock_block_constants();

        // setup
        let address = address_from_str("af1276cbb260bb13deddb4209ae99ae6e497f446");
        let gas_price = U256::from(21000);
        let fee_gas = gas_for_fees_no_data(&block_constants);
        let balance = U256::from(fee_gas + 100_000) * gas_price;
        let gas_limit = 100_000 + fee_gas;
        let mut transaction = valid_tx(gas_limit);
        transaction.to = None;
        transaction = resign(transaction);

        // fund account
        set_balance(eth_accounts, &address, balance);

        // act
        let res = is_valid_ethereum_transaction_common(
            eth_accounts,
            &transaction,
            &block_constants,
            gas_price,
            transaction_da_fee(&transaction, &block_constants),
            &EvmLimits::default(),
        );
        assert_eq!(
            Validity::Valid(address, 100_000),
            res.expect("Verification should not have raise an error"),
            "Transaction should have been accepted"
        );
    }

    #[test]
    fn test_tx_is_invalid_max_fee_less_than_base_fee() {
        let mut host = MockKernelHost::default();
        let mut rk = MockRuntimeKeyspaces::init(&mut host).unwrap();
        let eth_accounts = rk.eth_accounts_mut();
        let block_constants = mock_block_constants();

        // setup
        let gas_price = U256::from(21000);
        let max_gas_price = U256::one();
        // account doesnt have enough funds for execution
        let fee_gas = gas_for_fees_no_data(&block_constants);
        let gas_limit = 21000 + fee_gas;
        let mut transaction = valid_tx(gas_limit);
        // set a max base fee too low
        transaction.max_fee_per_gas = max_gas_price;
        transaction = resign(transaction);

        // act
        let res = is_valid_ethereum_transaction_common(
            eth_accounts,
            &transaction,
            &block_constants,
            gas_price,
            transaction_da_fee(&transaction, &block_constants),
            &EvmLimits::default(),
        );
        assert_eq!(
            Validity::InvalidMaxBaseFee,
            res.expect("Verification should not have raise an error"),
            "Transaction should have been rejected"
        );
    }

    #[test]
    fn test_tx_invalid_not_enough_gas_for_fee() {
        let mut host = MockKernelHost::default();
        let mut rk = MockRuntimeKeyspaces::init(&mut host).unwrap();
        let eth_accounts = rk.eth_accounts_mut();
        let block_constants = mock_block_constants();

        // setup
        let address = address_from_str("af1276cbb260bb13deddb4209ae99ae6e497f446");
        let gas_price = U256::from(21000);
        let balance = U256::from(21040) * gas_price;
        // fund account
        set_balance(eth_accounts, &address, balance);

        let gas_limit = 21040; // gas limit is not enough to cover fees
        let mut transaction = valid_tx(gas_limit);
        transaction.data = vec![1u8];
        transaction = resign(transaction);

        // act
        let res = is_valid_ethereum_transaction_common(
            eth_accounts,
            &transaction,
            &block_constants,
            gas_price,
            transaction_da_fee(&transaction, &block_constants),
            &EvmLimits::default(),
        );
        assert_eq!(
            Validity::InvalidNotEnoughGasForFees,
            res.expect("Verification should not have raise an error"),
            "Transaction should have been rejected"
        );

        let res = is_valid_ethereum_transaction_common(
            eth_accounts,
            &transaction,
            &block_constants,
            gas_price,
            Wei::ZERO,
            &EvmLimits::default(),
        );
        assert!(
            matches!(
                res.expect("Verification should not have raise an error"),
                Validity::Valid(_, _)
            ),
            "Transaction should have been accepted through delayed inbox"
        );
    }

    #[test]
    fn test_delayed_tx_invalid_below_intrinsic_gas() {
        let mut host = MockKernelHost::default();
        let mut rk = MockRuntimeKeyspaces::init(&mut host).unwrap();
        let eth_accounts = rk.eth_accounts_mut();
        let block_constants = mock_block_constants();

        let address = address_from_str("af1276cbb260bb13deddb4209ae99ae6e497f446");
        let gas_price = U256::from(21000);
        set_balance(eth_accounts, &address, U256::from(21000) * gas_price);

        for gas_limit in [0, 20999] {
            let res = is_valid_ethereum_transaction_common(
                eth_accounts,
                &valid_tx(gas_limit),
                &block_constants,
                gas_price,
                Wei::ZERO,
                &EvmLimits::default(),
            );
            assert_eq!(
                revm_refusal(InvalidTransaction::CallGasCostMoreThanGasLimit {
                    initial_gas: 21000,
                    gas_limit,
                }),
                res.expect("Verification should not have raise an error"),
                "Transaction with gas limit {gas_limit} should have been rejected"
            );
        }

        let res = is_valid_ethereum_transaction_common(
            eth_accounts,
            &valid_tx(21000),
            &block_constants,
            gas_price,
            Wei::ZERO,
            &EvmLimits::default(),
        );
        assert_eq!(
            Validity::Valid(address, 21000),
            res.expect("Verification should not have raise an error"),
            "Transaction covering its intrinsic gas should have been accepted"
        );
    }

    #[test]
    fn test_tx_invalid_below_intrinsic_gas() {
        let mut host = MockKernelHost::default();
        let mut rk = MockRuntimeKeyspaces::init(&mut host).unwrap();
        let eth_accounts = rk.eth_accounts_mut();
        let block_constants = mock_block_constants();

        let address = address_from_str("af1276cbb260bb13deddb4209ae99ae6e497f446");
        let gas_price = U256::from(21000);
        let fee_gas = gas_for_fees_no_data(&block_constants);
        set_balance(
            eth_accounts,
            &address,
            U256::from(fee_gas + 21000) * gas_price,
        );

        let res = is_valid_ethereum_transaction_common(
            eth_accounts,
            &valid_tx(fee_gas + 20999),
            &block_constants,
            gas_price,
            transaction_da_fee(&valid_tx(fee_gas + 20999), &block_constants),
            &EvmLimits::default(),
        );
        assert_eq!(
            revm_refusal(InvalidTransaction::CallGasCostMoreThanGasLimit {
                initial_gas: 21000,
                gas_limit: 20999,
            }),
            res.expect("Verification should not have raise an error"),
            "Transaction should have been rejected"
        );
    }

    #[test]
    fn test_tx_invalid_below_calldata_floor() {
        let mut host = MockKernelHost::default();
        let mut rk = MockRuntimeKeyspaces::init(&mut host).unwrap();
        let eth_accounts = rk.eth_accounts_mut();
        let block_constants = mock_block_constants();

        let address = address_from_str("af1276cbb260bb13deddb4209ae99ae6e497f446");
        let gas_price = U256::from(21000);
        // Non-zero calldata costs more in the floor than in the intrinsic gas, so
        // that initial_gas < floor_gas.
        let data = vec![1u8; 1000];
        let gas = calculate_initial_tx_gas(
            block_constants.spec_id,
            &data,
            false,
            0,
            0,
            0,
            None,
        );
        assert!(gas.initial_regular_gas < gas.floor_gas);
        let fee_gas = gas_for_fees(
            block_constants.block_fees.da_fee_per_byte(),
            block_constants.block_fees.minimum_base_fee_per_gas(),
            &data,
            &[],
            0,
        )
        .expect("should have been able to calculate fees");
        set_balance(
            eth_accounts,
            &address,
            U256::from(fee_gas + gas.floor_gas) * gas_price,
        );

        let below_floor = |gas_limit| {
            revm_refusal(InvalidTransaction::GasFloorMoreThanGasLimit {
                gas_floor: gas.floor_gas,
                gas_limit,
            })
        };
        for is_delayed in [false, true] {
            let fee_gas = if is_delayed { 0 } else { fee_gas };
            for (execution_gas, expected) in [
                (
                    gas.initial_regular_gas,
                    below_floor(gas.initial_regular_gas),
                ),
                (gas.floor_gas - 1, below_floor(gas.floor_gas - 1)),
                (gas.floor_gas, Validity::Valid(address, gas.floor_gas)),
            ] {
                let mut transaction = valid_tx(fee_gas + execution_gas);
                transaction.data = data.clone();
                let transaction = resign(transaction);
                let res = is_valid_ethereum_transaction_common(
                    eth_accounts,
                    &transaction,
                    &block_constants,
                    gas_price,
                    if is_delayed {
                        Wei::ZERO
                    } else {
                        transaction_da_fee(&transaction, &block_constants)
                    },
                    &EvmLimits::default(),
                );
                assert_eq!(
                    expected,
                    res.expect("Verification should not have raise an error"),
                    "Unexpected validity with execution gas {execution_gas} (delayed: {is_delayed})"
                );
            }
        }
    }

    #[test]
    fn test_delayed_creation_invalid_below_intrinsic_gas() {
        let mut host = MockKernelHost::default();
        let mut rk = MockRuntimeKeyspaces::init(&mut host).unwrap();
        let eth_accounts = rk.eth_accounts_mut();
        let block_constants = mock_block_constants();

        let address = address_from_str("af1276cbb260bb13deddb4209ae99ae6e497f446");
        let gas_price = U256::from(21000);
        // A creation's intrinsic gas exceeds both 21000 and its floor.
        let gas =
            calculate_initial_tx_gas(block_constants.spec_id, &[], true, 0, 0, 0, None);
        let initial_gas = gas.initial_regular_gas;
        assert!(initial_gas > gas.floor_gas.max(21000));
        set_balance(eth_accounts, &address, U256::from(initial_gas) * gas_price);

        for (gas_limit, expected) in [
            (
                initial_gas - 1,
                revm_refusal(InvalidTransaction::CallGasCostMoreThanGasLimit {
                    initial_gas,
                    gas_limit: initial_gas - 1,
                }),
            ),
            (initial_gas, Validity::Valid(address, initial_gas)),
        ] {
            let mut transaction = valid_tx(gas_limit);
            transaction.to = None;
            let res = is_valid_ethereum_transaction_common(
                eth_accounts,
                &resign(transaction),
                &block_constants,
                gas_price,
                Wei::ZERO,
                &EvmLimits::default(),
            );
            assert_eq!(
                expected,
                res.expect("Verification should not have raise an error"),
                "Unexpected validity with gas limit {gas_limit}"
            );
        }
    }

    #[test]
    fn test_tx_valid_below_calldata_floor_before_prague() {
        let mut host = MockKernelHost::default();
        let mut rk = MockRuntimeKeyspaces::init(&mut host).unwrap();
        let eth_accounts = rk.eth_accounts_mut();
        let mut block_constants = mock_block_constants();
        block_constants.spec_id = SpecId::CANCUN;

        let address = address_from_str("af1276cbb260bb13deddb4209ae99ae6e497f446");
        let gas_price = U256::from(21000);
        let data = vec![1u8; 1000];
        let gas = calculate_initial_tx_gas(
            block_constants.spec_id,
            &data,
            false,
            0,
            0,
            0,
            None,
        );
        assert_eq!(gas.floor_gas, 0);
        set_balance(
            eth_accounts,
            &address,
            U256::from(gas.initial_regular_gas) * gas_price,
        );

        let mut transaction = valid_tx(gas.initial_regular_gas);
        transaction.data = data;
        let res = is_valid_ethereum_transaction_common(
            eth_accounts,
            &resign(transaction),
            &block_constants,
            gas_price,
            Wei::ZERO,
            &EvmLimits::default(),
        );
        assert_eq!(
            Validity::Valid(address, gas.initial_regular_gas),
            res.expect("Verification should not have raise an error"),
            "Before Prague, the intrinsic gas should be enough"
        );
    }

    /// Build a dummy CRAC receipt with the given internal operations.
    pub(crate) fn dummy_crac_receipt(
        internals: Vec<tezos_tezlink::operation_result::InternalOperationSum>,
    ) -> tezos_tezlink::block::AppliedOperation {
        use tezos_crypto_rs::hash::{BlockHash, OperationHash, UnknownSignature};
        use tezos_data_encoding::types::Narith;
        use tezos_tezlink::operation::{
            ManagerOperation, ManagerOperationContent, Parameters, TransferContent,
        };
        use tezos_tezlink::operation_result::{
            ContentResult, OperationBatchWithMetadata, OperationDataAndMetadata,
            OperationResult, OperationResultSum, OperationWithMetadata, TransferSuccess,
            TransferTarget,
        };
        let signature = UnknownSignature::try_from([0u8; 64].as_slice()).unwrap();
        let source = tezos_smart_rollup::types::PublicKeyHash::from_b58check(
            "tz1Ke2h7sDdakHJQh8WX4Z372du1KChsksyU",
        )
        .unwrap();
        let destination = tezos_protocol::contract::Contract::Originated(
            tezos_crypto_rs::hash::ContractKt1Hash::from_base58_check(
                "KT18amZmM5W7qDWVt2pH6uj7sCEd3kbzLrHT",
            )
            .unwrap(),
        );
        tezos_tezlink::block::AppliedOperation {
            hash: OperationHash::default(),
            branch: BlockHash::default(),
            op_and_receipt: OperationDataAndMetadata::OperationWithMetadata(
                OperationBatchWithMetadata {
                    operations: vec![OperationWithMetadata {
                        content: ManagerOperationContent::Transaction(ManagerOperation {
                            source,
                            fee: Narith(0u64.into()),
                            counter: Narith(0u64.into()),
                            gas_limit: Narith(0u64.into()),
                            storage_limit: Narith(0u64.into()),
                            operation: TransferContent {
                                amount: Narith(0u64.into()),
                                destination,
                                parameters: Parameters {
                                    entrypoint: mir::ast::Entrypoint::default(),
                                    value: vec![],
                                },
                            },
                        }),
                        receipt: OperationResultSum::Transfer(OperationResult {
                            balance_updates: vec![],
                            result: ContentResult::Applied(TransferTarget::from(
                                TransferSuccess::default(),
                            )),
                            internal_operation_results: internals,
                        }),
                    }],
                    signature,
                },
            ),
        }
    }

    pub(crate) fn make_transfer(
        nonce: u16,
        amount: u64,
    ) -> tezos_tezlink::operation_result::InternalOperationSum {
        use tezos_crypto_rs::hash::ContractKt1Hash;
        let contract = tezos_protocol::contract::Contract::Originated(
            ContractKt1Hash::from_base58_check("KT18amZmM5W7qDWVt2pH6uj7sCEd3kbzLrHT")
                .unwrap(),
        );
        make_transfer_with_contract(contract, nonce, amount)
    }

    /// An applied internal transfer of `amount` mutez from `contract`
    /// to itself, with nonce `nonce`.
    pub fn make_transfer_with_contract(
        contract: tezos_protocol::contract::Contract,
        nonce: u16,
        amount: u64,
    ) -> tezos_tezlink::operation_result::InternalOperationSum {
        use tezos_data_encoding::types::Narith;
        use tezos_tezlink::operation::{Parameters, TransferContent};
        use tezos_tezlink::operation_result::{
            ContentResult, InternalContentWithMetadata, InternalOperationSum,
            TransferSuccess, TransferTarget,
        };
        InternalOperationSum::Transfer(InternalContentWithMetadata {
            sender: contract.clone(),
            nonce,
            content: TransferContent {
                amount: Narith(amount.into()),
                destination: contract,
                parameters: Parameters {
                    entrypoint: mir::ast::Entrypoint::default(),
                    value: vec![],
                },
            },
            result: ContentResult::Applied(TransferTarget::from(
                TransferSuccess::default(),
            )),
        })
    }

    fn make_crac_event(
        nonce: u16,
    ) -> tezos_tezlink::operation_result::InternalOperationSum {
        use tezos_data_encoding::types::Narith;
        use tezos_execution::NULL_PKH;
        use tezos_tezlink::operation_result::{
            ContentResult, EventContent, EventSuccess, InternalContentWithMetadata,
            InternalOperationSum, MichelineExpr,
        };
        InternalOperationSum::Event(InternalContentWithMetadata {
            sender: tezos_protocol::contract::Contract::Implicit(
                tezos_smart_rollup::types::PublicKeyHash::from_b58check(NULL_PKH)
                    .unwrap(),
            ),
            nonce,
            content: EventContent {
                tag: Some(mir::ast::Entrypoint::from_string_unchecked(
                    tezos_execution::enshrined_contracts::SYNTHETIC_CRAC_EVENT_TAG.into(),
                )),
                payload: Some(MichelineExpr(vec![
                    0x01, 0x00, 0x00, 0x00, 0x03, 0x31, 0x2d, 0x30,
                ])),
                ty: MichelineExpr(vec![0x03, 0x68]),
            },
            result: ContentResult::Applied(EventSuccess {
                consumed_milligas: Narith(0u64.into()),
            }),
        })
    }

    fn extract_nonces(receipt: &tezos_tezlink::block::AppliedOperation) -> Vec<u16> {
        use tezos_tezlink::operation_result::{
            InternalOperationSum, OperationDataAndMetadata, OperationResultSum,
        };
        let OperationDataAndMetadata::OperationWithMetadata(ref batch) =
            receipt.op_and_receipt;
        let Some(op) = batch.operations.first() else {
            return vec![];
        };
        let OperationResultSum::Transfer(ref result) = op.receipt else {
            return vec![];
        };
        result
            .internal_operation_results
            .iter()
            .map(|iop| match iop {
                InternalOperationSum::Transfer(m) => m.nonce,
                InternalOperationSum::Origination(m) => m.nonce,
                InternalOperationSum::Event(m) => m.nonce,
            })
            .collect()
    }

    fn extract_amounts(receipt: &tezos_tezlink::block::AppliedOperation) -> Vec<u64> {
        use tezos_tezlink::operation_result::{
            InternalOperationSum, OperationDataAndMetadata, OperationResultSum,
        };
        let OperationDataAndMetadata::OperationWithMetadata(ref batch) =
            receipt.op_and_receipt;
        let Some(op) = batch.operations.first() else {
            return vec![];
        };
        let OperationResultSum::Transfer(ref result) = op.receipt else {
            return vec![];
        };
        result
            .internal_operation_results
            .iter()
            .filter_map(|iop| match iop {
                InternalOperationSum::Transfer(m) => {
                    Some(m.content.amount.0.clone().try_into().unwrap())
                }
                _ => None,
            })
            .collect()
    }

    /// Mutate a dummy CRAC receipt to carry a `Failed` top-level, matching
    /// what `build_failed_crac_receipt` produces in production.
    fn make_top_level_failed(receipt: &mut tezos_tezlink::block::AppliedOperation) {
        use tezos_tezlink::operation_result::{
            ApplyOperationError, ApplyOperationErrors, ContentResult,
            OperationDataAndMetadata, OperationResultSum, TransferError,
        };
        let OperationDataAndMetadata::OperationWithMetadata(ref mut batch) =
            receipt.op_and_receipt;
        for op in batch.operations.iter_mut() {
            if let OperationResultSum::Transfer(ref mut result) = op.receipt {
                result.result = ContentResult::Failed(ApplyOperationErrors::from(
                    ApplyOperationError::Transfer(
                        TransferError::MirAddressUnsupportedError,
                    ),
                ));
            }
        }
    }

    fn top_level_is_applied(receipt: &tezos_tezlink::block::AppliedOperation) -> bool {
        use tezos_tezlink::operation_result::{
            ContentResult, OperationDataAndMetadata, OperationResultSum,
        };
        let OperationDataAndMetadata::OperationWithMetadata(ref batch) =
            receipt.op_and_receipt;
        batch.operations.first().is_some_and(|op| {
            matches!(op.receipt, OperationResultSum::Transfer(ref r) if matches!(r.result, ContentResult::Applied(_)))
        })
    }

    /// Multiple failed CRACs from the same EVM transaction must merge into
    /// a single top-level Michelson operation, per RFC principle 6
    /// ("CRAC-ID per top-level transaction"). Currently
    /// `drain_pending_crac_receipts` only merges successful receipts and
    /// passes failed receipts through as-is, producing N separate ops.
    #[test]
    fn test_drain_merges_multiple_failed_receipts() {
        use tezosx_journal::{CracId, TezosXJournal};
        let mut journal = TezosXJournal::new(
            CracId::new(1, 0),
            TezosXHashes::zero(),
            tezos_ethereum::block::BlockConstants::dummy(),
        );
        journal
            .michelson
            .push_failed_crac_receipt(dummy_crac_receipt(vec![
                make_crac_event(0),
                make_transfer(1, 100),
            ]));
        journal
            .michelson
            .push_failed_crac_receipt(dummy_crac_receipt(vec![make_transfer(2, 200)]));
        journal
            .michelson
            .push_failed_crac_receipt(dummy_crac_receipt(vec![make_transfer(3, 300)]));

        let result = super::drain_pending_crac_receipts(&mut journal);

        assert_eq!(
            result.len(),
            1,
            "RFC principle 6: failed receipts from same EVM tx must be merged \
             into a single top-level Michelson operation"
        );
        assert_eq!(
            extract_amounts(&result[0]),
            vec![100, 200, 300],
            "all transfers preserved in execution order"
        );
        assert_eq!(
            extract_nonces(&result[0]),
            vec![0, 1, 2, 3],
            "single CRAC event at the front, then transfers"
        );
    }

    /// When a merge contains at least one successful CRAC, the top-level
    /// `ContentResult` must be `Applied`.  Leaving it as `Failed`
    /// (inherited from the first-executed receipt) would produce the
    /// L1-invalid combination of `Applied` internals under a `Failed`
    /// parent.
    #[test]
    fn test_drain_mixed_forces_applied_top_level() {
        use tezosx_journal::{CracId, TezosXJournal};
        let mut journal = TezosXJournal::new(
            CracId::new(1, 0),
            TezosXHashes::zero(),
            tezos_ethereum::block::BlockConstants::dummy(),
        );
        // First-executed CRAC fails (top=Failed in the source receipt),
        // second one succeeds.
        let mut failed = dummy_crac_receipt(vec![make_transfer(0, 100)]);
        make_top_level_failed(&mut failed);
        journal.michelson.push_failed_crac_receipt(failed);
        journal
            .michelson
            .push_pending_crac_receipt(dummy_crac_receipt(vec![make_transfer(1, 200)]));

        let result = super::drain_pending_crac_receipts(&mut journal);
        assert_eq!(result.len(), 1);
        assert!(
            top_level_is_applied(&result[0]),
            "mixed failed+pending merge must expose an Applied top-level to \
             avoid Applied-internals-under-Failed-parent"
        );
    }

    /// All-failed merges keep their `Failed` top-level (RFC Example 4) —
    /// the forcing only triggers when at least one CRAC succeeded.
    #[test]
    fn test_drain_all_failed_keeps_failed_top_level() {
        use tezosx_journal::{CracId, TezosXJournal};
        let mut journal = TezosXJournal::new(
            CracId::new(1, 0),
            TezosXHashes::zero(),
            tezos_ethereum::block::BlockConstants::dummy(),
        );
        let mut r1 = dummy_crac_receipt(vec![make_transfer(0, 100)]);
        make_top_level_failed(&mut r1);
        let mut r2 = dummy_crac_receipt(vec![make_transfer(1, 200)]);
        make_top_level_failed(&mut r2);
        journal.michelson.push_failed_crac_receipt(r1);
        journal.michelson.push_failed_crac_receipt(r2);

        let result = super::drain_pending_crac_receipts(&mut journal);
        assert_eq!(result.len(), 1);
        assert!(
            !top_level_is_applied(&result[0]),
            "all-failed merge must keep Failed top-level"
        );
    }

    /// When failed and successful CRAC receipts are interleaved within
    /// one EVM transaction, the merged internal operations must reflect
    /// execution order — not all-failed-before-all-pending.
    ///
    /// Simulates: `try { CRAC_1 } catch {}; CRAC_2; try { CRAC_3 } catch {}`
    /// where CRAC_1 and CRAC_3 fail, CRAC_2 succeeds.
    #[test]
    fn test_drain_preserves_interleaved_execution_order() {
        use tezosx_journal::{CracId, TezosXJournal};
        let mut journal = TezosXJournal::new(
            CracId::new(1, 0),
            TezosXHashes::zero(),
            tezos_ethereum::block::BlockConstants::dummy(),
        );
        // Execution order: failed(100), pending(200), failed(300)
        journal
            .michelson
            .push_failed_crac_receipt(dummy_crac_receipt(vec![
                make_crac_event(0),
                make_transfer(1, 100),
            ]));
        journal
            .michelson
            .push_pending_crac_receipt(dummy_crac_receipt(vec![make_transfer(2, 200)]));
        journal
            .michelson
            .push_failed_crac_receipt(dummy_crac_receipt(vec![make_transfer(3, 300)]));

        let result = super::drain_pending_crac_receipts(&mut journal);

        assert_eq!(result.len(), 1);
        assert_eq!(
            extract_amounts(&result[0]),
            vec![100, 200, 300],
            "internal transfers must appear in execution order, not \
             all-failed-before-all-pending"
        );
    }

    /// Merging two CRAC receipts appends all ops and preserves nonces.
    ///
    /// Receipt 1: [Event("cross_runtime_call", nonce=0), Transfer(M_1, nonce=1, amount=100)]
    /// Receipt 2: [Event("cross_runtime_call", nonce=2), Transfer(M_2, nonce=3, amount=200)]
    ///
    /// Each frame keeps its own marker pair; merge just appends.
    /// Nonces are block-global (assigned at creation time) so no renumbering.
    #[test]
    fn test_merge_crac_internals_preserves_nonces() {
        let receipt_1 =
            dummy_crac_receipt(vec![make_crac_event(0), make_transfer(1, 100)]);
        let receipt_2 =
            dummy_crac_receipt(vec![make_crac_event(2), make_transfer(3, 200)]);

        let mut receipts = vec![receipt_1, receipt_2];
        let rest = receipts.split_off(1);
        let target = &mut receipts[0];
        for other in rest {
            super::merge_crac_internals(target, other);
        }

        // All ops from both receipts are present in order: 0, 1, 2, 3.
        assert_eq!(
            extract_nonces(target),
            vec![0, 1, 2, 3],
            "nonces must be preserved from creation time, all ops present"
        );

        // Transfer ordering: M_1 (100), then M_2 (200)
        assert_eq!(
            extract_amounts(target),
            vec![100, 200],
            "transfers must be in receipt order"
        );

        // Both frames' begin markers are retained.
        use tezos_tezlink::operation_result::{
            InternalOperationSum, OperationDataAndMetadata, OperationResultSum,
        };
        let OperationDataAndMetadata::OperationWithMetadata(ref batch) =
            target.op_and_receipt;
        let OperationResultSum::Transfer(ref result) = batch.operations[0].receipt else {
            panic!("expected Transfer receipt");
        };
        assert_eq!(
            result.internal_operation_results.len(),
            4,
            "2 events + 2 transfers, no deduplication"
        );
        assert!(
            matches!(
                result.internal_operation_results[0],
                InternalOperationSum::Event(_)
            ),
            "first internal op is the begin marker of frame 1"
        );
        assert!(
            matches!(
                result.internal_operation_results[2],
                InternalOperationSum::Event(_)
            ),
            "third internal op is the begin marker of frame 2"
        );
    }

    /// L2-1727: `renumber_nonces` assigns block-sequential nonces and rejects
    /// at L1's cap instead of saturating the `u16` into duplicates.
    #[test]
    fn test_renumber_nonces_rejects_at_cap() {
        use mir::interpreter::MAX_INTERNAL_OPERATIONS;
        use tezos_crypto_rs::hash::ContractKt1Hash;
        use tezos_tezlink::operation_result::ApplyOperationError;
        let cap = MAX_INTERNAL_OPERATIONS as usize; // 65_535

        let block_of = |total: usize| {
            // Spread internal ops across two operations to exercise the
            // cross-operation, never-reset block counter.
            let first = total / 2;
            let contract = tezos_protocol::contract::Contract::Originated(
                ContractKt1Hash::from_base58_check(
                    "KT18amZmM5W7qDWVt2pH6uj7sCEd3kbzLrHT",
                )
                .unwrap(),
            );
            let transfer = |_| make_transfer_with_contract(contract.clone(), 0, 0);
            vec![
                dummy_crac_receipt((0..first).map(transfer).collect()),
                dummy_crac_receipt((first..total).map(transfer).collect()),
            ]
        };

        // At the cap (65_535 ops): Ok, nonces 0..=65_534, all distinct.
        let mut ok = block_of(cap);
        super::renumber_nonces(&mut ok).expect("at-cap block must be accepted");
        let nonces: Vec<u16> = ok.iter().flat_map(extract_nonces).collect();
        assert_eq!(nonces, (0..cap as u16).collect::<Vec<_>>());
        assert_eq!(*nonces.iter().max().unwrap(), 65_534);

        // One past the cap: rejected, not saturated into a duplicate 65_535.
        let mut over = block_of(cap + 1);
        assert!(matches!(
            super::renumber_nonces(&mut over),
            Err(ApplyOperationError::InternalOperationNonceOverflow(_))
        ));
    }

    mod block_gas {
        use super::super::BlockGas;
        use primitive_types::U256;
        use revm::context::result::{ExecutionResult, Output, ResultGas, SuccessReason};
        use revm::primitives::{hardfork::SpecId, Bytes};

        fn success(total: u64, refunded: u64, floor: u64) -> ExecutionResult {
            ExecutionResult::Success {
                reason: SuccessReason::Stop,
                gas: ResultGas::default()
                    .with_total_gas_spent(total)
                    .with_refunded(refunded)
                    .with_floor_gas(floor),
                logs: vec![],
                output: Output::Call(Bytes::new()),
            }
        }

        // A receipt gas of 70_000: 60_000 of execution and 10_000 of DA fee.
        const OVERALL: u64 = 70_000;

        #[test]
        fn refunds_are_counted_from_amsterdam() {
            let result = success(100_000, 40_000, 0);
            let gas =
                BlockGas::of_result(SpecId::AMSTERDAM, &result, U256::from(OVERALL));
            assert_eq!(gas.execution, 100_000);
            // 60_000 of execution after refunds became 100_000, DA unchanged.
            assert_eq!(gas.overall, U256::from(110_000));
        }

        #[test]
        fn refunds_are_not_counted_before_amsterdam() {
            let result = success(100_000, 40_000, 0);
            let gas = BlockGas::of_result(SpecId::OSAKA, &result, U256::from(OVERALL));
            assert_eq!(gas.execution, 60_000);
            assert_eq!(gas.overall, U256::from(OVERALL));
        }

        #[test]
        fn floor_bounds_the_gas_from_amsterdam() {
            // Spent 30_000 with 5_000 refunded, but the floor is 50_000: the
            // user is charged the floor, and the block counts the floor.
            let result = success(30_000, 5_000, 50_000);
            let gas = BlockGas::of_result(SpecId::AMSTERDAM, &result, U256::from(60_000));
            assert_eq!(gas.execution, 50_000);
            assert_eq!(gas.overall, U256::from(60_000));
        }

        #[test]
        fn floor_between_charged_and_total_gas() {
            // Spent 100_000 with 20_000 refunded, floor 90_000: the user is
            // charged the floor, the block counts the gas before refunds.
            let result = success(100_000, 20_000, 90_000);
            let gas =
                BlockGas::of_result(SpecId::AMSTERDAM, &result, U256::from(OVERALL));
            assert_eq!(gas.execution, 100_000);
            assert_eq!(gas.overall, U256::from(OVERALL + 10_000));
        }

        #[test]
        fn no_refund_means_no_difference() {
            let result = success(100_000, 0, 0);
            let amsterdam =
                BlockGas::of_result(SpecId::AMSTERDAM, &result, U256::from(OVERALL));
            let osaka = BlockGas::of_result(SpecId::OSAKA, &result, U256::from(OVERALL));
            assert_eq!(amsterdam.execution, osaka.execution);
            assert_eq!(amsterdam.overall, osaka.overall);
        }
    }
}
