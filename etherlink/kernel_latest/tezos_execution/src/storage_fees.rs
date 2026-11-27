// SPDX-FileCopyrightText: 2026 Functori <contact@functori.com>
//
// SPDX-License-Identifier: MIT

//! Storage-fee accounting: charges the cost of the storage
//! allocated by a manager operation to its source and records
//! the matching balance updates on the receipt.

use num_bigint::{BigUint, TryFromBigIntError};
use num_traits::ops::checked::CheckedSub;
#[cfg(test)]
use num_traits::Zero;
use tezos_data_encoding::types::Zarith;
use tezos_smart_rollup_keyspace::KeySpace;
use tezos_tezlink::operation::{OriginationContent, RevealContent, TransferContent};
use tezos_tezlink::operation_result::{
    ApplyOperationError, Balance, BalanceUpdate, ContentResult, EventContent,
    InternalContentWithMetadata, InternalOperationSum, OperationKind, OriginationSuccess,
    TransferError, TransferTarget, UpdateOrigin,
};
use tezosx_types::Mutez;

use crate::account_storage::TezosAccount;
use crate::burn_tez;

// Do NOT simply change this value. To change it, we will need (1) to bump the storage version, and
// (2) to make the constants returned by the node dependent on the current storage version.
// Alternatively, we can read it from the durable storage and default to this value.
pub const COST_PER_BYTES: u64 = 1;
// Values from src/proto_023_PtSeouLo/lib_parameters/default_parameters.ml.
pub const ORIGINATION_SIZE: u64 = 257;
pub const HARD_STORAGE_LIMIT_PER_OPERATION: u64 = 60_000;

/// A storage fee in mutez.
#[derive(Default, Clone, Copy, Debug, PartialEq, Eq)]
pub struct StorageFee(Mutez);

impl From<StorageFee> for Mutez {
    fn from(val: StorageFee) -> Self {
        val.0
    }
}

/// Mutez cost of `bytes` bytes: `bytes × COST_PER_BYTES`, checked.
/// `bytes` is a byte count, not a mutez amount — the multiplication
/// happens in `u64` and only the resulting product is narrowed into
/// the mutez domain. Errs if `bytes` does not fit `u64` (cannot happen
/// for a byte count bounded by [`HARD_STORAGE_LIMIT_PER_OPERATION`]),
/// if the product overflows `u64`, or if the product overflows the
/// mutez domain.
fn mutez_cost_for_bytes(bytes: &BigUint) -> Result<Mutez, TransferError> {
    let bytes = u64::try_from(bytes).map_err(|e: TryFromBigIntError<()>| {
        TransferError::StorageFeesConversion(e.to_string())
    })?;
    let cost = bytes.checked_mul(COST_PER_BYTES).ok_or_else(|| {
        TransferError::StorageFeesConversion(
            "storage byte cost overflowed u64".to_string(),
        )
    })?;
    Mutez::try_from(cost).map_err(|e| TransferError::StorageFeesConversion(e.to_string()))
}

/// Remaining storage limit of an operation.
#[derive(Debug)]
pub struct StorageBudget {
    remaining: BigUint,
    delegated_consumed: Mutez,
}

impl StorageBudget {
    pub fn new(storage_limit: BigUint) -> Self {
        Self {
            remaining: storage_limit,
            delegated_consumed: Mutez::ZERO,
        }
    }

    /// Consumes `bytes`; `OperationQuotaExceeded` past the limit.
    fn consume(&mut self, bytes: &BigUint) -> Result<(), ApplyOperationError> {
        self.remaining = self
            .remaining
            .checked_sub(bytes)
            .ok_or(ApplyOperationError::OperationQuotaExceeded)?;
        Ok(())
    }

    /// Consumes the bytes of `cost`, a part of the operation's delegated
    /// storage cost: all the parts together consume the bytes of their
    /// sum. `OperationQuotaExceeded` past the limit.
    fn consume_delegated(&mut self, cost: Mutez) -> Result<(), ApplyOperationError> {
        let consumed = self.delegated_consumed.checked_add(cost).map_err(|e| {
            ApplyOperationError::Transfer(TransferError::StorageFeesConversion(
                e.to_string(),
            ))
        })?;
        // Dividing each part on its own would drop the remainder of each
        // division; the difference of the running sums carries it to the
        // next part.
        let bytes = consumed.as_u64() / COST_PER_BYTES
            - self.delegated_consumed.as_u64() / COST_PER_BYTES;
        self.delegated_consumed = consumed;
        self.consume(&BigUint::from(bytes))
    }

    #[cfg(test)]
    pub(crate) fn remaining(&self) -> &BigUint {
        &self.remaining
    }
}

/// Burns the cost of `nb_consumed_bytes` bytes from the payer and
/// returns the cost. Consumes `nb_consumed_bytes` from `budget`.
fn burn_storage_fee(
    tez_accounts: &mut impl KeySpace,
    payer: &impl TezosAccount,
    budget: &mut StorageBudget,
    nb_consumed_bytes: &Zarith,
) -> Result<StorageFee, ApplyOperationError> {
    let nb_consumed_bytes = BigUint::try_from(&nb_consumed_bytes.0).map_err(
        |e: num_bigint::TryFromBigIntError<()>| {
            ApplyOperationError::Transfer(TransferError::StorageFeesConversion(
                e.to_string(),
            ))
        },
    )?;

    budget.consume(&nb_consumed_bytes)?;

    let to_burn = mutez_cost_for_bytes(&nb_consumed_bytes)
        .map_err(ApplyOperationError::Transfer)?;
    if to_burn == Mutez::ZERO {
        return Ok(StorageFee::default());
    }
    burn_tez(tez_accounts, payer, to_burn).map_err(|err| match err {
        TransferError::BalanceTooLow(btl) => {
            ApplyOperationError::CannotPayStorageFee(btl)
        }
        other => ApplyOperationError::Transfer(other),
    })?;
    Ok(StorageFee(to_burn))
}

/// Builds the two balance updates that record a storage fee of `fee`
/// mutez in a Tezos receipt: a debit of `payer` and a credit of
/// `StorageFees`.
///
/// Returns an empty vector when `fee` is zero.
fn compute_storage_balance_updates(
    payer: &impl TezosAccount,
    fee: Mutez,
) -> Vec<BalanceUpdate> {
    if fee == Mutez::ZERO {
        return vec![];
    }
    let changes: i64 = fee.into();
    let source_update = BalanceUpdate {
        balance: Balance::Account(payer.contract()),
        changes: -changes,
        update_origin: UpdateOrigin::BlockApplication,
    };
    let block_fees = BalanceUpdate {
        balance: Balance::StorageFees,
        changes,
        update_origin: UpdateOrigin::BlockApplication,
    };
    vec![source_update, block_fees]
}

/// Append the `Debited(payer) / Credited(StorageFees)` pair for a
/// delegated storage cost to a top-level content's
/// `balance_updates`, going through
/// [`OperationStorageFees::extend_success_balance_updates`]. No-op
/// on `mutez_cost == 0`, on non-Applied content, and on kinds whose
/// success carries no `balance_updates` field ([`RevealSuccess`],
/// [`EventSuccess`]).
pub fn add_delegated_storage_fee_balance_updates_to_content<M: OperationStorageFees>(
    payer: &impl TezosAccount,
    content: &mut ContentResult<M>,
    mutez_cost: Mutez,
) {
    if mutez_cost == Mutez::ZERO {
        return;
    }
    if let ContentResult::Applied(success) = content {
        let pair = compute_storage_balance_updates(payer, mutez_cost);
        M::extend_success_balance_updates(success, pair);
    }
}

/// Returns the mutez cost of allocating `nb_consumed_bytes`:
/// `nb_consumed_bytes × COST_PER_BYTES`. Pure: no payer debit, no
/// `storage_limit` consumption, no host access. Errors on a
/// negative-sign `Zarith` (cannot happen on a receipt's
/// `paid_storage_size_diff`).
fn storage_fee_for_bytes(nb_consumed_bytes: &Zarith) -> Result<Mutez, TransferError> {
    let bytes = BigUint::try_from(&nb_consumed_bytes.0)
        .map_err(|e| TransferError::StorageFeesConversion(e.to_string()))?;
    mutez_cost_for_bytes(&bytes)
}

/// Charge `mutez_cost`, a part of the operation's delegated storage
/// cost, against the payer.
///
/// - Consumes the bytes of the part from `budget`; overshoot raises
///   `OperationQuotaExceeded`.
/// - Burns the mutez against the payer's balance; insufficient balance raises
///   `CannotPayStorageFee`.
///
/// No-op on `mutez_cost == 0`.
pub fn burn_storage_cost(
    tez_accounts: &mut impl KeySpace,
    payer: &impl TezosAccount,
    budget: &mut StorageBudget,
    mutez_cost: Mutez,
) -> Result<(), ApplyOperationError> {
    if mutez_cost == Mutez::ZERO {
        return Ok(());
    }

    budget.consume_delegated(mutez_cost)?;

    burn_tez(tez_accounts, payer, mutez_cost).map_err(|err| match err {
        TransferError::BalanceTooLow(btl) => {
            ApplyOperationError::CannotPayStorageFee(btl)
        }
        other => ApplyOperationError::Transfer(other),
    })?;
    Ok(())
}

/// Charge the payer for the storage allocated by `success`: walk the
/// per-kind byte-burn sequence (debiting the payer and consuming
/// `budget` at each step), then render the
/// resulting balance-update pairs on `success.balance_updates` in
/// the per-kind display order.
pub fn burn_storage_fees<M, A>(
    tez_accounts: &mut impl KeySpace,
    payer: &A,
    budget: &mut StorageBudget,
    success: &mut M::Success,
) -> Result<(), ApplyOperationError>
where
    M: OperationStorageFees,
    A: TezosAccount,
{
    let storage_fees = M::build_storage_fees(success, |bytes| {
        burn_storage_fee(tez_accounts, payer, budget, bytes)
    })?;
    M::write_balance_updates(success, storage_fees, |fee| {
        Ok::<_, ApplyOperationError>(compute_storage_balance_updates(payer, fee.into()))
    })?;
    Ok(())
}

/// Charge the payer for the storage allocated by `content`, when its
/// status is `Applied`. No-op on every other status: a non-Applied
/// content result records work that did not allocate anything (Failed,
/// Skipped) or that has been rolled back (BackTracked).
pub fn burn_content_storage_fees<KS: KeySpace, M: OperationStorageFees>(
    tez_accounts: &mut KS,
    payer: &impl TezosAccount,
    budget: &mut StorageBudget,
    content: &mut ContentResult<M>,
) -> Result<(), ApplyOperationError> {
    match content {
        ContentResult::Applied(success) => {
            burn_storage_fees::<M, _>(tez_accounts, payer, budget, success)
        }
        _ => Ok(()),
    }
}

/// Charge the payer for the storage that `content` allocated, and
/// return the `balance_updates` that it carries once charged: the fee
/// pairs spliced in the order of the kind. Walks the per-kind
/// byte-burn sequence, debiting the payer and consuming `budget` at
/// each step; the first error stops the
/// walk. `content` is not written. `None` when `content` is not
/// `Applied`: it allocated nothing.
fn charge_content_storage_fees<M: OperationStorageFees>(
    tez_accounts: &mut impl KeySpace,
    payer: &impl TezosAccount,
    budget: &mut StorageBudget,
    content: &ContentResult<M>,
) -> Result<Option<Vec<BalanceUpdate>>, ApplyOperationError> {
    let ContentResult::Applied(success) = content else {
        return Ok(None);
    };
    let storage_fees = M::build_storage_fees(success, |bytes| {
        burn_storage_fee(tez_accounts, payer, budget, bytes)
    })?;
    let updates = M::render_balance_updates(success, storage_fees, |fee| {
        Ok::<_, ApplyOperationError>(compute_storage_balance_updates(payer, fee.into()))
    })?;
    Ok(Some(updates))
}

/// Charge the payer for the storage that the internal operation `op`
/// allocated, then for `delegated_storage_cost`, and return the
/// `balance_updates` of its receipt once charged: the fee pairs, then
/// the pair of `delegated_storage_cost`. `op` is not written. Charges
/// nothing and returns `None` when `op` is not `Applied` or is an event.
pub fn charge_internal_op_storage_fees(
    tez_accounts: &mut impl KeySpace,
    payer: &impl TezosAccount,
    budget: &mut StorageBudget,
    op: &InternalOperationSum,
    delegated_storage_cost: Mutez,
) -> Result<Option<Vec<BalanceUpdate>>, ApplyOperationError> {
    let charged = match op {
        InternalOperationSum::Transfer(meta) => {
            charge_content_storage_fees(tez_accounts, payer, budget, &meta.result)
        }
        InternalOperationSum::Origination(meta) => {
            charge_content_storage_fees(tez_accounts, payer, budget, &meta.result)
        }
        InternalOperationSum::Event(_) => return Ok(None),
    }?;
    let Some(mut updates) = charged else {
        return Ok(None);
    };
    burn_storage_cost(tez_accounts, payer, budget, delegated_storage_cost)?;
    updates.extend(compute_storage_balance_updates(
        payer,
        delegated_storage_cost,
    ));
    Ok(Some(updates))
}

pub fn compute_storage_fees<M: OperationStorageFees>(
    success: &M::Success,
) -> Result<Mutez, TransferError> {
    let mut total = Mutez::ZERO;
    let _: M::StorageFees = M::build_storage_fees(success, |bytes| {
        let fee = storage_fee_for_bytes(bytes)?;
        total = total
            .checked_add(fee)
            .map_err(|e| TransferError::StorageFeesConversion(e.to_string()))?;
        Ok::<StorageFee, TransferError>(StorageFee(fee))
    })?;
    Ok(total)
}

fn compute_content_storage_fees<M: OperationStorageFees>(
    content: &ContentResult<M>,
) -> Result<Mutez, TransferError> {
    match content {
        ContentResult::Applied(success) => compute_storage_fees::<M>(success),
        _ => Ok(Mutez::ZERO),
    }
}

fn compute_internal_meta_storage_fees<M: OperationStorageFees>(
    meta: &InternalContentWithMetadata<M>,
) -> Result<Mutez, TransferError> {
    compute_content_storage_fees(&meta.result)
}

/// Sum the per-kind storage-fee components of a single internal
/// operation, dispatching on its [`InternalOperationSum`] variant.
pub fn compute_internal_op_storage_fees(
    op: &InternalOperationSum,
) -> Result<Mutez, TransferError> {
    match op {
        InternalOperationSum::Transfer(meta) => compute_internal_meta_storage_fees(meta),
        InternalOperationSum::Origination(meta) => {
            compute_internal_meta_storage_fees(meta)
        }
        InternalOperationSum::Event(meta) => compute_internal_meta_storage_fees(meta),
    }
}

/// Per-`OperationKind` storage-fee structure. Each implementation
/// describes the storage-fee components of a successful operation of
/// that kind: which components exist (and their byte counts), the
/// order in which they are enumerated, and the order in which the
/// corresponding balance updates are spliced into the success's
/// pre-existing `balance_updates`.
///
/// The receiver (`success`) is reached only when the operation's
/// [`ContentResult`] is `Applied`; non-Applied content results are
/// skipped at the dispatch layer, so implementations never see them.
pub trait OperationStorageFees: OperationKind {
    /// The kind-specific structured costs.
    type StorageFees;

    /// Enumerate the per-kind storage-fee components of `success`,
    /// in a kind-specific order. For each component, call
    /// `build_storage_fee` with its byte count to obtain a
    /// [`StorageFee`], then pack the assembled fees into
    /// [`Self::StorageFees`] and return it. The first error from
    /// `build_storage_fee` short-circuits the walk.
    fn build_storage_fees<F, E>(
        success: &Self::Success,
        build_storage_fee: F,
    ) -> Result<Self::StorageFees, E>
    where
        F: FnMut(&Zarith) -> Result<StorageFee, E>;

    /// Render `storage_fees` as the `balance_updates` that `success`
    /// carries once charged. Each [`StorageFee`] is turned into
    /// balance updates via `fee_to_updates`, and the success's
    /// pre-existing `balance_updates` are spliced at the
    /// kind-specific position. `success` is not written. Empty for
    /// kinds whose success has no `balance_updates` field.
    fn render_balance_updates<F, E>(
        success: &Self::Success,
        storage_fees: Self::StorageFees,
        fee_to_updates: F,
    ) -> Result<Vec<BalanceUpdate>, E>
    where
        F: Fn(StorageFee) -> Result<Vec<BalanceUpdate>, E>;

    /// Replace `success.balance_updates` with `updates`, the result of
    /// [`Self::render_balance_updates`]. No-op for kinds whose success
    /// has no such field.
    fn set_balance_updates(success: &mut Self::Success, updates: Vec<BalanceUpdate>);

    /// Render `storage_fees` and write the result on `success`, see
    /// [`Self::render_balance_updates`] and
    /// [`Self::set_balance_updates`].
    fn write_balance_updates<F, E>(
        success: &mut Self::Success,
        storage_fees: Self::StorageFees,
        fee_to_updates: F,
    ) -> Result<(), E>
    where
        F: Fn(StorageFee) -> Result<Vec<BalanceUpdate>, E>,
    {
        let updates =
            Self::render_balance_updates(success, storage_fees, fee_to_updates)?;
        Self::set_balance_updates(success, updates);
        Ok(())
    }

    /// Append `pair` to `success.balance_updates` when the kind's
    /// success carries one. No-op for kinds whose success has no
    /// such field ([`RevealSuccess`], [`EventSuccess`]).
    fn extend_success_balance_updates(
        success: &mut Self::Success,
        pair: Vec<BalanceUpdate>,
    );
}

pub struct TransferStorageFees {
    pub content: StorageFee,
    /// `None` iff the transfer did not freshly allocate its
    /// destination contract.
    pub slot: Option<StorageFee>,
}

impl OperationStorageFees for TransferContent {
    type StorageFees = TransferStorageFees;

    fn build_storage_fees<F, E>(
        success: &TransferTarget,
        mut build_storage_fee: F,
    ) -> Result<TransferStorageFees, E>
    where
        F: FnMut(&Zarith) -> Result<StorageFee, E>,
    {
        let TransferTarget::ToContract(success) = success;
        let content = build_storage_fee(&success.paid_storage_size_diff)?;
        let slot = if success.allocated_destination_contract {
            Some(build_storage_fee(&ORIGINATION_SIZE.into())?)
        } else {
            None
        };
        Ok(TransferStorageFees { content, slot })
    }

    fn render_balance_updates<F, E>(
        success: &TransferTarget,
        storage_fees: TransferStorageFees,
        fee_to_updates: F,
    ) -> Result<Vec<BalanceUpdate>, E>
    where
        F: Fn(StorageFee) -> Result<Vec<BalanceUpdate>, E>,
    {
        let TransferTarget::ToContract(success) = success;
        let mut updates = fee_to_updates(storage_fees.content)?;
        updates.extend(success.balance_updates.iter().cloned());
        if let Some(slot) = storage_fees.slot {
            updates.extend(fee_to_updates(slot)?);
        }
        Ok(updates)
    }

    fn set_balance_updates(success: &mut TransferTarget, updates: Vec<BalanceUpdate>) {
        success.set_balance_updates(updates);
    }

    fn extend_success_balance_updates(
        success: &mut TransferTarget,
        pair: Vec<BalanceUpdate>,
    ) {
        let TransferTarget::ToContract(success) = success;
        success.balance_updates.extend(pair);
    }
}

pub struct OriginationStorageFees {
    pub content: StorageFee,
    pub slot: StorageFee,
}

impl OperationStorageFees for OriginationContent {
    type StorageFees = OriginationStorageFees;

    fn build_storage_fees<F, E>(
        success: &OriginationSuccess,
        mut build_storage_fee: F,
    ) -> Result<OriginationStorageFees, E>
    where
        F: FnMut(&Zarith) -> Result<StorageFee, E>,
    {
        let content = build_storage_fee(&success.paid_storage_size_diff)?;
        let slot = build_storage_fee(&ORIGINATION_SIZE.into())?;
        Ok(OriginationStorageFees { content, slot })
    }

    fn render_balance_updates<F, E>(
        success: &OriginationSuccess,
        storage_fees: OriginationStorageFees,
        fee_to_updates: F,
    ) -> Result<Vec<BalanceUpdate>, E>
    where
        F: Fn(StorageFee) -> Result<Vec<BalanceUpdate>, E>,
    {
        let mut updates = fee_to_updates(storage_fees.content)?;
        updates.extend(fee_to_updates(storage_fees.slot)?);
        updates.extend(success.balance_updates.iter().cloned());
        Ok(updates)
    }

    fn set_balance_updates(
        success: &mut OriginationSuccess,
        updates: Vec<BalanceUpdate>,
    ) {
        success.set_balance_updates(updates);
    }

    fn extend_success_balance_updates(
        success: &mut OriginationSuccess,
        pair: Vec<BalanceUpdate>,
    ) {
        success.balance_updates.extend(pair);
    }
}

/// A kind whose operations allocate no storage: [`RevealContent`] and
/// [`EventContent`]. Such a kind implements [`OperationStorageFees`]
/// with nothing to charge and nothing to write.
pub trait NoStorageFees: OperationKind {}

impl NoStorageFees for RevealContent {}

impl NoStorageFees for EventContent {}

impl<M: NoStorageFees> OperationStorageFees for M {
    type StorageFees = ();

    fn build_storage_fees<F, E>(_: &M::Success, _: F) -> Result<(), E>
    where
        F: FnMut(&Zarith) -> Result<StorageFee, E>,
    {
        Ok(())
    }

    fn render_balance_updates<F, E>(
        _: &M::Success,
        _: (),
        _: F,
    ) -> Result<Vec<BalanceUpdate>, E>
    where
        F: Fn(StorageFee) -> Result<Vec<BalanceUpdate>, E>,
    {
        Ok(vec![])
    }

    fn set_balance_updates(_: &mut M::Success, _: Vec<BalanceUpdate>) {}

    fn extend_success_balance_updates(_: &mut M::Success, _: Vec<BalanceUpdate>) {}
}

#[cfg(test)]
mod tests {
    use super::*;
    use tezos_crypto_rs::hash::ContractKt1Hash;
    use tezos_evm_runtime::runtime::MockKernelHost;
    use tezos_evm_runtime::runtime_keyspaces::RuntimeKeyspaces;
    use tezos_protocol::contract::Contract;
    use tezos_smart_rollup::types::PublicKeyHash;
    use tezos_tezlink::operation::{
        OriginationContent, Parameters, Script, TransferContent,
    };
    use tezos_tezlink::operation_result::{
        ApplyOperationErrors, BacktrackedResult, Balance, BalanceTooLow, BalanceUpdate,
        EventSuccess, InternalContentWithMetadata, Originated, RevealSuccess,
        TransferSuccess, UpdateOrigin,
    };

    use crate::account_storage::TezosImplicitAccount;
    use crate::context;

    const SOURCE_PKH: &str = "tz1KqTpEZ7Yob7QbPE4Hy4Wo8fHG8LhKxZSx";
    const ORIGINATED_KT1: &str = "KT1EFxv88KpjxzGNu1ozh9Vta4BaV3psNknp";
    const SLOT_BURN: u64 = ORIGINATION_SIZE * COST_PER_BYTES;

    fn origination_success(paid_storage_size_diff: u64) -> OriginationSuccess {
        OriginationSuccess {
            balance_updates: vec![],
            originated_contracts: vec![Originated {
                contract: ContractKt1Hash::from_base58_check(ORIGINATED_KT1).unwrap(),
            }],
            consumed_milligas: 0_u64.into(),
            storage_size: paid_storage_size_diff.into(),
            paid_storage_size_diff: paid_storage_size_diff.into(),
            lazy_storage_diff: None,
        }
    }

    fn applied_origination(
        success: OriginationSuccess,
    ) -> ContentResult<OriginationContent> {
        ContentResult::Applied(success)
    }

    fn init_payer(
        tez_accounts: &mut impl KeySpace,
        balance: u64,
    ) -> TezosImplicitAccount {
        let pkh = PublicKeyHash::from_b58check(SOURCE_PKH).unwrap();
        let account = context::implicit_from_public_key_hash(&pkh).unwrap();
        account.allocate(tez_accounts).unwrap();
        account
            .set_balance(tez_accounts, &Mutez::try_from(balance).unwrap())
            .unwrap();
        account
    }

    /// Test wrapper around [`burn_content_storage_fees`] that builds
    /// the storage budget from a `u64`.
    fn burn_content<M: OperationStorageFees>(
        tez_accounts: &mut impl KeySpace,
        payer: &impl TezosAccount,
        storage_limit: u64,
        content: &mut ContentResult<M>,
    ) -> Result<(), ApplyOperationError> {
        let mut budget = StorageBudget::new(BigUint::from(storage_limit));
        burn_content_storage_fees(tez_accounts, payer, &mut budget, content)
    }

    /// Test wrapper that exercises the byte-level primitive
    /// [`burn_bytes`] and converts the resulting [`StorageFee`] into
    /// the legacy `Vec<BalanceUpdate>` shape these tests assert on.
    fn burn_storage_fee<KS: KeySpace>(
        tez_accounts: &mut KS,
        payer: &impl TezosAccount,
        budget: &mut StorageBudget,
        nb_consumed_bytes: &Zarith,
    ) -> Result<Vec<BalanceUpdate>, ApplyOperationError> {
        let fee =
            super::burn_storage_fee(tez_accounts, payer, budget, nb_consumed_bytes)?;
        Ok(compute_storage_balance_updates(payer, fee.into()))
    }

    /// Test wrapper around [`charge_internal_op_storage_fees`] that
    /// builds the storage budget from a `u64`,
    /// delegates no storage cost, and writes the charged updates on
    /// `op`.
    fn burn_internal_op(
        tez_accounts: &mut impl KeySpace,
        payer: &impl TezosAccount,
        storage_limit: u64,
        op: &mut InternalOperationSum,
    ) -> Result<(), ApplyOperationError> {
        let mut budget = StorageBudget::new(BigUint::from(storage_limit));
        let charged = charge_internal_op_storage_fees(
            tez_accounts,
            payer,
            &mut budget,
            op,
            Mutez::ZERO,
        )?;
        if let Some(updates) = charged {
            op.set_balance_updates(updates);
        }
        Ok(())
    }

    /// On a zero-byte input, `burn_storage_fee` returns no balance
    /// updates and does not touch the payer's balance.
    #[test]
    fn burn_storage_fee_zero_bytes_is_noop() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let initial_balance = 50_u64;
        let payer = init_payer(rk.tez_accounts_mut(), initial_balance);

        let updates = burn_storage_fee(
            rk.tez_accounts_mut(),
            &payer,
            &mut StorageBudget::new(BigUint::from(u64::MAX)),
            &0.into(),
        )
        .expect("zero-byte burn cannot fail");

        assert!(updates.is_empty(), "zero-byte burn must emit no updates");
        assert_eq!(
            payer
                .balance(rk.tez_accounts())
                .expect("read balance")
                .to_narith(),
            initial_balance.into(),
            "payer balance must be unchanged",
        );
    }

    /// A non-zero burn debits `nb_consumed_bytes × COST_PER_BYTES` from the
    /// payer and emits the matching `Debited(payer) /
    /// Credited(StorageFees)` pair.
    #[test]
    fn burn_storage_fee_emits_balance_pair() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let initial_balance = 100_000_u64;
        let nb_consumed_bytes = 10_u64;
        let payer = init_payer(rk.tez_accounts_mut(), initial_balance);

        let updates = burn_storage_fee(
            rk.tez_accounts_mut(),
            &payer,
            &mut StorageBudget::new(BigUint::from(u64::MAX)),
            &nb_consumed_bytes.into(),
        )
        .expect("non-zero burn against funded payer must succeed");

        let expected_to_burn = nb_consumed_bytes * COST_PER_BYTES;
        assert_eq!(updates.len(), 2, "expected exactly two balance updates");
        assert_eq!(updates[0].balance, Balance::Account(payer.contract()));
        assert_eq!(updates[0].changes, -(expected_to_burn as i64));
        assert_eq!(updates[1].balance, Balance::StorageFees);
        assert_eq!(updates[1].changes, expected_to_burn as i64);
        assert_eq!(
            payer
                .balance(rk.tez_accounts())
                .expect("read balance")
                .to_narith(),
            (initial_balance - expected_to_burn).into(),
            "payer balance must drop by the burn amount",
        );
    }

    /// When the payer's balance does not cover the burn, the helper
    /// returns a single [`ApplyOperationError::CannotPayStorageFee`]
    /// carrying the underlying `BalanceTooLow` with the payer's exact
    /// balance and the burn amount.
    #[test]
    fn burn_storage_fee_insolvent_returns_cannot_pay() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        // Cost = 10 × COST_PER_BYTES; balance is 5, strictly below.
        let initial_balance = 5_u64;
        let nb_consumed_bytes = 10_u64;
        let payer = init_payer(rk.tez_accounts_mut(), initial_balance);

        let err = burn_storage_fee(
            rk.tez_accounts_mut(),
            &payer,
            &mut StorageBudget::new(BigUint::from(u64::MAX)),
            &nb_consumed_bytes.into(),
        )
        .expect_err("burn must fail when payer is insolvent");

        match err {
            ApplyOperationError::CannotPayStorageFee(b) => {
                assert_eq!(b.contract, payer.contract());
                assert_eq!(b.balance, Mutez::try_from(initial_balance).unwrap());
                assert_eq!(
                    b.amount,
                    Mutez::try_from(nb_consumed_bytes * COST_PER_BYTES).unwrap()
                );
            }
            other => panic!("expected CannotPayStorageFee(_), got {other:?}"),
        }
    }

    fn applied_transfer(success: TransferSuccess) -> ContentResult<TransferContent> {
        ContentResult::Applied(TransferTarget::ToContract(success))
    }

    /// A successful Reveal allocates no storage and leaves the payer
    /// balance untouched.
    #[test]
    fn applied_reveal_is_a_noop() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let payer = init_payer(rk.tez_accounts_mut(), 1_000);
        let mut content: ContentResult<RevealContent> =
            ContentResult::Applied(RevealSuccess {
                consumed_milligas: 0_u64.into(),
            });
        burn_content(rk.tez_accounts_mut(), &payer, u64::MAX, &mut content).unwrap();
        assert_eq!(
            payer.balance(rk.tez_accounts()).unwrap().to_narith(),
            1_000_u64.into()
        );
    }

    /// A Transfer with `paid_storage_size_diff > 0` debits the payer
    /// `bytes × COST_PER_BYTES` mutez and appends the
    /// `Debited(payer) / Credited(StorageFees)` pair to the
    /// receipt's inner `balance_updates`.
    #[test]
    fn transfer_with_storage_growth_fires_variable_burn() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let payer = init_payer(rk.tez_accounts_mut(), 100_000);
        let mut content = applied_transfer(TransferSuccess {
            paid_storage_size_diff: 10_u64.into(),
            ..Default::default()
        });

        burn_content(rk.tez_accounts_mut(), &payer, u64::MAX, &mut content).unwrap();

        let burn = 10 * COST_PER_BYTES;
        assert_eq!(
            payer.balance(rk.tez_accounts()).unwrap().to_narith(),
            (100_000 - burn).into(),
            "payer must drop by the burn amount"
        );
        let ContentResult::Applied(TransferTarget::ToContract(success)) = &content else {
            panic!("expected Applied target");
        };

        assert_eq!(
            success.balance_updates,
            vec![
                BalanceUpdate {
                    balance: Balance::Account(payer.contract()),
                    changes: -(burn as i64),
                    update_origin: UpdateOrigin::BlockApplication,
                },
                BalanceUpdate {
                    balance: Balance::StorageFees,
                    changes: (burn as i64),
                    update_origin: UpdateOrigin::BlockApplication,
                },
            ]
        );
    }

    /// A Transfer with `paid_storage_size_diff == 0` short-circuits:
    /// no balance update is added and the payer is not touched.
    #[test]
    fn transfer_with_no_storage_growth_is_a_noop() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let payer = init_payer(rk.tez_accounts_mut(), 1_000);
        let mut content = applied_transfer(TransferSuccess::default());
        burn_content(rk.tez_accounts_mut(), &payer, u64::MAX, &mut content).unwrap();
        assert_eq!(
            payer.balance(rk.tez_accounts()).unwrap().to_narith(),
            1_000_u64.into()
        );
        let ContentResult::Applied(TransferTarget::ToContract(success)) = &content else {
            panic!("expected Applied target");
        };
        assert!(success.balance_updates.is_empty());
    }

    /// A non-Applied top-level (here Failed) does not trigger any
    /// burn — the body is not a successful operation.
    #[test]
    fn failed_top_level_does_not_burn() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let payer = init_payer(rk.tez_accounts_mut(), 1_000);
        let mut content: ContentResult<TransferContent> =
            ContentResult::Failed(ApplyOperationErrors { errors: vec![] });
        burn_content(rk.tez_accounts_mut(), &payer, u64::MAX, &mut content).unwrap();
        assert_eq!(
            payer.balance(rk.tez_accounts()).unwrap().to_narith(),
            1_000_u64.into()
        );
    }

    /// Insolvent payer for the top-level burn: returns a single
    /// [`ApplyOperationError::CannotPayStorageFee`] carrying the
    /// underlying `BalanceTooLow`.
    #[test]
    fn insolvent_payer_returns_cannot_pay() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        // Burn cost = 10 × COST_PER_BYTES; balance is 5, strictly below.
        let payer = init_payer(rk.tez_accounts_mut(), 5);
        let mut content = applied_transfer(TransferSuccess {
            paid_storage_size_diff: 10_u64.into(),
            ..Default::default()
        });
        let err = burn_content(rk.tez_accounts_mut(), &payer, u64::MAX, &mut content)
            .expect_err("burn must fail when payer is insolvent");

        assert_eq!(
            err,
            ApplyOperationError::CannotPayStorageFee(BalanceTooLow {
                contract: payer.contract(),
                balance: Mutez::try_from(5_u64).unwrap(),
                amount: Mutez::try_from(10 * COST_PER_BYTES).unwrap(),
            }),
        );
    }

    /// An `Applied` internal Transfer with storage growth fires its
    /// own burn against the same payer; the burn pair lands on the
    /// internal op's success body, not the top-level.
    #[test]
    fn applied_internal_transfer_fires_its_own_burn() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let payer = init_payer(rk.tez_accounts_mut(), 100_000);
        let mut op = InternalOperationSum::Transfer(InternalContentWithMetadata {
            sender: payer.contract(),
            nonce: 0,
            content: TransferContent {
                amount: 0_u64.into(),
                destination: payer.contract(),
                parameters: Parameters::default(),
            },
            result: ContentResult::Applied(TransferTarget::ToContract(TransferSuccess {
                paid_storage_size_diff: 4_u64.into(),
                ..Default::default()
            })),
        });

        burn_internal_op(rk.tez_accounts_mut(), &payer, u64::MAX, &mut op).unwrap();

        let burn = 4 * COST_PER_BYTES;
        assert_eq!(
            payer.balance(rk.tez_accounts()).unwrap().to_narith(),
            (100_000 - burn).into()
        );

        let InternalOperationSum::Transfer(inner) = &op else {
            panic!("expected internal Transfer");
        };
        let ContentResult::Applied(TransferTarget::ToContract(s)) = &inner.result else {
            panic!("expected Applied internal target");
        };

        assert_eq!(
            s.balance_updates,
            vec![
                BalanceUpdate {
                    balance: Balance::Account(payer.contract()),
                    changes: -(burn as i64),
                    update_origin: UpdateOrigin::BlockApplication,
                },
                BalanceUpdate {
                    balance: Balance::StorageFees,
                    changes: (burn as i64),
                    update_origin: UpdateOrigin::BlockApplication,
                },
            ]
        );
    }

    /// An Origination with `paid_storage_size_diff > 0` fires the
    /// double burn: variable on `paid_storage_size_diff` then the
    /// fixed slot burn. The receipt's `balance_updates` is extended
    /// by both pairs (4 entries total).
    #[test]
    fn origination_with_storage_growth_fires_double_burn() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let payer = init_payer(rk.tez_accounts_mut(), 1_000_000);
        let mut content = applied_origination(origination_success(38));

        burn_content(rk.tez_accounts_mut(), &payer, u64::MAX, &mut content).unwrap();

        let variable = 38 * COST_PER_BYTES;
        let total = variable + SLOT_BURN;
        assert_eq!(
            payer.balance(rk.tez_accounts()).unwrap().to_narith(),
            (1_000_000 - total).into()
        );
        let ContentResult::Applied(success) = &content else {
            panic!("expected Applied origination");
        };

        assert_eq!(
            success.balance_updates,
            vec![
                BalanceUpdate {
                    balance: Balance::Account(payer.contract()),
                    changes: -(variable as i64),
                    update_origin: UpdateOrigin::BlockApplication,
                },
                BalanceUpdate {
                    balance: Balance::StorageFees,
                    changes: (variable as i64),
                    update_origin: UpdateOrigin::BlockApplication,
                },
                BalanceUpdate {
                    balance: Balance::Account(payer.contract()),
                    changes: -(SLOT_BURN as i64),
                    update_origin: UpdateOrigin::BlockApplication,
                },
                BalanceUpdate {
                    balance: Balance::StorageFees,
                    changes: (SLOT_BURN as i64),
                    update_origin: UpdateOrigin::BlockApplication,
                },
            ]
        );
    }

    /// An Origination with `paid_storage_size_diff == 0` short-circuits
    /// the variable burn (no balance update added), but the fixed slot
    /// burn still fires.
    #[test]
    fn origination_with_no_growth_only_fires_slot_burn() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let payer = init_payer(rk.tez_accounts_mut(), 1_000_000);
        let mut content = applied_origination(origination_success(0));

        burn_content(rk.tez_accounts_mut(), &payer, u64::MAX, &mut content).unwrap();

        assert_eq!(
            payer.balance(rk.tez_accounts()).unwrap().to_narith(),
            (1_000_000 - SLOT_BURN).into()
        );
        let ContentResult::Applied(success) = &content else {
            panic!("expected Applied origination");
        };

        assert_eq!(
            success.balance_updates,
            vec![
                BalanceUpdate {
                    balance: Balance::Account(payer.contract()),
                    changes: -(SLOT_BURN as i64),
                    update_origin: UpdateOrigin::BlockApplication,
                },
                BalanceUpdate {
                    balance: Balance::StorageFees,
                    changes: (SLOT_BURN as i64),
                    update_origin: UpdateOrigin::BlockApplication,
                },
            ]
        );
    }

    /// Insolvent payer on the slot burn (after the variable burn
    /// succeeded): the L1-shaped trace is returned and the success
    /// body's `balance_updates` is left in its pre-burn state — no
    /// half-applied burn pair survives in the receipt. The variable
    /// burn was applied to the payer's balance; the revert of the safe
    /// copy at the caller level is what undoes that state effect.
    #[test]
    fn origination_insolvent_on_slot_burn_returns_cannot_pay() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        // Cover variable burn (38 × COST_PER_BYTES = 38) but not the
        // slot burn (SLOT_BURN = 257). 100 - 38 = 62 remaining < 257.
        let payer = init_payer(rk.tez_accounts_mut(), 100);
        let mut content = applied_origination(origination_success(38));

        let err = burn_content(rk.tez_accounts_mut(), &payer, u64::MAX, &mut content)
            .expect_err("slot burn must fail when payer is insolvent");

        assert_eq!(
            err,
            ApplyOperationError::CannotPayStorageFee(BalanceTooLow {
                contract: payer.contract(),
                balance: Mutez::try_from(62_u64).unwrap(),
                amount: Mutez::try_from(SLOT_BURN).unwrap(),
            }),
        );

        let ContentResult::Applied(success) = &content else {
            panic!("expected Applied origination");
        };

        assert!(
            success.balance_updates.is_empty(),
            "atomic-assignment: the variable burn pair must not land on \
             the success body when the slot burn fails (got {:?})",
            success.balance_updates
        );
    }

    /// An `Applied` internal Origination fires the double burn
    /// against the same payer; the burn pairs land on the internal
    /// op's success body.
    #[test]
    fn applied_internal_origination_fires_double_burn() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let payer = init_payer(rk.tez_accounts_mut(), 1_000_000);
        let mut op = InternalOperationSum::Origination(InternalContentWithMetadata {
            sender: payer.contract(),
            nonce: 0,
            content: OriginationContent {
                balance: 0_u64.into(),
                delegate: None,
                script: Script {
                    code: vec![],
                    storage: vec![],
                },
            },
            result: ContentResult::Applied(origination_success(10)),
        });

        burn_internal_op(rk.tez_accounts_mut(), &payer, u64::MAX, &mut op).unwrap();

        let variable = 10 * COST_PER_BYTES;
        let total = variable + SLOT_BURN;
        assert_eq!(
            payer.balance(rk.tez_accounts()).unwrap().to_narith(),
            (1_000_000 - total).into()
        );

        let InternalOperationSum::Origination(inner) = &op else {
            panic!("expected internal Origination");
        };
        let ContentResult::Applied(success) = &inner.result else {
            panic!("expected Applied internal origination");
        };

        assert_eq!(
            success.balance_updates,
            vec![
                // Variable burn (paid_storage_size_diff = 10).
                BalanceUpdate {
                    balance: Balance::Account(payer.contract()),
                    changes: -(variable as i64),
                    update_origin: UpdateOrigin::BlockApplication,
                },
                BalanceUpdate {
                    balance: Balance::StorageFees,
                    changes: (variable as i64),
                    update_origin: UpdateOrigin::BlockApplication,
                },
                // Slot burn.
                BalanceUpdate {
                    balance: Balance::Account(payer.contract()),
                    changes: -(SLOT_BURN as i64),
                    update_origin: UpdateOrigin::BlockApplication,
                },
                BalanceUpdate {
                    balance: Balance::StorageFees,
                    changes: (SLOT_BURN as i64),
                    update_origin: UpdateOrigin::BlockApplication,
                },
            ]
        );
    }

    /// A Transfer that freshly allocated an implicit destination
    /// (`allocated_destination_contract: true`) without storage
    /// growth fires only the slot burn — variable burn short-circuits
    /// on the zero `paid_storage_size_diff`.
    #[test]
    fn transfer_with_allocation_only_fires_slot_burn() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let payer = init_payer(rk.tez_accounts_mut(), 1_000_000);
        let mut content = applied_transfer(TransferSuccess {
            allocated_destination_contract: true,
            ..Default::default()
        });

        burn_content(rk.tez_accounts_mut(), &payer, u64::MAX, &mut content).unwrap();

        assert_eq!(
            payer.balance(rk.tez_accounts()).unwrap().to_narith(),
            (1_000_000 - SLOT_BURN).into()
        );
        let ContentResult::Applied(TransferTarget::ToContract(success)) = &content else {
            panic!("expected Applied target");
        };

        assert_eq!(
            success.balance_updates,
            vec![
                BalanceUpdate {
                    balance: Balance::Account(payer.contract()),
                    changes: -(SLOT_BURN as i64),
                    update_origin: UpdateOrigin::BlockApplication,
                },
                BalanceUpdate {
                    balance: Balance::StorageFees,
                    changes: (SLOT_BURN as i64),
                    update_origin: UpdateOrigin::BlockApplication,
                },
            ]
        );
    }

    /// A Transfer that grew storage AND freshly allocated an
    /// implicit destination fires both burns. Edge case — rare in
    /// practice — but the burn pass must compose correctly.
    #[test]
    fn transfer_with_growth_and_allocation_fires_both_burns() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let payer = init_payer(rk.tez_accounts_mut(), 1_000_000);
        let mut content = applied_transfer(TransferSuccess {
            paid_storage_size_diff: 10_u64.into(),
            allocated_destination_contract: true,
            ..Default::default()
        });

        burn_content(rk.tez_accounts_mut(), &payer, u64::MAX, &mut content).unwrap();

        let variable = 10 * COST_PER_BYTES;
        let total = variable + SLOT_BURN;
        assert_eq!(
            payer.balance(rk.tez_accounts()).unwrap().to_narith(),
            (1_000_000 - total).into()
        );
        let ContentResult::Applied(TransferTarget::ToContract(success)) = &content else {
            panic!("expected Applied target");
        };

        assert_eq!(
            success.balance_updates,
            vec![
                // Variable burn (paid_storage_size_diff = 10).
                BalanceUpdate {
                    balance: Balance::Account(payer.contract()),
                    changes: -(variable as i64),
                    update_origin: UpdateOrigin::BlockApplication,
                },
                BalanceUpdate {
                    balance: Balance::StorageFees,
                    changes: (variable as i64),
                    update_origin: UpdateOrigin::BlockApplication,
                },
                // Slot burn (allocated_destination_contract = true).
                BalanceUpdate {
                    balance: Balance::Account(payer.contract()),
                    changes: -(SLOT_BURN as i64),
                    update_origin: UpdateOrigin::BlockApplication,
                },
                BalanceUpdate {
                    balance: Balance::StorageFees,
                    changes: (SLOT_BURN as i64),
                    update_origin: UpdateOrigin::BlockApplication,
                },
            ]
        );
    }

    /// Insolvent payer on the slot burn (after the variable burn
    /// succeeded): the L1-shaped trace is returned and the success
    /// body's `balance_updates` is left in its pre-burn state — no
    /// half-applied burn pair survives in the receipt.
    #[test]
    fn transfer_insolvent_on_slot_burn_returns_cannot_pay() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        // Cover variable burn (10 × COST_PER_BYTES = 10) but not the
        // slot burn (SLOT_BURN = 257). 100 - 10 = 90 remaining < 257.
        let payer = init_payer(rk.tez_accounts_mut(), 100);
        let mut content = applied_transfer(TransferSuccess {
            paid_storage_size_diff: 10_u64.into(),
            allocated_destination_contract: true,
            ..Default::default()
        });

        let err = burn_content(rk.tez_accounts_mut(), &payer, u64::MAX, &mut content)
            .expect_err("slot burn must fail when payer is insolvent");

        assert_eq!(
            err,
            ApplyOperationError::CannotPayStorageFee(BalanceTooLow {
                contract: payer.contract(),
                balance: Mutez::try_from(90_u64).unwrap(),
                amount: Mutez::try_from(SLOT_BURN).unwrap(),
            }),
        );

        let ContentResult::Applied(TransferTarget::ToContract(success)) = &content else {
            panic!("expected Applied target");
        };

        assert!(
            success.balance_updates.is_empty(),
            "atomic-assignment: the variable burn pair must not land on \
             the success body when the slot burn fails (got {:?})",
            success.balance_updates
        );
    }

    /// An `Applied` internal Transfer with
    /// `allocated_destination_contract: true` fires its slot burn
    /// against the same payer; the pair lands on the internal op's
    /// success body.
    #[test]
    fn applied_internal_allocation_fires_slot_burn() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let payer = init_payer(rk.tez_accounts_mut(), 1_000_000);
        let mut op = InternalOperationSum::Transfer(InternalContentWithMetadata {
            sender: payer.contract(),
            nonce: 0,
            content: TransferContent {
                amount: 0_u64.into(),
                destination: payer.contract(),
                parameters: Parameters::default(),
            },
            result: ContentResult::Applied(TransferTarget::ToContract(TransferSuccess {
                allocated_destination_contract: true,
                ..Default::default()
            })),
        });

        burn_internal_op(rk.tez_accounts_mut(), &payer, u64::MAX, &mut op).unwrap();

        assert_eq!(
            payer.balance(rk.tez_accounts()).unwrap().to_narith(),
            (1_000_000 - SLOT_BURN).into()
        );
        let InternalOperationSum::Transfer(inner) = &op else {
            panic!("expected internal Transfer");
        };
        let ContentResult::Applied(TransferTarget::ToContract(success)) = &inner.result
        else {
            panic!("expected Applied internal target");
        };

        assert_eq!(
            success.balance_updates,
            vec![
                BalanceUpdate {
                    balance: Balance::Account(payer.contract()),
                    changes: -(SLOT_BURN as i64),
                    update_origin: UpdateOrigin::BlockApplication,
                },
                BalanceUpdate {
                    balance: Balance::StorageFees,
                    changes: (SLOT_BURN as i64),
                    update_origin: UpdateOrigin::BlockApplication,
                },
            ]
        );
    }

    /// A top-level Transfer whose `paid_storage_size_diff` exceeds
    /// the operation's declared `storage_limit` returns the
    /// single-element trace `[OperationQuotaExceeded]` and does not
    /// touch the payer's balance (decrement-before-burn).
    #[test]
    fn transfer_overshoot_returns_quota_exceeded() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let payer = init_payer(rk.tez_accounts_mut(), 1_000_000);
        let mut content = applied_transfer(TransferSuccess {
            paid_storage_size_diff: 10_u64.into(),
            ..Default::default()
        });

        let trace = burn_content(rk.tez_accounts_mut(), &payer, 9, &mut content)
            .expect_err("burn must fail when consumed exceeds storage_limit");

        assert_eq!(trace, ApplyOperationError::OperationQuotaExceeded);
        assert_eq!(
            payer.balance(rk.tez_accounts()).unwrap().to_narith(),
            1_000_000_u64.into(),
            "payer balance must be untouched on quota failure",
        );
    }

    /// An Origination whose variable burn fits exactly within
    /// `storage_limit` but whose slot burn pushes the running total
    /// over the cap returns `[OperationQuotaExceeded]`. The variable
    /// burn already debited the payer; the revert of the safe copy at the
    /// caller is what undoes that. The trace itself is single-element.
    #[test]
    fn origination_overshoot_on_slot_burn_returns_quota_exceeded() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let payer = init_payer(rk.tez_accounts_mut(), 10_000_000);
        let mut content = applied_origination(origination_success(38));

        let trace = burn_content(
            rk.tez_accounts_mut(),
            &payer,
            38_u64 + ORIGINATION_SIZE - 1,
            &mut content,
        )
        .expect_err("slot burn must fail when budget cannot cover both burns");

        assert_eq!(trace, ApplyOperationError::OperationQuotaExceeded);
    }

    /// Consuming exactly the remaining budget succeeds; a
    /// subsequent non-zero burn against the now-zero remainder fails.
    /// Boundary test: full-budget consumption is allowed, one byte
    /// beyond is not.
    #[test]
    fn burn_at_exact_storage_limit_succeeds() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let payer = init_payer(rk.tez_accounts_mut(), 1_000_000);
        let mut budget = StorageBudget::new(BigUint::from(10_u64));

        let updates =
            burn_storage_fee(rk.tez_accounts_mut(), &payer, &mut budget, &10_u64.into())
                .expect("exact-equality burn must succeed");
        assert_eq!(updates.len(), 2);
        assert!(budget.remaining().is_zero());

        let zero_updates =
            burn_storage_fee(rk.tez_accounts_mut(), &payer, &mut budget, &0_u64.into())
                .expect("zero-byte burn against an exhausted budget is still a no-op");
        assert!(zero_updates.is_empty());

        let trace =
            burn_storage_fee(rk.tez_accounts_mut(), &payer, &mut budget, &1_u64.into())
                .expect_err("any positive burn against a zero remainder must fail");
        assert_eq!(trace, ApplyOperationError::OperationQuotaExceeded);
    }

    /// Transfer with growth + allocation: sum is
    /// `(paid_storage_size_diff + ORIGINATION_SIZE) × COST_PER_BYTES`.
    #[test]
    fn compute_transfer_growth_and_alloc() {
        let content = applied_transfer(TransferSuccess {
            paid_storage_size_diff: 10_u64.into(),
            allocated_destination_contract: true,
            ..Default::default()
        });
        let expected =
            Mutez::try_from((10_u64 + ORIGINATION_SIZE) * COST_PER_BYTES).unwrap();
        assert_eq!(compute_content_storage_fees(&content).unwrap(), expected);
    }

    /// Transfer with no growth and no allocation: zero.
    #[test]
    fn compute_transfer_no_growth_no_alloc_is_zero() {
        let content = applied_transfer(TransferSuccess::default());
        assert_eq!(compute_content_storage_fees(&content).unwrap(), Mutez::ZERO);
    }

    /// Origination always pays the slot, plus content when grown.
    #[test]
    fn compute_origination_content_plus_slot() {
        let content = applied_origination(origination_success(38));
        let expected =
            Mutez::try_from((38_u64 + ORIGINATION_SIZE) * COST_PER_BYTES).unwrap();
        assert_eq!(compute_content_storage_fees(&content).unwrap(), expected);
    }

    /// Reveal allocates nothing — compute returns zero.
    #[test]
    fn compute_reveal_is_zero() {
        let content: ContentResult<RevealContent> =
            ContentResult::Applied(RevealSuccess {
                consumed_milligas: 0_u64.into(),
            });
        assert_eq!(compute_content_storage_fees(&content).unwrap(), Mutez::ZERO);
    }

    /// Non-Applied content (Failed, BackTracked, Skipped) yields
    /// zero — there is no Applied allocation to bill.
    #[test]
    fn compute_non_applied_is_zero() {
        let content: ContentResult<TransferContent> =
            ContentResult::Failed(ApplyOperationErrors { errors: vec![] });
        assert_eq!(compute_content_storage_fees(&content).unwrap(), Mutez::ZERO);
    }

    /// Internal-op dispatcher hits the per-kind summation through
    /// the [`InternalOperationSum`] variants.
    #[test]
    fn compute_internal_op_dispatches_per_kind() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let payer = init_payer(rk.tez_accounts_mut(), 0);
        let op = InternalOperationSum::Origination(InternalContentWithMetadata {
            sender: payer.contract(),
            nonce: 0,
            content: OriginationContent {
                balance: 0_u64.into(),
                delegate: None,
                script: Script {
                    code: vec![],
                    storage: vec![],
                },
            },
            result: ContentResult::Applied(origination_success(7)),
        });
        let expected =
            Mutez::try_from((7_u64 + ORIGINATION_SIZE) * COST_PER_BYTES).unwrap();
        assert_eq!(compute_internal_op_storage_fees(&op).unwrap(), expected);
    }

    #[test]
    fn burn_storage_cost_zero_is_noop() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let payer = init_payer(rk.tez_accounts_mut(), 1_000_000);
        let mut budget = StorageBudget::new(BigUint::from(100u64));
        burn_storage_cost(rk.tez_accounts_mut(), &payer, &mut budget, Mutez::ZERO)
            .unwrap();
        assert_eq!(*budget.remaining(), BigUint::from(100u64));
        assert_eq!(
            payer.balance(rk.tez_accounts()).unwrap().to_narith(),
            1_000_000_u64.into()
        );
    }

    #[test]
    fn burn_storage_cost_within_limit_debits_payer() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let payer = init_payer(rk.tez_accounts_mut(), 1_000_000);
        // Pick V = 10 × COST_PER_BYTES to land exactly on 10 bytes.
        let mutez_cost = Mutez::try_from(10 * COST_PER_BYTES).unwrap();
        let mut budget = StorageBudget::new(BigUint::from(100u64));
        burn_storage_cost(rk.tez_accounts_mut(), &payer, &mut budget, mutez_cost)
            .expect("absorption must succeed when limit and balance suffice");
        assert_eq!(*budget.remaining(), BigUint::from(90u64));
        assert_eq!(
            payer.balance(rk.tez_accounts()).unwrap().to_narith(),
            (1_000_000_u64 - mutez_cost.as_u64()).into()
        );
    }

    #[test]
    fn burn_storage_cost_overshoot_returns_quota_exceeded() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let payer = init_payer(rk.tez_accounts_mut(), 1_000_000);
        // 10 bytes worth of cost, but the budget only allows 9.
        let mutez_cost = Mutez::try_from(10 * COST_PER_BYTES).unwrap();
        let mut budget = StorageBudget::new(BigUint::from(9u64));
        let err =
            burn_storage_cost(rk.tez_accounts_mut(), &payer, &mut budget, mutez_cost)
                .expect_err("overshoot must surface OperationQuotaExceeded");
        assert!(matches!(err, ApplyOperationError::OperationQuotaExceeded));
        assert_eq!(
            payer.balance(rk.tez_accounts()).unwrap().to_narith(),
            1_000_000_u64.into(),
            "payer balance must be untouched when the limit check rejects the burn"
        );
    }

    #[test]
    fn burn_storage_cost_insolvent_returns_cannot_pay() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let payer = init_payer(rk.tez_accounts_mut(), 5);
        let mutez_cost = Mutez::try_from(10 * COST_PER_BYTES).unwrap();
        let mut budget = StorageBudget::new(BigUint::from(100u64));
        let err =
            burn_storage_cost(rk.tez_accounts_mut(), &payer, &mut budget, mutez_cost)
                .expect_err("insufficient balance must surface CannotPayStorageFee");
        assert!(matches!(err, ApplyOperationError::CannotPayStorageFee(_)));
    }

    /// Two delegated parts of 10 and 5 mutez, burned in a row, add up in
    /// the running sum and consume their bytes from the storage limit.
    #[test]
    fn burn_storage_cost_accumulates_the_running_sum() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let payer = init_payer(rk.tez_accounts_mut(), 1_000);
        let mut budget = StorageBudget::new(BigUint::from(100u64));
        for part in [10_u64, 5] {
            burn_storage_cost(
                rk.tez_accounts_mut(),
                &payer,
                &mut budget,
                Mutez::try_from(part * COST_PER_BYTES).unwrap(),
            )
            .unwrap();
        }
        assert_eq!(
            budget.delegated_consumed,
            Mutez::try_from(15 * COST_PER_BYTES).unwrap()
        );
        assert_eq!(*budget.remaining(), BigUint::from(85u64));
        assert_eq!(
            payer.balance(rk.tez_accounts()).unwrap(),
            Mutez::try_from(1_000 - 15 * COST_PER_BYTES).unwrap()
        );
    }

    fn update(balance: Balance, changes: i64) -> BalanceUpdate {
        BalanceUpdate {
            balance,
            changes,
            update_origin: UpdateOrigin::BlockApplication,
        }
    }

    /// The `Debited(payer) / Credited(StorageFees)` pair of a fee of
    /// `mutez`.
    fn fee_pair(payer: &Contract, mutez: u64) -> Vec<BalanceUpdate> {
        vec![
            update(Balance::Account(payer.clone()), -(mutez as i64)),
            update(Balance::StorageFees, mutez as i64),
        ]
    }

    fn originated_contract() -> Contract {
        Contract::Originated(ContractKt1Hash::from_base58_check(ORIGINATED_KT1).unwrap())
    }

    /// Two updates that a transfer can carry before its storage fees are
    /// charged: 30 mutez moved from an originated contract to the block fees.
    fn payload_pair() -> Vec<BalanceUpdate> {
        vec![
            update(Balance::Account(originated_contract()), -30),
            update(Balance::BlockFees, 30),
        ]
    }

    /// An internal transfer of 0 mutez from `sender` to itself.
    fn internal_transfer(
        sender: &Contract,
        nonce: u16,
        result: ContentResult<TransferContent>,
    ) -> InternalOperationSum {
        InternalOperationSum::Transfer(InternalContentWithMetadata {
            sender: sender.clone(),
            nonce,
            content: TransferContent {
                amount: 0_u64.into(),
                destination: sender.clone(),
                parameters: Parameters::default(),
            },
            result,
        })
    }

    /// Runs [`crate::burn_pass`] on a parent that allocated nothing and on
    /// `op`, tagged as an own internal with `delegated_storage_cost`.
    /// Returns the internal as the pass left it, and the outcome of the pass.
    fn burn_own_internal(
        tez_accounts: &mut impl KeySpace,
        payer: &impl TezosAccount,
        budget: &mut StorageBudget,
        op: InternalOperationSum,
        delegated_storage_cost: u64,
    ) -> (InternalOperationSum, Result<(), ApplyOperationError>) {
        let mut parent = applied_transfer(TransferSuccess::default());
        let (mut internals, outcome) = crate::burn_pass::<TransferContent, _>(
            tez_accounts,
            payer,
            budget,
            &mut parent,
            vec![crate::TaggedInternalOp::own(
                op,
                Mutez::try_from(delegated_storage_cost).unwrap(),
            )],
        );
        assert_eq!(internals.len(), 1);
        (internals.pop().unwrap(), outcome)
    }

    /// A top-level content that is BackTracked, Skipped or Failed is not
    /// charged, and neither is an own internal with that status and a
    /// delegated cost of 5. The receipts, the payer balance and the storage
    /// limit stay as they were.
    #[test]
    fn non_applied_content_is_not_charged() {
        let statuses: [fn() -> ContentResult<TransferContent>; 3] = [
            || {
                ContentResult::BackTracked(BacktrackedResult {
                    errors: None,
                    result: TransferTarget::ToContract(TransferSuccess {
                        paid_storage_size_diff: 10_u64.into(),
                        allocated_destination_contract: true,
                        ..Default::default()
                    }),
                })
            },
            || ContentResult::Skipped,
            || ContentResult::Failed(ApplyOperationErrors { errors: vec![] }),
        ];
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let payer = init_payer(rk.tez_accounts_mut(), 1_000);
        let mut budget = StorageBudget::new(BigUint::from(100_u64));

        for status in statuses {
            let mut content = status();
            burn_content_storage_fees(
                rk.tez_accounts_mut(),
                &payer,
                &mut budget,
                &mut content,
            )
            .unwrap();
            assert_eq!(content, status());

            let (op, outcome) = burn_own_internal(
                rk.tez_accounts_mut(),
                &payer,
                &mut budget,
                internal_transfer(&payer.contract(), 0, status()),
                5,
            );
            outcome.unwrap();
            assert_eq!(op, internal_transfer(&payer.contract(), 0, status()));
        }

        assert_eq!(
            payer.balance(rk.tez_accounts()).unwrap(),
            Mutez::try_from(1_000_u64).unwrap()
        );
        assert_eq!(*budget.remaining(), BigUint::from(100_u64));
    }

    /// An own internal with a delegated share of 7 burns it after its storage
    /// fees and gets its pair after theirs: after the slot pair of a Transfer,
    /// after the updates it already carried for an Origination. An Event is
    /// left as it was and burns nothing.
    #[test]
    fn internal_charge_burns_delegated_share_per_kind() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let payer = init_payer(rk.tez_accounts_mut(), 10_000);
        let c = payer.contract();

        let mut budget =
            StorageBudget::new(BigUint::from(4 + ORIGINATION_SIZE + 7 / COST_PER_BYTES));
        let (op, outcome) = burn_own_internal(
            rk.tez_accounts_mut(),
            &payer,
            &mut budget,
            internal_transfer(
                &c,
                0,
                applied_transfer(TransferSuccess {
                    balance_updates: payload_pair(),
                    paid_storage_size_diff: 4_u64.into(),
                    allocated_destination_contract: true,
                    ..Default::default()
                }),
            ),
            7,
        );
        outcome.unwrap();
        assert_eq!(
            op,
            internal_transfer(
                &c,
                0,
                applied_transfer(TransferSuccess {
                    balance_updates: [
                        fee_pair(&c, 4 * COST_PER_BYTES),
                        payload_pair(),
                        fee_pair(&c, SLOT_BURN),
                        fee_pair(&c, 7),
                    ]
                    .concat(),
                    paid_storage_size_diff: 4_u64.into(),
                    allocated_destination_contract: true,
                    ..Default::default()
                }),
            )
        );
        assert!(budget.remaining().is_zero());
        assert_eq!(
            payer.balance(rk.tez_accounts()).unwrap(),
            Mutez::try_from(10_000 - 4 * COST_PER_BYTES - SLOT_BURN - 7).unwrap()
        );

        let mut budget = StorageBudget::new(BigUint::from(7 / COST_PER_BYTES));
        let (op, outcome) = burn_own_internal(
            rk.tez_accounts_mut(),
            &payer,
            &mut budget,
            internal_transfer(&c, 0, applied_transfer(TransferSuccess::default())),
            7,
        );
        outcome.unwrap();
        assert_eq!(
            op,
            internal_transfer(
                &c,
                0,
                applied_transfer(TransferSuccess {
                    balance_updates: fee_pair(&c, 7),
                    ..Default::default()
                }),
            )
        );
        assert!(budget.remaining().is_zero());

        let initial_balance_pair = || {
            vec![
                update(Balance::Account(c.clone()), -50),
                update(Balance::Account(originated_contract()), 50),
            ]
        };
        let internal_origination = |balance_updates| {
            InternalOperationSum::Origination(InternalContentWithMetadata {
                sender: c.clone(),
                nonce: 0,
                content: OriginationContent {
                    balance: 50_u64.into(),
                    delegate: None,
                    script: Script {
                        code: vec![],
                        storage: vec![],
                    },
                },
                result: ContentResult::Applied(OriginationSuccess {
                    balance_updates,
                    ..origination_success(10)
                }),
            })
        };
        let mut budget =
            StorageBudget::new(BigUint::from(10 + ORIGINATION_SIZE + 7 / COST_PER_BYTES));
        let (op, outcome) = burn_own_internal(
            rk.tez_accounts_mut(),
            &payer,
            &mut budget,
            internal_origination(initial_balance_pair()),
            7,
        );
        outcome.unwrap();
        assert_eq!(
            op,
            internal_origination(
                [
                    fee_pair(&c, 10 * COST_PER_BYTES),
                    fee_pair(&c, SLOT_BURN),
                    initial_balance_pair(),
                    fee_pair(&c, 7),
                ]
                .concat()
            )
        );
        assert!(budget.remaining().is_zero());

        let internal_event = || {
            InternalOperationSum::Event(InternalContentWithMetadata {
                sender: c.clone(),
                nonce: 0,
                content: EventContent {
                    ty: mir::serializer::MichelineExpr(vec![]),
                    tag: None,
                    payload: None,
                },
                result: ContentResult::Applied(EventSuccess {
                    consumed_milligas: 0_u64.into(),
                }),
            })
        };
        let mut budget = StorageBudget::new(BigUint::ZERO);
        let (op, outcome) = burn_own_internal(
            rk.tez_accounts_mut(),
            &payer,
            &mut budget,
            internal_event(),
            7,
        );
        outcome.unwrap();
        assert_eq!(op, internal_event());

        assert_eq!(
            payer.balance(rk.tez_accounts()).unwrap(),
            Mutez::try_from(10_000 - (4 + 10) * COST_PER_BYTES - 2 * SLOT_BURN - 3 * 7)
                .unwrap()
        );
    }
}
