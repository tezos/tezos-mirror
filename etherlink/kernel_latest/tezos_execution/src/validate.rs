// SPDX-FileCopyrightText: 2025-2026 Functori <contact@functori.com>
//
// SPDX-License-Identifier: MIT

use tezos_crypto_rs::{PublicKeySignatureVerifier, PublicKeyWithHash};
use tezos_data_encoding::enc::BinWriter;
use tezos_data_encoding::types::Narith;
use tezos_evm_logging::{log, Level::*};
use tezos_evm_runtime::runtime_keyspaces::RuntimeKeyspaces;
use tezos_protocol::contract::Contract;
use tezos_smart_rollup::types::PublicKey;
use tezos_smart_rollup_host::storage::StorageV1;
use tezos_smart_rollup_keyspace::{KeySpace, KeySpaceLoader};
use tezos_tezlink::{
    operation::{
        serialize_unsigned_operation, ManagerOperation, ManagerOperationContent,
        ManagerOperationContentConv, ManagerOperationField, OperationContent,
    },
    operation_result::{CounterError, OperationError, ValidityError},
};
use tezosx_journal::TezosXJournal;
use tezosx_token::{Giver, Receiver, Sink, TezosHolder, Token, TokenError};

use crate::{
    account_storage::{
        Manager, TezosAccount, TezosAccountInfoUpdate, TezosImplicitAccount,
    },
    context,
    gas::TezlinkOperationGas,
    ledger::{tezos_receipt, AccountsLedger, AccountsLedgerError},
    scope::{Close, ValidationScope},
    storage_fees::HARD_STORAGE_LIMIT_PER_OPERATION,
    BalanceUpdate,
};
use tezosx_types::Mutez;

/// Inspired from `contract_storage.ml` in the Tezos protocol
/// This function verifies that the counter given in argument is the
/// successor of the stored counter. If not, it returns the appropriate
/// error.
fn check_and_increment_counter(
    account_counter: &mut Narith,
    operation_counter: &Narith,
) -> Result<(), ValidityError> {
    // The provided counter value must be the successor of the manager's counter.
    let expected_counter = Narith(&account_counter.0 + 1_u64);
    if &expected_counter == operation_counter {
        log!(
            Debug,
            "Validation: OK - Operation has the expected counter {:?}.",
            expected_counter
        );
        *account_counter = expected_counter;
        return Ok(());
    }
    let error = CounterError {
        expected: expected_counter,
        found: operation_counter.clone(),
    };
    if error.expected > error.found {
        log!(
            tezos_evm_logging::Level::Debug,
            "Invalid operation: Source counter is in the past"
        );
        Err(ValidityError::CounterInThePast(error))
    } else {
        log!(
            tezos_evm_logging::Level::Debug,
            "Invalid operation: Source counter is in the future"
        );
        Err(ValidityError::CounterInTheFuture(error))
    }
}

/// Move `fee` from `source` into [`Sink::BlockFees`], and return the
/// receipt entries of the move. A zero fee moves nothing and has none.
///
/// Fails with [`ValidityError::CantPayFees`] when `source` does not hold
/// `fee`. Failures the move cannot produce are reported as
/// [`ValidityError::UnexpectedTokenFailure`].
fn debit_fee(
    tez_accounts: &mut impl KeySpace,
    source: &Contract,
    fee: Mutez,
) -> Result<Vec<BalanceUpdate>, ValidityError> {
    let updates = Token::transfer_mutez(
        &mut AccountsLedger::new(tez_accounts),
        Giver::Holder(TezosHolder::Account(source.clone())),
        Receiver::Burn(Sink::BlockFees),
        fee,
    )
    .map_err(|error| match error {
        TokenError::Backend(AccountsLedgerError::KeySpace(error)) => {
            ValidityError::KeySpace(error)
        }
        TokenError::Backend(AccountsLedgerError::Key(error)) => error.into(),
        TokenError::BalanceTooLow { .. } => ValidityError::CantPayFees(fee),
        // Besides storage, only the source's balance can fail this move: it
        // credits no holder, and the Michelson ledger takes any amount into
        // this sink.
        // TODO: https://linear.app/tezos/issue/ENG-530
        //   Remove the unreachable cases once the token module's types
        //   exclude them.
        TokenError::BalanceOverflow { .. }
        | TokenError::NotDrained { .. }
        | TokenError::Backend(AccountsLedgerError::UnsupportedSink(_)) => {
            ValidityError::UnexpectedTokenFailure(format!("{error:?}"))
        }
    })?;
    // Receipts show both ends of the move: the source, and the sink as the
    // block fees.
    tezos_receipt(updates).map_err(|account| {
        ValidityError::UnexpectedTokenFailure(format!("no Tezos balance for {account:?}"))
    })
}

/// In order to validate an operation, we need to check its signature,
/// which requires obtaining the public key of the source.
/// In all cases except Reveal, we obtain the public key from the context.
/// However, the purpose of Reveal is to register the public key in the context,
/// making it a special case. In this case, we obtain the public key
/// from the operation's payload. When processing a batch, the reveal operation is the
/// first operation on it.
fn get_revealed_key(
    tez_accounts: &impl KeySpace,
    account: &TezosImplicitAccount,
    first_content: &ManagerOperationContent,
) -> Result<PublicKey, ValidityError> {
    match first_content {
        ManagerOperationContent::Reveal(content) => {
            let pk = content.operation.pk.clone();
            // The revealed key must belong to the source. Otherwise an attacker
            // could authenticate a batch with their own key while charging the
            // victim's fee/counter: application would later reject the reveal
            // with InconsistentPublicKey, but the fee/counter debit is already
            // written. Reject here, before any state change (mirrors the
            // application-phase check in `reveal`).
            if pk.pk_hash() != *account.pkh() {
                return Err(ValidityError::InconsistentPublicKey(account.pkh().clone()));
            }
            Ok(pk)
        }
        _ => {
            let manager = account.manager(tez_accounts)?;
            match manager {
                Manager::Revealed(public_key) => Ok(public_key),
                Manager::NotRevealed(public_key_hash) => {
                    Err(ValidityError::UnrevealedManagerKey(public_key_hash))
                }
            }
        }
    }
}

// Inspired from `check_storage_limit` in `src/proto_alpha/lib_protocol/validate.ml`
fn check_storage_limit(
    hard_storage_limit_per_operation: &Narith,
    storage_limit: &Narith,
) -> Result<(), ValidityError> {
    if storage_limit.0 <= hard_storage_limit_per_operation.0 {
        Ok(())
    } else {
        Err(ValidityError::StorageLimitTooHigh)
    }
}

fn validate_source(
    tez_accounts: &impl KeySpace,
    content: &[ManagerOperationContent],
) -> Result<(PublicKey, TezosImplicitAccount), ValidityError> {
    let source = &content[0].source()?;

    for c in content {
        if c.source()? != *source {
            return Err(ValidityError::MultipleSources);
        }
    }

    if !mir::ast::implicit_account_allowed(source) {
        return Err(ValidityError::ForbiddenImplicitAccount((*source).clone()));
    }

    let account = context::implicit_from_public_key_hash(source)?;

    // Account must exist in the durable storage
    if !account.allocated(tez_accounts)? {
        return Err(ValidityError::EmptyImplicitContract);
    }

    let pk = get_revealed_key(tez_accounts, &account, &content[0])?;

    Ok((pk, account))
}

fn validate_individual_operation(
    content: ManagerOperation<OperationContent>,
    account_balance: &mut Mutez,
    account_counter: &mut Narith,
    total_fees: &mut Mutez,
    mut gas: TezlinkOperationGas,
) -> Result<ValidatedOperation, ValidityError> {
    gas.consume(crate::gas::Cost::manager_operation())?;
    check_and_increment_counter(account_counter, &content.counter)?;
    check_storage_limit(
        &HARD_STORAGE_LIMIT_PER_OPERATION.into(),
        &content.storage_limit,
    )?;
    log!(
        Debug,
        "Validation: OK - the storage_limit {:?} does not exceed the {:?} threshold.",
        &content.storage_limit,
        HARD_STORAGE_LIMIT_PER_OPERATION
    );

    // A crafted `fee`, `amount` (Transaction) or `balance` (Origination)
    // outside the mutez domain is invalid here, rather than surfacing
    // later as a downstream conversion failure deep in the apply path
    // (`CantPayFees`, `BalanceTooLow`).
    let fee = Mutez::try_from(&content.fee)
        .map_err(|_| ValidityError::AmountOutOfDomain(content.fee.clone()))?;
    let amount = match &content.operation {
        OperationContent::Transfer(transfer) => {
            if let Contract::Implicit(pkh) = &transfer.destination {
                if !mir::ast::implicit_account_allowed(pkh) {
                    return Err(ValidityError::ForbiddenImplicitAccount(pkh.clone()));
                }
            }
            Mutez::try_from(&transfer.amount)
                .map_err(|_| ValidityError::AmountOutOfDomain(transfer.amount.clone()))?
        }
        OperationContent::Origination(origination) => {
            Mutez::try_from(&origination.balance).map_err(|_| {
                ValidityError::AmountOutOfDomain(origination.balance.clone())
            })?
        }
        OperationContent::Reveal(_) => Mutez::ZERO,
    };

    // Every individual fee is validated into the mutez domain above; only
    // the running batch total can still overflow it. Checked independent
    // of the solvency debit below, so a batch that merely *declares* an
    // out-of-domain total is invalid regardless of what the source can
    // actually pay — never a raw sum left to overflow later and abort
    // the block.
    let new_total_fees = total_fees.checked_add(fee).map_err(|_| {
        ValidityError::AmountOutOfDomain(Narith(
            &total_fees.to_narith().0 + &content.fee.0,
        ))
    })?;
    *total_fees = new_total_fees;

    // The manager account must be solvent to pay the announced fees.
    *account_balance = account_balance
        .checked_sub(fee)
        .map_err(|_| ValidityError::CantPayFees(fee))?;

    log!(Debug,
        "Validation: OK - the source can pay {:?} in fees, being left with a new balance of {:?}.",
        &content.fee,
        account_balance
    );

    Ok(ValidatedOperation {
        balance_updates: Vec::new(),
        gas,
        content,
        fee,
        amount,
    })
}

pub struct ValidatedOperation {
    /// The balance updates of the operation: none when it is validated, then
    /// those of its fee, added when the fee is debited.
    pub balance_updates: Vec<BalanceUpdate>,
    /// Gas available to this operation.
    /// Set from the operation's declared gas_limit, except for the
    /// first operation in a batch: some of that operation's gas is consumed
    /// during validation.
    pub gas: TezlinkOperationGas,
    pub content: ManagerOperation<OperationContent>,
    /// The fee of the operation.
    pub fee: Mutez,
    /// The operation's amount (Transaction) or initial balance
    /// (Origination), already validated to lie in the mutez domain.
    /// `Mutez::ZERO` for Reveal, which carries neither.
    pub amount: Mutez,
}

pub struct ValidatedBatch {
    pub source_account: TezosImplicitAccount,
    // Used in TezosX to produce aliases
    pub source_public_key: Vec<u8>,
    pub validated_operations: Vec<ValidatedOperation>,
    /// Sum of every validated operation's fee, checked against the
    /// mutez domain.
    pub total_fees: Mutez,
}

pub fn verify_signature(
    content: &[ManagerOperationContent],
    signature: tezos_crypto_rs::hash::UnknownSignature,
    branch: tezos_crypto_rs::hash::BlockHash,
    pk: &PublicKey,
    validation_gas: &mut TezlinkOperationGas,
) -> Result<bool, ValidityError> {
    let serialized_unsigned_operation = serialize_unsigned_operation(&branch, content)
        .map_err(|_| ValidityError::InvalidSignature)?;
    validation_gas.consume(crate::gas::Cost::check_signature(
        pk,
        &serialized_unsigned_operation,
    )?)?;
    let signature = &signature.into();
    // The verify_signature function never returns false. If the verification
    // is incorrect the function will return an Error and it's up to us to
    // transform that into a `false` boolean if we want.
    let check = pk
        .verify_signature(signature, &serialized_unsigned_operation)
        .unwrap_or(false);
    Ok(check)
}

/// Runs the checks of [`execute_validation`] and returns the validated batch,
/// with the counter of the source after the batch.
///
/// Fails with a [`ValidityError`] when a check fails or when the source cannot
/// be read.
fn check_batch(
    tez_accounts: &impl KeySpace,
    operation: tezos_tezlink::operation::Operation,
    skip_signature_check: bool,
    required_fees: Option<Mutez>,
) -> Result<(ValidatedBatch, Narith), ValidityError> {
    if operation.content.is_empty() {
        return Err(ValidityError::EmptyBatch);
    }

    // Initialize the validation gas using the gas limit of the first operation in the batch
    let mut validation_gas =
        TezlinkOperationGas::start(operation.content[0].gas_limit()?)
            .map_err(|err| ValidityError::GasLimitSetError(err.to_string()))?;

    let (pk, source_account) = validate_source(tez_accounts, &operation.content)?;

    match verify_signature(
        &operation.content,
        operation.signature,
        operation.branch,
        &pk,
        &mut validation_gas,
    ) {
        Ok(true) => log!(Debug, "Validation: OK - Signature is valid."),
        _ => {
            if skip_signature_check {
                log!(
                    Debug,
                    "Validation: Signature is invalid but signature check is disabled."
                )
            } else {
                return Err(ValidityError::InvalidSignature);
            }
        }
    }

    let mut unvalidated_operation: Vec<ManagerOperation<OperationContent>> = operation
        .content
        .into_iter()
        .map(<ManagerOperation<OperationContent>>::try_from_manager_operation_content)
        .collect::<Result<_, _>>()?;

    let mut source_balance = source_account.balance(tez_accounts)?;
    let mut source_counter = source_account.counter(tez_accounts)?;

    let mut validated_operations = Vec::new();
    let mut total_fees = Mutez::ZERO;

    // Charge the gas for the validation on the first operation of the batch
    let gas_charged_operation = unvalidated_operation.remove(0);
    validated_operations.push(validate_individual_operation(
        gas_charged_operation,
        &mut source_balance,
        &mut source_counter,
        &mut total_fees,
        validation_gas,
    )?);
    for content in unvalidated_operation {
        let operation_gas = TezlinkOperationGas::start(&content.gas_limit)
            .map_err(|err| ValidityError::GasLimitSetError(err.to_string()))?;
        let validated_operation = validate_individual_operation(
            content,
            &mut source_balance,
            &mut source_counter,
            &mut total_fees,
            operation_gas,
        )?;
        validated_operations.push(validated_operation);
    }

    // The total fees of the batch must cover the DA cost of posting this
    // operation to L1 but also the execution gas cost that will be used.
    // During simulation, this check is omitted.
    if let Some(required_fees) = required_fees {
        if total_fees < required_fees {
            log!(
                Error,
                "Insufficient fees: batch provides {:?} mutez but needs {:?} mutez",
                total_fees,
                required_fees
            );
            return Err(ValidityError::InsufficientFee);
        }
    }

    let mut source_public_key = Vec::new();
    pk.bin_write(&mut source_public_key)
        .map_err(ValidityError::PublicKeyEncoding)?;

    Ok((
        ValidatedBatch {
            source_account,
            source_public_key,
            validated_operations,
            total_fees,
        },
        source_counter,
    ))
}

/// Checks `operation` against the accounts of `rk`, then debits the fees of
/// the batch from the source and sets the counter of the source to the counter
/// of the last operation.
///
/// Accepts a failed signature check when `skip_signature_check` is set, and
/// skips the check that the fees of the batch cover `required_fees` when it is
/// `None`.
///
/// Fails with [`OperationError::Validation`] when a check fails, when the
/// source cannot be read, or when a write of the source fails. The writes
/// come after every check, under a scope of its own: a failed write leaves
/// the accounts as they were. Fails with another [`OperationError`] when that
/// scope cannot be opened or closed.
pub fn execute_validation<Host: StorageV1 + KeySpaceLoader>(
    rk: &mut RuntimeKeyspaces<'_, Host>,
    journal: &mut TezosXJournal,
    operation: tezos_tezlink::operation::Operation,
    skip_signature_check: bool,
    required_fees: Option<Mutez>,
) -> Result<ValidatedBatch, OperationError> {
    let (mut batch, source_counter) = check_batch(
        rk.tez_accounts(),
        operation,
        skip_signature_check,
        required_fees,
    )
    .map_err(OperationError::Validation)?;
    let source = Contract::Implicit(batch.source_account.pkh().clone());
    ValidationScope::run(rk, journal, |tez_accounts| {
        for operation in &mut batch.validated_operations {
            operation.balance_updates.extend(
                debit_fee(tez_accounts, &source, operation.fee)
                    .map_err(OperationError::Validation)?,
            );
        }
        batch
            .source_account
            .info_update(tez_accounts)
            .and_then(|update| update.with_counter(&source_counter))
            .and_then(TezosAccountInfoUpdate::apply)
            .map_err(|error| OperationError::Validation(error.into()))?;
        Ok(Close::Commit(batch))
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use tezos_evm_runtime::runtime::MockKernelHost;
    use tezos_evm_runtime::runtime_keyspaces::RuntimeKeyspaces;
    use tezos_tezlink::operation::Operation;

    // `execute_validation` writes the accounts only after every check: the
    // checks run in `check_batch`, which only reads them. This test stops
    // compiling when `check_batch` gets the accounts by `&mut`.
    #[test]
    fn check_batch_only_reads_the_accounts() {
        type Checked = Result<(ValidatedBatch, Narith), ValidityError>;
        fn read_only<K: KeySpace>(_: &K) {
            let _: fn(&K, Operation, bool, Option<Mutez>) -> Checked = check_batch;
        }
        let mut host = MockKernelHost::default();
        let rk = RuntimeKeyspaces::init(&mut host).unwrap();
        read_only(rk.tez_accounts());
    }
}
