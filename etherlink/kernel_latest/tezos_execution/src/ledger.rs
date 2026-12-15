// SPDX-FileCopyrightText: 2026 Functori <contact@functori.com>
//
// SPDX-License-Identifier: MIT

//! The Michelson ledger of the token module, over the Tezos accounts
//! keyspace, and the receipt entries of its moves.

use tezos_protocol::contract::Contract;
use tezos_smart_rollup_keyspace::{KeyError, KeySpace, KeySpaceError};
use tezos_tezlink::operation_result::{Balance, BalanceUpdate, UpdateOrigin};
use tezosx_token::{
    AccountRef, Change, Sink, Source, TezosHolder, TezosLedger, TokenError,
    TransferUpdates,
};
use tezosx_types::{Mutez, StorageReadErrorKind};

use crate::account_storage::{TezosAccount, TezosOriginatedAccount};
use crate::context;
use crate::depositor;

/// Why the Michelson ledger failed on its own.
#[derive(Debug, PartialEq, Eq)]
pub enum AccountsLedgerError {
    /// A key of the holder's account is not a valid key.
    Key(KeyError),
    /// Reading or writing the balance of the holder's account failed.
    KeySpace(KeySpaceError<StorageReadErrorKind>),
    /// Burning into a sink that the Michelson ledger does not feed.
    UnsupportedSink(Sink),
}

type Result<T> = core::result::Result<T, TokenError<Mutez, AccountsLedgerError>>;

fn key_failure(error: KeyError) -> TokenError<Mutez, AccountsLedgerError> {
    TokenError::Backend(AccountsLedgerError::Key(error))
}

fn storage_failure(
    error: KeySpaceError<StorageReadErrorKind>,
) -> TokenError<Mutez, AccountsLedgerError> {
    TokenError::Backend(AccountsLedgerError::KeySpace(error))
}

/// The Michelson ledger: the balances of the accounts of a Tezos
/// accounts keyspace.
pub struct AccountsLedger<'a, K>(&'a mut K);

impl<'a, K: KeySpace> AccountsLedger<'a, K> {
    pub fn new(tez_accounts: &'a mut K) -> Self {
        Self(tez_accounts)
    }
}

fn debit_account(
    tez_accounts: &mut impl KeySpace,
    holder: &TezosHolder,
    account: &impl TezosAccount,
    amount: Mutez,
) -> Result<()> {
    let balance = account.balance(tez_accounts).map_err(storage_failure)?;
    let new_balance =
        balance
            .checked_sub(amount)
            .map_err(|_| TokenError::BalanceTooLow {
                holder: AccountRef::Tezos(holder.clone()),
                balance,
                amount,
            })?;
    // Sanctioned account-balance write: this is where the seal sends every
    // debit on this ledger.
    #[allow(clippy::disallowed_methods)]
    account
        .set_balance(tez_accounts, &new_balance)
        .map_err(|error| storage_failure(error.widen()))
}

fn credit_account(
    tez_accounts: &mut impl KeySpace,
    holder: &TezosHolder,
    account: &impl TezosAccount,
    amount: Mutez,
) -> Result<()> {
    let balance = account.balance(tez_accounts).map_err(storage_failure)?;
    let new_balance =
        balance
            .checked_add(amount)
            .map_err(|_| TokenError::BalanceOverflow {
                holder: AccountRef::Tezos(holder.clone()),
                balance,
                amount,
            })?;
    // Sanctioned account-balance write: this is where the seal sends every
    // credit on this ledger.
    #[allow(clippy::disallowed_methods)]
    account
        .set_balance(tez_accounts, &new_balance)
        .map_err(|error| storage_failure(error.widen()))
}

impl<K: KeySpace> TezosLedger for AccountsLedger<'_, K> {
    type Error = AccountsLedgerError;

    fn credit(&mut self, holder: &TezosHolder, amount: Mutez) -> Result<()> {
        let TezosHolder::Account(contract) = holder;
        match contract {
            Contract::Implicit(pkh) => {
                let account =
                    context::implicit_from_public_key_hash(pkh).map_err(key_failure)?;
                credit_account(self.0, holder, &account, amount)
            }
            Contract::Originated(kt1) => {
                let account =
                    TezosOriginatedAccount::from_kt1(kt1).map_err(key_failure)?;
                credit_account(self.0, holder, &account, amount)
            }
        }
    }

    fn debit(&mut self, holder: &TezosHolder, amount: Mutez) -> Result<()> {
        let TezosHolder::Account(contract) = holder;
        match contract {
            Contract::Implicit(pkh) => {
                let account =
                    context::implicit_from_public_key_hash(pkh).map_err(key_failure)?;
                debit_account(self.0, holder, &account, amount)
            }
            Contract::Originated(kt1) => {
                let account =
                    TezosOriginatedAccount::from_kt1(kt1).map_err(key_failure)?;
                debit_account(self.0, holder, &account, amount)
            }
        }
    }

    fn record_mint(&mut self, source: &Source, _amount: Mutez) -> Result<()> {
        match source {
            Source::L1Deposit => Ok(()),
        }
    }

    fn record_burn(&mut self, sink: &Sink, _amount: Mutez) -> Result<()> {
        match sink {
            Sink::StorageFees | Sink::BlockFees => Ok(()),
            Sink::UnclaimedDaFee | Sink::FailedDeposit => Err(TokenError::Backend(
                AccountsLedgerError::UnsupportedSink(*sink),
            )),
        }
    }
}

/// The balance a receipt shows for `account`: the account itself,
/// [`depositor`] for tez minted from an XTZ deposit, the storage fees for
/// tez burned as storage fees, or the block fees for [`Sink::BlockFees`].
/// Fails with `account` when it has no Tezos balance to show.
fn tezos_balance(account: AccountRef) -> core::result::Result<Balance, AccountRef> {
    match account {
        AccountRef::Tezos(TezosHolder::Account(contract)) => {
            Ok(Balance::Account(contract))
        }
        AccountRef::Source(Source::L1Deposit) => {
            Ok(Balance::Account(Contract::Implicit(depositor())))
        }
        AccountRef::Sink(Sink::StorageFees) => Ok(Balance::StorageFees),
        AccountRef::Sink(Sink::BlockFees) => Ok(Balance::BlockFees),
        AccountRef::Evm(_)
        | AccountRef::Sink(Sink::UnclaimedDaFee | Sink::FailedDeposit) => Err(account),
    }
}

/// The receipt entries of a move on the Michelson ledger, debit first. A
/// move of zero tez has none.
///
/// Fails with the end of the move that has no Tezos balance to show: an
/// EVM account, or a sink other than the storage fees and the block fees.
pub fn tezos_receipt(
    updates: Option<TransferUpdates<Mutez>>,
) -> core::result::Result<Vec<BalanceUpdate>, AccountRef> {
    let Some(TransferUpdates { from, to }) = updates else {
        return Ok(vec![]);
    };
    [from, to]
        .into_iter()
        .map(|update| {
            let changes = match update.change {
                Change::Debited(amount) => -i64::from(amount),
                Change::Credited(amount) => i64::from(amount),
            };
            Ok(BalanceUpdate {
                balance: tezos_balance(update.account)?,
                changes,
                update_origin: UpdateOrigin::BlockApplication,
            })
        })
        .collect()
}

#[cfg(test)]
mod tests {
    // Tests set balances directly to set up their state.
    #![allow(clippy::disallowed_methods)]
    use tezos_evm_runtime::runtime::MockKernelHost;
    use tezos_evm_runtime::runtime_keyspaces::RuntimeKeyspaces;
    use tezosx_token::{Giver, Receiver, Token};

    use super::*;

    const ALICE: &str = "tz1KqTpEZ7Yob7QbPE4Hy4Wo8fHG8LhKxZSx";
    const KT1: &str = "KT1RJ6PbjHpwc3M5rw5s2Nbmefwbuwbdxton";

    fn mutez(amount: u64) -> Mutez {
        Mutez::try_from(amount).unwrap()
    }

    fn funded_implicit(
        tez_accounts: &mut impl KeySpace,
        amount: u64,
    ) -> (TezosHolder, impl TezosAccount) {
        let contract = Contract::from_b58check(ALICE).unwrap();
        let account = context::implicit_from_contract(&contract).unwrap();
        account.allocate(tez_accounts).unwrap();
        account.set_balance(tez_accounts, &mutez(amount)).unwrap();
        (TezosHolder::Account(contract), account)
    }

    fn originated() -> (TezosHolder, impl TezosAccount) {
        let contract = Contract::from_b58check(KT1).unwrap();
        let account = context::originated_from_contract(&contract).unwrap();
        (TezosHolder::Account(contract), account)
    }

    #[test]
    fn transfer_moves_the_balance_between_accounts() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let (alice, alice_account) = funded_implicit(rk.tez_accounts_mut(), 100);
        let (contract, contract_account) = originated();

        Token::transfer_mutez(
            &mut AccountsLedger::new(rk.tez_accounts_mut()),
            Giver::Holder(alice),
            Receiver::Holder(contract),
            mutez(30),
        )
        .unwrap();

        assert_eq!(alice_account.balance(rk.tez_accounts()).unwrap(), mutez(70));
        assert_eq!(
            contract_account.balance(rk.tez_accounts()).unwrap(),
            mutez(30)
        );
    }

    #[test]
    fn a_giver_that_cannot_pay_is_reported_with_its_balance() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let (alice, _) = funded_implicit(rk.tez_accounts_mut(), 5);
        let (contract, contract_account) = originated();

        let error = Token::transfer_mutez(
            &mut AccountsLedger::new(rk.tez_accounts_mut()),
            Giver::Holder(alice.clone()),
            Receiver::Holder(contract),
            mutez(6),
        )
        .unwrap_err();

        assert_eq!(
            error,
            TokenError::BalanceTooLow {
                holder: AccountRef::Tezos(alice),
                balance: mutez(5),
                amount: mutez(6),
            }
        );
        assert_eq!(
            contract_account.balance(rk.tez_accounts()).unwrap(),
            Mutez::ZERO
        );
    }

    #[test]
    fn an_xtz_deposit_credits_an_account_with_no_record() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let contract = Contract::from_b58check(ALICE).unwrap();
        let account = context::implicit_from_contract(&contract).unwrap();
        let amount = mutez(5);

        Token::transfer_mutez(
            &mut AccountsLedger::new(rk.tez_accounts_mut()),
            Giver::Mint(Source::L1Deposit),
            Receiver::Holder(TezosHolder::Account(contract)),
            amount,
        )
        .unwrap();

        assert_eq!(account.balance(rk.tez_accounts()).unwrap(), amount);
    }

    #[test]
    fn a_storage_fee_burn_debits_the_holder_and_credits_storage_fees() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let (alice, alice_account) = funded_implicit(rk.tez_accounts_mut(), 100);

        let updates = Token::transfer_mutez(
            &mut AccountsLedger::new(rk.tez_accounts_mut()),
            Giver::Holder(alice),
            Receiver::Burn(Sink::StorageFees),
            mutez(30),
        )
        .unwrap();

        assert_eq!(alice_account.balance(rk.tez_accounts()).unwrap(), mutez(70));
        assert_eq!(
            tezos_receipt(updates),
            Ok(vec![
                BalanceUpdate {
                    balance: Balance::Account(Contract::from_b58check(ALICE).unwrap()),
                    changes: -30,
                    update_origin: UpdateOrigin::BlockApplication,
                },
                BalanceUpdate {
                    balance: Balance::StorageFees,
                    changes: 30,
                    update_origin: UpdateOrigin::BlockApplication,
                },
            ])
        );
    }

    #[test]
    fn evm_sinks_are_refused() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let (alice, _) = funded_implicit(rk.tez_accounts_mut(), 5);

        let burn = Token::transfer_mutez(
            &mut AccountsLedger::new(rk.tez_accounts_mut()),
            Giver::Holder(alice),
            Receiver::Burn(Sink::FailedDeposit),
            mutez(1),
        )
        .unwrap_err();

        assert_eq!(
            burn,
            TokenError::Backend(AccountsLedgerError::UnsupportedSink(
                Sink::FailedDeposit
            ))
        );
    }

    #[test]
    fn a_receipt_shows_the_debit_then_the_credit() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let (alice, _) = funded_implicit(rk.tez_accounts_mut(), 100);
        let (contract, _) = originated();

        let updates = Token::transfer_mutez(
            &mut AccountsLedger::new(rk.tez_accounts_mut()),
            Giver::Holder(alice),
            Receiver::Holder(contract),
            mutez(30),
        )
        .unwrap();

        assert_eq!(
            tezos_receipt(updates),
            Ok(BalanceUpdate::transfer(
                Contract::from_b58check(ALICE).unwrap(),
                Contract::from_b58check(KT1).unwrap(),
                mutez(30),
            ))
        );
    }

    #[test]
    fn a_zero_move_has_no_receipt() {
        assert_eq!(tezos_receipt(None), Ok(vec![]));
    }

    #[test]
    fn a_receipt_shows_an_xtz_deposit_as_a_debit_of_the_depositor() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let contract = Contract::from_b58check(ALICE).unwrap();
        let amount = mutez(5);

        let updates = Token::transfer_mutez(
            &mut AccountsLedger::new(rk.tez_accounts_mut()),
            Giver::Mint(Source::L1Deposit),
            Receiver::Holder(TezosHolder::Account(contract.clone())),
            amount,
        )
        .unwrap();

        assert_eq!(
            tezos_receipt(updates),
            Ok(BalanceUpdate::transfer(
                Contract::Implicit(depositor()),
                contract,
                amount,
            ))
        );
    }

    #[test]
    fn a_fee_burned_into_the_block_fees_shows_in_the_receipt() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let (alice, alice_account) = funded_implicit(rk.tez_accounts_mut(), 5);

        let updates = Token::transfer_mutez(
            &mut AccountsLedger::new(rk.tez_accounts_mut()),
            Giver::Holder(alice),
            Receiver::Burn(Sink::BlockFees),
            mutez(2),
        )
        .unwrap();

        assert_eq!(alice_account.balance(rk.tez_accounts()).unwrap(), mutez(3));
        assert_eq!(
            tezos_receipt(updates),
            Ok(vec![
                BalanceUpdate {
                    balance: Balance::Account(Contract::from_b58check(ALICE).unwrap()),
                    changes: -2,
                    update_origin: UpdateOrigin::BlockApplication,
                },
                BalanceUpdate {
                    balance: Balance::BlockFees,
                    changes: 2,
                    update_origin: UpdateOrigin::BlockApplication,
                },
            ])
        );
    }

    #[test]
    fn a_receipt_refuses_an_end_with_no_tezos_balance() {
        let (contract, _) = originated();
        let updates = TransferUpdates {
            from: tezosx_token::BalanceUpdate {
                account: AccountRef::Tezos(contract),
                change: Change::Debited(mutez(1)),
            },
            to: tezosx_token::BalanceUpdate {
                account: AccountRef::Sink(Sink::FailedDeposit),
                change: Change::Credited(mutez(1)),
            },
        };

        assert_eq!(
            tezos_receipt(Some(updates)),
            Err(AccountRef::Sink(Sink::FailedDeposit))
        );
    }
}
