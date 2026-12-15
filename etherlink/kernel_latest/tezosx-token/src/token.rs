// SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>
//
// SPDX-License-Identifier: MIT

//! The vocabulary of a native-token move — who gives, who receives,
//! what the move reports — and the entry points that perform one.

use primitive_types::H160;
use tezos_protocol::contract::Contract;
use tezosx_types::{Mutez, Wei};

use crate::ledger::{EvmLedger, TezosLedger, TokenError};

/// Something that holds a wei-denominated balance.
#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub enum EvmHolder {
    /// An EVM account.
    Account(H160),
    /// The data-availability fee container: a real holder with a durable
    /// balance, not an account in the account map. The pre-charge that
    /// opens a transaction credits it, and settlement drains it to the
    /// sequencer pool or to the burn sink.
    DaFees,
}

/// Something that holds a mutez-denominated balance.
#[derive(Clone, PartialEq, Eq, Debug)]
pub enum TezosHolder {
    /// A Tezos account: an implicit account or an originated contract.
    Account(Contract),
}

/// Where minted value comes from: a point at which value enters the
/// two-ledger system. Never a stand-in for an internal leg.
#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub enum Source {
    /// XTZ deposited from L1.
    L1Deposit,
}

/// Where burned value goes: a point at which value leaves the
/// two-ledger system. Never a stand-in for an internal leg.
#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub enum Sink {
    /// DA fee of a transaction included while no sequencer pool is
    /// configured; recorded on the burned-fees counter.
    UnclaimedDaFee,
    /// The value of an L1 deposit whose bridge call fails: it leaves the
    /// two-ledger system, the deposited tez staying locked on L1.
    FailedDeposit,
    /// The fee paid for the storage that a Michelson operation allocates.
    StorageFees,
    // TODO: https://linear.app/tezos/issue/ENG-20
    //   Hold the fees in a container until their settlement: this sink
    //   stands in for that internal leg.
    /// The fee of a Michelson operation, taken from its source at
    /// validation.
    BlockFees,
}

/// The `from` of a move: a holder that is debited, or a source that
/// mints.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum Giver<H> {
    Holder(H),
    Mint(Source),
}

/// The `to` of a move: a holder that is credited, or a sink that burns.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum Receiver<H> {
    Holder(H),
    Burn(Sink),
}

/// One end of a move, as the balance updates name it.
#[derive(Clone, PartialEq, Eq, Debug)]
pub enum AccountRef {
    Evm(EvmHolder),
    Tezos(TezosHolder),
    Source(Source),
    Sink(Sink),
}

/// What a move did to one end of it, in the unit of the ledger it
/// happened on.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum Change<A> {
    Credited(A),
    Debited(A),
}

/// One leg of a move.
#[derive(Clone, PartialEq, Eq, Debug)]
pub struct BalanceUpdate<A> {
    pub account: AccountRef,
    pub change: Change<A>,
}

/// Both legs of a move.
#[derive(Clone, PartialEq, Eq, Debug)]
pub struct TransferUpdates<A> {
    /// What left `from`: a debit, or a mint.
    pub from: BalanceUpdate<A>,
    /// What reached `to`: a credit, or a burn.
    pub to: BalanceUpdate<A>,
}

fn update<A>(account: AccountRef, change: Change<A>) -> BalanceUpdate<A> {
    BalanceUpdate { account, change }
}

/// The native-token module's entry points.
pub struct Token;

impl Token {
    /// Move `amount` wei from `from` to `to`, and report the debit (or
    /// mint) and the credit (or burn) it performed.
    /// `None` when the amount is zero: nothing moves, so there is
    /// nothing to report.
    ///
    /// Not atomic: on `Err` the debit may already have landed, and this
    /// does not put it back. The caller must hold a rollback frame that
    /// covers the whole move and unwind it on `Err`.
    pub fn transfer_wei<L: EvmLedger>(
        ledger: &mut L,
        from: Giver<EvmHolder>,
        to: Receiver<EvmHolder>,
        amount: Wei,
    ) -> Result<Option<TransferUpdates<Wei>>, TokenError<Wei>> {
        if amount == Wei::ZERO {
            return Ok(None);
        }
        let debit = match from {
            Giver::Holder(holder) => {
                // Token is the sanctioned caller of the ledger mutators.
                #[allow(clippy::disallowed_methods)]
                ledger.debit(&holder, amount)?;
                update(AccountRef::Evm(holder), Change::Debited(amount))
            }
            Giver::Mint(source) => {
                // Token is the sanctioned caller of the ledger mutators.
                #[allow(clippy::disallowed_methods)]
                ledger.record_mint(&source, amount)?;
                update(AccountRef::Source(source), Change::Debited(amount))
            }
        };
        let credit = match to {
            Receiver::Holder(holder) => {
                // Token is the sanctioned caller of the ledger mutators.
                #[allow(clippy::disallowed_methods)]
                ledger.credit(&holder, amount)?;
                update(AccountRef::Evm(holder), Change::Credited(amount))
            }
            Receiver::Burn(sink) => {
                // Token is the sanctioned caller of the ledger mutators.
                #[allow(clippy::disallowed_methods)]
                ledger.record_burn(&sink, amount)?;
                update(AccountRef::Sink(sink), Change::Credited(amount))
            }
        };
        Ok(Some(TransferUpdates {
            from: debit,
            to: credit,
        }))
    }

    /// Move `amount` mutez from `from` to `to`, and report the debit (or
    /// mint) and the credit (or burn) it performed, in that order.
    /// `None` when the amount is zero: nothing moves, so there is
    /// nothing to report.
    ///
    /// Not atomic: on `Err` the debit may already have landed, and this
    /// does not put it back. The caller must hold a rollback frame that
    /// covers the whole move and unwind it on `Err`.
    pub fn transfer_mutez<L: TezosLedger>(
        ledger: &mut L,
        from: Giver<TezosHolder>,
        to: Receiver<TezosHolder>,
        amount: Mutez,
    ) -> Result<Option<TransferUpdates<Mutez>>, TokenError<Mutez, L::Error>> {
        if amount == Mutez::ZERO {
            return Ok(None);
        }
        let debit = match from {
            Giver::Holder(holder) => {
                // Token is the sanctioned caller of the ledger mutators.
                #[allow(clippy::disallowed_methods)]
                ledger.debit(&holder, amount)?;
                update(AccountRef::Tezos(holder), Change::Debited(amount))
            }
            Giver::Mint(source) => {
                // Token is the sanctioned caller of the ledger mutators.
                #[allow(clippy::disallowed_methods)]
                ledger.record_mint(&source, amount)?;
                update(AccountRef::Source(source), Change::Debited(amount))
            }
        };
        let credit = match to {
            Receiver::Holder(holder) => {
                // Token is the sanctioned caller of the ledger mutators.
                #[allow(clippy::disallowed_methods)]
                ledger.credit(&holder, amount)?;
                update(AccountRef::Tezos(holder), Change::Credited(amount))
            }
            Receiver::Burn(sink) => {
                // Token is the sanctioned caller of the ledger mutators.
                #[allow(clippy::disallowed_methods)]
                ledger.record_burn(&sink, amount)?;
                update(AccountRef::Sink(sink), Change::Credited(amount))
            }
        };
        Ok(Some(TransferUpdates {
            from: debit,
            to: credit,
        }))
    }
}

#[cfg(test)]
mod tests {
    use std::collections::HashMap;

    use primitive_types::U256;

    use super::*;

    /// A balance map with mint and burn logs, standing in for the
    /// crates that own the real balances.
    #[derive(Default, Debug)]
    struct MockLedger {
        balances: HashMap<EvmHolder, Wei>,
        minted: Vec<(Source, Wei)>,
        burned: Vec<(Sink, Wei)>,
    }

    impl MockLedger {
        fn with_balance(holder: EvmHolder, amount: Wei) -> Self {
            let mut ledger = MockLedger::default();
            ledger.balances.insert(holder, amount);
            ledger
        }

        fn balance(&self, holder: &EvmHolder) -> Wei {
            self.balances.get(holder).copied().unwrap_or(Wei::ZERO)
        }
    }

    impl EvmLedger for MockLedger {
        fn credit(
            &mut self,
            holder: &EvmHolder,
            amount: Wei,
        ) -> Result<(), TokenError<Wei>> {
            let balance = self.balance(holder);
            let new_balance = balance.as_u256().checked_add(amount.as_u256()).ok_or(
                TokenError::BalanceOverflow {
                    holder: AccountRef::Evm(*holder),
                    balance,
                    amount,
                },
            )?;
            self.balances.insert(*holder, Wei::from_u256(new_balance));
            Ok(())
        }

        fn debit(
            &mut self,
            holder: &EvmHolder,
            amount: Wei,
        ) -> Result<(), TokenError<Wei>> {
            let balance = self.balance(holder);
            let new_balance = balance.as_u256().checked_sub(amount.as_u256()).ok_or(
                TokenError::BalanceTooLow {
                    holder: AccountRef::Evm(*holder),
                    balance,
                    amount,
                },
            )?;
            self.balances.insert(*holder, Wei::from_u256(new_balance));
            Ok(())
        }

        fn record_mint(
            &mut self,
            source: &Source,
            amount: Wei,
        ) -> Result<(), TokenError<Wei>> {
            self.minted.push((*source, amount));
            Ok(())
        }

        fn record_burn(
            &mut self,
            sink: &Sink,
            amount: Wei,
        ) -> Result<(), TokenError<Wei>> {
            self.burned.push((*sink, amount));
            Ok(())
        }
    }

    fn holder(byte: u8) -> EvmHolder {
        EvmHolder::Account(H160::from([byte; 20]))
    }

    fn wei(amount: u64) -> Wei {
        Wei::from_u256(U256::from(amount))
    }

    #[test]
    fn transfer_debits_the_giver_and_credits_the_receiver() {
        let alice = holder(1);
        let bob = holder(2);
        let mut ledger = MockLedger::with_balance(alice, wei(100));

        let updates = Token::transfer_wei(
            &mut ledger,
            Giver::Holder(alice),
            Receiver::Holder(bob),
            wei(30),
        )
        .unwrap();

        assert_eq!(ledger.balance(&alice), wei(70));
        assert_eq!(ledger.balance(&bob), wei(30));
        assert_eq!(
            updates,
            Some(TransferUpdates {
                from: update(AccountRef::Evm(alice), Change::Debited(wei(30))),
                to: update(AccountRef::Evm(bob), Change::Credited(wei(30))),
            })
        );
    }

    #[test]
    fn a_burn_debits_the_giver_and_records_the_sink() {
        let alice = holder(1);
        let mut ledger = MockLedger::with_balance(alice, wei(10));

        let updates = Token::transfer_wei(
            &mut ledger,
            Giver::Holder(alice),
            Receiver::Burn(Sink::UnclaimedDaFee),
            wei(4),
        )
        .unwrap();

        assert_eq!(ledger.balance(&alice), wei(6));
        assert_eq!(ledger.burned, vec![(Sink::UnclaimedDaFee, wei(4))]);
        assert_eq!(
            updates,
            Some(TransferUpdates {
                from: update(AccountRef::Evm(alice), Change::Debited(wei(4))),
                to: update(
                    AccountRef::Sink(Sink::UnclaimedDaFee),
                    Change::Credited(wei(4))
                ),
            })
        );
    }

    #[test]
    fn a_mint_records_the_source_and_credits_the_receiver() {
        let alice = holder(1);
        let mut ledger = MockLedger::default();

        let updates = Token::transfer_wei(
            &mut ledger,
            Giver::Mint(Source::L1Deposit),
            Receiver::Holder(alice),
            wei(4),
        )
        .unwrap();

        assert_eq!(ledger.balance(&alice), wei(4));
        assert_eq!(ledger.minted, vec![(Source::L1Deposit, wei(4))]);
        assert_eq!(
            updates,
            Some(TransferUpdates {
                from: update(
                    AccountRef::Source(Source::L1Deposit),
                    Change::Debited(wei(4))
                ),
                to: update(AccountRef::Evm(alice), Change::Credited(wei(4))),
            })
        );
    }

    #[test]
    fn a_zero_amount_touches_nothing() {
        let alice = holder(1);
        let mut ledger = MockLedger::with_balance(alice, wei(10));

        let updates = Token::transfer_wei(
            &mut ledger,
            Giver::Holder(alice),
            Receiver::Burn(Sink::UnclaimedDaFee),
            Wei::ZERO,
        )
        .unwrap();

        assert!(updates.is_none());
        assert_eq!(ledger.balance(&alice), wei(10));
        assert!(ledger.burned.is_empty());
    }

    #[test]
    fn a_giver_that_cannot_pay_leaves_the_receiver_uncredited() {
        let alice = holder(1);
        let bob = holder(2);
        let mut ledger = MockLedger::with_balance(alice, wei(5));

        let error = Token::transfer_wei(
            &mut ledger,
            Giver::Holder(alice),
            Receiver::Holder(bob),
            wei(6),
        )
        .unwrap_err();

        assert_eq!(
            error,
            TokenError::BalanceTooLow {
                holder: AccountRef::Evm(alice),
                balance: wei(5),
                amount: wei(6),
            }
        );
        assert_eq!(ledger.balance(&alice), wei(5));
        assert_eq!(ledger.balance(&bob), Wei::ZERO);
    }

    #[test]
    fn credit_overflow_surfaces_as_error() {
        let alice = holder(1);
        let bob = holder(2);
        let mut ledger = MockLedger::with_balance(alice, wei(1));
        ledger.balances.insert(bob, Wei::from_u256(U256::MAX));

        let error = Token::transfer_wei(
            &mut ledger,
            Giver::Holder(alice),
            Receiver::Holder(bob),
            wei(1),
        )
        .unwrap_err();

        assert_eq!(
            error,
            TokenError::BalanceOverflow {
                holder: AccountRef::Evm(bob),
                balance: Wei::from_u256(U256::MAX),
                amount: wei(1),
            }
        );
        // The debit ran before the credit failed: the caller is expected
        // to roll the whole move back through its rollback frame.
        assert_eq!(ledger.balance(&alice), Wei::ZERO);
    }

    /// The mutez counterpart of [`MockLedger`].
    #[derive(Default, Debug)]
    struct MockTezosLedger {
        balances: Vec<(TezosHolder, Mutez)>,
        minted: Vec<(Source, Mutez)>,
        burned: Vec<(Sink, Mutez)>,
    }

    impl MockTezosLedger {
        fn with_balance(holder: &TezosHolder, amount: Mutez) -> Self {
            let mut ledger = MockTezosLedger::default();
            ledger.set_balance(holder, amount);
            ledger
        }

        fn balance(&self, holder: &TezosHolder) -> Mutez {
            self.balances
                .iter()
                .find(|(h, _)| h == holder)
                .map_or(Mutez::ZERO, |(_, balance)| *balance)
        }

        fn set_balance(&mut self, holder: &TezosHolder, amount: Mutez) {
            match self.balances.iter_mut().find(|(h, _)| h == holder) {
                Some((_, balance)) => *balance = amount,
                None => self.balances.push((holder.clone(), amount)),
            }
        }
    }

    impl TezosLedger for MockTezosLedger {
        type Error = core::convert::Infallible;

        fn credit(
            &mut self,
            holder: &TezosHolder,
            amount: Mutez,
        ) -> Result<(), TokenError<Mutez, Self::Error>> {
            let balance = self.balance(holder);
            let new_balance =
                balance
                    .checked_add(amount)
                    .map_err(|_| TokenError::BalanceOverflow {
                        holder: AccountRef::Tezos(holder.clone()),
                        balance,
                        amount,
                    })?;
            self.set_balance(holder, new_balance);
            Ok(())
        }

        fn debit(
            &mut self,
            holder: &TezosHolder,
            amount: Mutez,
        ) -> Result<(), TokenError<Mutez, Self::Error>> {
            let balance = self.balance(holder);
            let new_balance =
                balance
                    .checked_sub(amount)
                    .map_err(|_| TokenError::BalanceTooLow {
                        holder: AccountRef::Tezos(holder.clone()),
                        balance,
                        amount,
                    })?;
            self.set_balance(holder, new_balance);
            Ok(())
        }

        fn record_mint(
            &mut self,
            source: &Source,
            amount: Mutez,
        ) -> Result<(), TokenError<Mutez, Self::Error>> {
            self.minted.push((*source, amount));
            Ok(())
        }

        fn record_burn(
            &mut self,
            sink: &Sink,
            amount: Mutez,
        ) -> Result<(), TokenError<Mutez, Self::Error>> {
            self.burned.push((*sink, amount));
            Ok(())
        }
    }

    fn account(b58: &str) -> TezosHolder {
        TezosHolder::Account(Contract::from_b58check(b58).unwrap())
    }

    fn mutez(amount: u64) -> Mutez {
        Mutez::try_from(amount).unwrap()
    }

    #[test]
    fn mutez_transfer_debits_the_giver_and_credits_the_receiver() {
        let alice = account("tz1KqTpEZ7Yob7QbPE4Hy4Wo8fHG8LhKxZSx");
        let bob = account("KT1RJ6PbjHpwc3M5rw5s2Nbmefwbuwbdxton");
        let mut ledger = MockTezosLedger::with_balance(&alice, mutez(100));

        let updates = Token::transfer_mutez(
            &mut ledger,
            Giver::Holder(alice.clone()),
            Receiver::Holder(bob.clone()),
            mutez(30),
        )
        .unwrap();

        assert_eq!(ledger.balance(&alice), mutez(70));
        assert_eq!(ledger.balance(&bob), mutez(30));
        assert_eq!(
            updates,
            Some(TransferUpdates {
                from: update(AccountRef::Tezos(alice), Change::Debited(mutez(30))),
                to: update(AccountRef::Tezos(bob), Change::Credited(mutez(30))),
            })
        );
    }

    #[test]
    fn mutez_mint_and_burn_record_the_source_and_the_sink() {
        let alice = account("tz1KqTpEZ7Yob7QbPE4Hy4Wo8fHG8LhKxZSx");
        let mut ledger = MockTezosLedger::default();

        let mint = Token::transfer_mutez(
            &mut ledger,
            Giver::Mint(Source::L1Deposit),
            Receiver::Holder(alice.clone()),
            mutez(4),
        )
        .unwrap();
        let burn = Token::transfer_mutez(
            &mut ledger,
            Giver::Holder(alice.clone()),
            Receiver::Burn(Sink::FailedDeposit),
            mutez(3),
        )
        .unwrap();

        assert_eq!(ledger.balance(&alice), mutez(1));
        assert_eq!(ledger.minted, vec![(Source::L1Deposit, mutez(4))]);
        assert_eq!(ledger.burned, vec![(Sink::FailedDeposit, mutez(3))]);
        assert_eq!(
            mint,
            Some(TransferUpdates {
                from: update(
                    AccountRef::Source(Source::L1Deposit),
                    Change::Debited(mutez(4))
                ),
                to: update(AccountRef::Tezos(alice.clone()), Change::Credited(mutez(4))),
            })
        );
        assert_eq!(
            burn,
            Some(TransferUpdates {
                from: update(AccountRef::Tezos(alice), Change::Debited(mutez(3))),
                to: update(
                    AccountRef::Sink(Sink::FailedDeposit),
                    Change::Credited(mutez(3))
                ),
            })
        );
    }

    #[test]
    fn a_zero_mutez_amount_touches_nothing() {
        let alice = account("tz1KqTpEZ7Yob7QbPE4Hy4Wo8fHG8LhKxZSx");
        let bob = account("tz1gjaF81ZRRvdzjobyfVNsAeSC6PScjfQwN");
        let mut ledger = MockTezosLedger::with_balance(&alice, mutez(10));

        let updates = Token::transfer_mutez(
            &mut ledger,
            Giver::Holder(alice.clone()),
            Receiver::Holder(bob.clone()),
            Mutez::ZERO,
        )
        .unwrap();

        assert!(updates.is_none());
        assert_eq!(ledger.balance(&alice), mutez(10));
        assert!(ledger.balances.iter().all(|(h, _)| h != &bob));
    }

    #[test]
    fn a_mutez_giver_that_cannot_pay_leaves_the_receiver_uncredited() {
        let alice = account("tz1KqTpEZ7Yob7QbPE4Hy4Wo8fHG8LhKxZSx");
        let bob = account("tz1gjaF81ZRRvdzjobyfVNsAeSC6PScjfQwN");
        let mut ledger = MockTezosLedger::with_balance(&alice, mutez(5));

        let error = Token::transfer_mutez(
            &mut ledger,
            Giver::Holder(alice.clone()),
            Receiver::Holder(bob.clone()),
            mutez(6),
        )
        .unwrap_err();

        assert_eq!(
            error,
            TokenError::BalanceTooLow {
                holder: AccountRef::Tezos(alice.clone()),
                balance: mutez(5),
                amount: mutez(6),
            }
        );
        assert_eq!(ledger.balance(&alice), mutez(5));
        assert_eq!(ledger.balance(&bob), Mutez::ZERO);
    }
}
