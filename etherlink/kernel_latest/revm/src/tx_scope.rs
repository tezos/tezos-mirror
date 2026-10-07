// SPDX-FileCopyrightText: 2026 Functori <contact@functori.com>
//
// SPDX-License-Identifier: MIT

//! The EVM ledger as a transaction sees it.

use revm::context_interface::journaled_state::account::JournaledAccountTr;
use revm::context_interface::journaled_state::JournalTr;
use revm::primitives::U256;
use tezos_smart_rollup_host::storage::StorageV1;
use tezos_smart_rollup_keyspace::KeySpaceLoader;
use tezosx_interfaces::Registry;
use tezosx_token::{AccountRef, EvmHolder, EvmLedger, Sink, Source, TokenError};
use tezosx_types::Wei;

use crate::helpers::legacy::{alloy_to_u256, h160_to_alloy, u256_to_alloy};
use crate::journal::Journal;

/// The EVM ledger over a transaction's journal: each move is a journal
/// entry at the journal's current depth. It holds accounts only.
pub struct TxScope<'j, 'a, 'host, Host, R>(&'j mut Journal<'a, 'host, Host, R>)
where
    Host: StorageV1 + KeySpaceLoader,
    R: Registry<Journal = tezosx_journal::TezosXJournal>;

impl<'j, 'a, 'host, Host, R> TxScope<'j, 'a, 'host, Host, R>
where
    Host: StorageV1 + KeySpaceLoader,
    R: Registry<Journal = tezosx_journal::TezosXJournal>,
{
    pub fn new(journal: &'j mut Journal<'a, 'host, Host, R>) -> Self {
        Self(journal)
    }
}

fn wei(amount: U256) -> Wei {
    Wei::from_u256(alloy_to_u256(&amount))
}

fn evm_u256(amount: Wei) -> U256 {
    u256_to_alloy(&amount.as_u256())
}

fn out_of_scope(holder: &EvmHolder) -> TokenError<Wei> {
    TokenError::Backend(format!("{holder:?} is not held in a transaction's scope"))
}

impl<Host, R> EvmLedger for TxScope<'_, '_, '_, Host, R>
where
    Host: StorageV1 + KeySpaceLoader,
    R: Registry<Journal = tezosx_journal::TezosXJournal>,
{
    fn credit(&mut self, holder: &EvmHolder, amount: Wei) -> Result<(), TokenError<Wei>> {
        let EvmHolder::Account(address) = holder else {
            return Err(out_of_scope(holder));
        };
        let mut account = self
            .0
            .load_account_mut(h160_to_alloy(address))
            .map_err(|e| TokenError::Backend(e.to_string()))?;
        let balance = *account.data.balance();
        if account.data.incr_balance(evm_u256(amount)) {
            Ok(())
        } else {
            Err(TokenError::BalanceOverflow {
                holder: AccountRef::Evm(*holder),
                balance: wei(balance),
                amount,
            })
        }
    }

    fn debit(&mut self, holder: &EvmHolder, amount: Wei) -> Result<(), TokenError<Wei>> {
        let EvmHolder::Account(address) = holder else {
            return Err(out_of_scope(holder));
        };
        let mut account = self
            .0
            .load_account_mut(h160_to_alloy(address))
            .map_err(|e| TokenError::Backend(e.to_string()))?;
        let balance = *account.data.balance();
        if account.data.decr_balance(evm_u256(amount)) {
            Ok(())
        } else {
            Err(TokenError::BalanceTooLow {
                holder: AccountRef::Evm(*holder),
                balance: wei(balance),
                amount,
            })
        }
    }

    fn record_mint(
        &mut self,
        source: &Source,
        _amount: Wei,
    ) -> Result<(), TokenError<Wei>> {
        match source {
            Source::L1Deposit => Ok(()),
        }
    }

    fn record_burn(&mut self, sink: &Sink, _amount: Wei) -> Result<(), TokenError<Wei>> {
        match sink {
            Sink::FailedDeposit => Ok(()),
            Sink::UnclaimedDaFee => Err(TokenError::Backend(format!(
                "{sink:?} is not recorded in a transaction's scope"
            ))),
        }
    }
}
