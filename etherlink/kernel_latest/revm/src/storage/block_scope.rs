// SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>
//
// SPDX-License-Identifier: MIT

//! The EVM ledger as the kernel sees it outside a transaction.

use tezos_ethereum::keyspace::KeySpaceExtU256;
use tezos_evm_runtime::runtime_keyspaces::{
    BigMapsTreeHost, RuntimeKeyspaces, SafeCopyError,
};
use tezos_smart_rollup_keyspace::{KeySpace, KeySpaceError, KeySpaceLoader};
use tezosx_token::{AccountRef, EvmHolder, EvmLedger, Sink, Source, TokenError};
use tezosx_types::Wei;

use crate::error::EvmDbError;
use crate::helpers::legacy::h160_to_alloy;
use crate::storage::fees::{read_da_fees_pot, update_burned_fees, DA_FEES_POT};
use crate::storage::world_state_handler::StorageAccount;

/// The block-level EVM ledger: the balances as the kernel moves them
/// between transactions — the fee pre-charge, the settlement that follows
/// it.
///
/// It is built only over a safe copy of the block's keyspaces, which
/// [`Self::run`] opens and closes, so every write of this ledger lands in a
/// copy a revert discards: a handle over the live keyspaces cannot build the
/// ledger at all. In-transaction moves are revm's, journalled and committed
/// through its own funnel; they do not come through here.
pub struct BlockScope<'a, 'host, Host: KeySpaceLoader>(
    &'a mut RuntimeKeyspaces<'host, Host>,
);

/// How [`BlockScope::run`] opens the block's safe copy.
#[derive(Clone, Copy, Debug)]
pub enum Opening {
    /// A new copy of the live keyspaces, see [`RuntimeKeyspaces::start_safe`].
    Start,
    /// The copy a previous run left open, see
    /// [`RuntimeKeyspaces::resume_safe`].
    Resume,
}

/// How the body of [`BlockScope::run`] asks it to close the block's safe
/// copy. Each variant carries the body's value out to the caller.
pub enum Close<T> {
    /// Promote the copy into the live keyspaces.
    Commit(T),
    /// Leave the copy open, for a later run to resume.
    Suspend(T),
    /// Discard the copy.
    Revert(T),
}

impl<Host> BlockScope<'_, '_, Host>
where
    Host: BigMapsTreeHost,
{
    /// Runs `body` in a safe copy of `live`, opened as `opening` says. Then
    /// promotes the copy into `live` on [`Close::Commit`], leaves it open on
    /// [`Close::Suspend`], or reverts it on [`Close::Revert`] or a body error.
    ///
    /// A close error takes precedence over the body's result.
    pub fn run<T, E: From<SafeCopyError>>(
        live: &mut RuntimeKeyspaces<'_, Host>,
        opening: Opening,
        body: impl FnOnce(&mut BlockScope<'_, '_, Host>) -> Result<Close<T>, E>,
    ) -> Result<T, E> {
        let mut copy = match opening {
            Opening::Start => live.start_safe()?,
            Opening::Resume => live.resume_safe()?,
        };
        let result = body(&mut BlockScope(&mut copy));
        match result {
            Ok(Close::Commit(t)) => {
                let keyspaces = copy.into_keyspaces()?;
                live.promote_from(keyspaces)?;
                Ok(t)
            }
            Ok(Close::Suspend(t)) => Ok(t),
            Ok(Close::Revert(t)) => {
                copy.revert_safe()?;
                Ok(t)
            }
            Err(e) => {
                copy.revert_safe()?;
                Err(e)
            }
        }
    }
}

impl<'a, 'host, Host> BlockScope<'a, 'host, Host>
where
    Host: KeySpaceLoader,
{
    /// The runtime keyspaces the scope writes to.
    pub fn rk(&self) -> &RuntimeKeyspaces<'host, Host> {
        self.0
    }

    /// The runtime keyspaces the scope writes to, for the writes that are
    /// not moves on the EVM ledger.
    pub fn rk_mut(&mut self) -> &mut RuntimeKeyspaces<'host, Host> {
        self.0
    }
}

impl<Host> BlockScope<'_, '_, Host>
where
    Host: KeySpaceLoader,
{
    /// Fails unless the DA-fee container is empty.
    ///
    /// The container lives for one transaction: the pre-charge fills it
    /// and the settlement drains it, so anything left after the
    /// settlement is a mis-split. If its lifetime changes, this check
    /// moves with it.
    pub fn ensure_da_fees_drained(&self) -> Result<(), TokenError<Wei>> {
        let balance = read_da_fees_pot(self.0.eth_accounts());
        if balance.is_zero() {
            Ok(())
        } else {
            Err(TokenError::NotDrained {
                holder: AccountRef::Evm(EvmHolder::DaFees),
                balance,
            })
        }
    }
}

/// Add `amount` to the DA-fee pot.
///
/// Module-private, like the account writers it sits beside: moving
/// value on the pot carries the same authority as a balance write, so
/// the ledger below is the only thing that can name it.
fn add_to_da_fees_pot(
    eth_accounts: &mut impl KeySpace,
    amount: Wei,
) -> Result<(), EvmDbError> {
    let current = read_da_fees_pot(eth_accounts);
    let new = current
        .checked_add(amount)
        .map_err(|_| EvmDbError::BalanceOverflow { current, amount })?;
    Ok(store_da_fees_pot(eth_accounts, new)?)
}

/// Take `amount` off the DA-fee pot.
fn sub_from_da_fees_pot(
    eth_accounts: &mut impl KeySpace,
    amount: Wei,
) -> Result<(), EvmDbError> {
    let current = read_da_fees_pot(eth_accounts);
    let new = current
        .checked_sub(amount)
        .map_err(|_| EvmDbError::BalanceUnderflow { current, amount })?;
    Ok(store_da_fees_pot(eth_accounts, new)?)
}

/// Writes `value` as the DA-fee pot, in the layout that [`read_da_fees_pot`]
/// reads, or removes the key when `value` is zero: see [`DA_FEES_POT`] for
/// why the drained pot leaves no trace.
fn store_da_fees_pot(
    eth_accounts: &mut impl KeySpace,
    value: Wei,
) -> Result<(), KeySpaceError> {
    if value.is_zero() {
        eth_accounts.delete(&DA_FEES_POT);
        return Ok(());
    }
    eth_accounts.store_u256_le(&DA_FEES_POT, value.as_u256_ref())
}

/// Report a storage failure in the token module's terms. The two balance
/// bounds have a name there; nothing else does.
fn as_token_error(holder: &EvmHolder, err: EvmDbError) -> TokenError<Wei> {
    match err {
        EvmDbError::BalanceUnderflow { current, amount } => TokenError::BalanceTooLow {
            holder: AccountRef::Evm(*holder),
            balance: current,
            amount,
        },
        EvmDbError::BalanceOverflow { current, amount } => TokenError::BalanceOverflow {
            holder: AccountRef::Evm(*holder),
            balance: current,
            amount,
        },
        other => TokenError::Backend(other.to_string()),
    }
}

impl<Host> EvmLedger for BlockScope<'_, '_, Host>
where
    Host: KeySpaceLoader,
{
    fn credit(&mut self, holder: &EvmHolder, amount: Wei) -> Result<(), TokenError<Wei>> {
        match holder {
            EvmHolder::Account(address) => {
                let mut account = StorageAccount::from_address(&h160_to_alloy(address))
                    .map_err(|e| as_token_error(holder, e.into()))?;
                // Sanctioned account-balance write: this is where the seal
                // sends every credit on this ledger.
                #[allow(clippy::disallowed_methods)]
                account
                    .add_balance(self.0.eth_accounts_mut(), amount)
                    .map_err(|e| as_token_error(holder, e))
            }
            EvmHolder::DaFees => add_to_da_fees_pot(self.0.eth_accounts_mut(), amount)
                .map_err(|e| as_token_error(holder, e)),
        }
    }

    fn debit(&mut self, holder: &EvmHolder, amount: Wei) -> Result<(), TokenError<Wei>> {
        match holder {
            EvmHolder::Account(address) => {
                let mut account = StorageAccount::from_address(&h160_to_alloy(address))
                    .map_err(|e| as_token_error(holder, e.into()))?;
                // Sanctioned account-balance write, as for `credit`.
                #[allow(clippy::disallowed_methods)]
                account
                    .sub_balance(self.0.eth_accounts_mut(), amount)
                    .map_err(|e| as_token_error(holder, e))
            }
            EvmHolder::DaFees => sub_from_da_fees_pot(self.0.eth_accounts_mut(), amount)
                .map_err(|e| as_token_error(holder, e)),
        }
    }

    fn record_mint(
        &mut self,
        source: &Source,
        _amount: Wei,
    ) -> Result<(), TokenError<Wei>> {
        match source {
            Source::L1Deposit => Err(TokenError::Backend(format!(
                "{source:?} is not minted in the block's scope"
            ))),
        }
    }

    fn record_burn(&mut self, sink: &Sink, amount: Wei) -> Result<(), TokenError<Wei>> {
        match sink {
            Sink::UnclaimedDaFee => {
                // Sanctioned write of the burned-fees record: the burns made
                // through Token are recorded here.
                #[allow(clippy::disallowed_methods)]
                update_burned_fees(self.0.evm_world_state_mut(), amount)
                    .map_err(|e| TokenError::Backend(e.to_string()))
            }
            Sink::FailedDeposit | Sink::StorageFees | Sink::BlockFees => {
                Err(TokenError::Backend(format!(
                    "{sink:?} is not recorded in the block's scope"
                )))
            }
        }
    }
}

#[cfg(test)]
mod tests {
    #![allow(clippy::disallowed_methods)]

    use primitive_types::{H160, U256 as LegacyU256};
    use revm::primitives::U256;
    use tezos_evm_runtime::runtime::MockKernelHost;
    use tezos_evm_runtime::runtime_keyspaces::{MockRuntimeKeyspaces, TMP_PATH};
    use tezos_smart_rollup_host::storage::StorageV1;
    use tezosx_token::{Giver, Receiver, Token};

    use super::*;
    use crate::storage::fees::{read_burned_fees, read_da_fees_pot};
    use crate::storage::world_state_handler::AccountInfo;

    fn holder(byte: u8) -> EvmHolder {
        EvmHolder::Account(H160::from([byte; 20]))
    }

    fn amount(wei: u64) -> Wei {
        Wei::from_u256(LegacyU256::from(wei))
    }

    /// Runs `body` on the ledger over a safe copy of `live`, then promotes
    /// the copy.
    fn in_block<T>(
        live: &mut MockRuntimeKeyspaces<'_>,
        body: impl FnOnce(&mut BlockScope<'_, '_, MockKernelHost>) -> T,
    ) -> T {
        BlockScope::run(live, Opening::Start, |scope| {
            Ok::<_, SafeCopyError>(Close::Commit(body(scope)))
        })
        .unwrap()
    }

    fn fund<Host: KeySpaceLoader>(
        rk: &mut RuntimeKeyspaces<'_, Host>,
        holder: &EvmHolder,
        balance: u64,
    ) {
        let EvmHolder::Account(address) = holder else {
            panic!("only accounts are funded through the account map")
        };
        let mut account = StorageAccount::from_address(&h160_to_alloy(address)).unwrap();
        account
            .set_info_without_code(
                rk.eth_accounts_mut(),
                AccountInfo {
                    balance: U256::from(balance),
                    ..AccountInfo::default()
                },
            )
            .unwrap();
    }

    fn balance_of<Host: KeySpaceLoader>(
        rk: &mut RuntimeKeyspaces<'_, Host>,
        holder: &EvmHolder,
    ) -> U256 {
        let EvmHolder::Account(address) = holder else {
            panic!("the pot is read with `read_da_fees_pot`")
        };
        StorageAccount::from_address(&h160_to_alloy(address))
            .unwrap()
            .info(rk.eth_accounts_mut())
            .unwrap()
            .balance
    }

    #[test]
    fn a_transfer_between_accounts_moves_the_balances() {
        let mut host = MockKernelHost::default();
        let mut rk = MockRuntimeKeyspaces::init(&mut host).unwrap();
        let alice = holder(1);
        let bob = holder(2);
        fund(&mut rk, &alice, 100);

        in_block(&mut rk, |scope| {
            Token::transfer_wei(
                scope,
                Giver::Holder(alice),
                Receiver::Holder(bob),
                amount(30),
            )
            .unwrap()
        });

        assert_eq!(balance_of(&mut rk, &alice), U256::from(70));
        assert_eq!(balance_of(&mut rk, &bob), U256::from(30));
    }

    #[test]
    fn the_l1_deposit_is_minted_in_no_block_scope() {
        let mut host = MockKernelHost::default();
        let mut rk = MockRuntimeKeyspaces::init(&mut host).unwrap();
        let alice = holder(1);

        let result = in_block(&mut rk, |scope| {
            Token::transfer_wei(
                scope,
                Giver::Mint(Source::L1Deposit),
                Receiver::Holder(alice),
                amount(30),
            )
        });

        assert!(result.is_err());
        assert_eq!(balance_of(&mut rk, &alice), U256::ZERO);
    }

    #[test]
    fn a_failed_deposit_is_burned_in_no_block_scope() {
        let mut host = MockKernelHost::default();
        let mut rk = MockRuntimeKeyspaces::init(&mut host).unwrap();
        let alice = holder(1);
        fund(&mut rk, &alice, 100);

        let result = in_block(&mut rk, |scope| {
            Token::transfer_wei(
                scope,
                Giver::Holder(alice),
                Receiver::Burn(Sink::FailedDeposit),
                amount(30),
            )
        });

        assert!(result.is_err());
    }

    #[test]
    fn michelson_block_fees_are_burned_in_no_block_scope() {
        let mut host = MockKernelHost::default();
        let mut rk = MockRuntimeKeyspaces::init(&mut host).unwrap();
        let alice = holder(1);
        fund(&mut rk, &alice, 100);

        let result = in_block(&mut rk, |scope| {
            Token::transfer_wei(
                scope,
                Giver::Holder(alice),
                Receiver::Burn(Sink::BlockFees),
                amount(30),
            )
        });

        assert!(result.is_err());
    }

    #[test]
    fn transfer_fills_pot_from_payer() {
        let mut host = MockKernelHost::default();
        let mut rk = MockRuntimeKeyspaces::init(&mut host).unwrap();
        let alice = holder(1);
        fund(&mut rk, &alice, 100);

        in_block(&mut rk, |scope| {
            Token::transfer_wei(
                scope,
                Giver::Holder(alice),
                Receiver::Holder(EvmHolder::DaFees),
                amount(40),
            )
            .unwrap()
        });

        assert_eq!(balance_of(&mut rk, &alice), U256::from(60));
        assert_eq!(read_da_fees_pot(rk.eth_accounts()), amount(40));
    }

    #[test]
    fn a_drained_pot_passes_the_drain_check() {
        let mut host = MockKernelHost::default();
        let mut rk = MockRuntimeKeyspaces::init(&mut host).unwrap();
        let alice = holder(1);
        let bob = holder(2);
        fund(&mut rk, &alice, 100);

        let drained = in_block(&mut rk, |scope| {
            Token::transfer_wei(
                scope,
                Giver::Holder(alice),
                Receiver::Holder(EvmHolder::DaFees),
                amount(40),
            )
            .unwrap();
            Token::transfer_wei(
                scope,
                Giver::Holder(EvmHolder::DaFees),
                Receiver::Holder(bob),
                amount(40),
            )
            .unwrap();
            scope.ensure_da_fees_drained()
        });

        assert_eq!(drained, Ok(()));
    }

    #[test]
    fn a_pot_left_with_a_residue_fails_the_drain_check() {
        let mut host = MockKernelHost::default();
        let mut rk = MockRuntimeKeyspaces::init(&mut host).unwrap();
        let alice = holder(1);
        let bob = holder(2);
        fund(&mut rk, &alice, 100);

        let drained = in_block(&mut rk, |scope| {
            Token::transfer_wei(
                scope,
                Giver::Holder(alice),
                Receiver::Holder(EvmHolder::DaFees),
                amount(40),
            )
            .unwrap();
            Token::transfer_wei(
                scope,
                Giver::Holder(EvmHolder::DaFees),
                Receiver::Holder(bob),
                amount(39),
            )
            .unwrap();
            scope.ensure_da_fees_drained()
        });

        assert_eq!(
            drained,
            Err(TokenError::NotDrained {
                holder: AccountRef::Evm(EvmHolder::DaFees),
                balance: amount(1),
            })
        );
    }

    #[test]
    fn burn_drain_reaches_the_counter() {
        let mut host = MockKernelHost::default();
        let mut rk = MockRuntimeKeyspaces::init(&mut host).unwrap();
        let alice = holder(1);
        fund(&mut rk, &alice, 100);

        in_block(&mut rk, |scope| {
            Token::transfer_wei(
                scope,
                Giver::Holder(alice),
                Receiver::Holder(EvmHolder::DaFees),
                amount(40),
            )
            .unwrap();
            Token::transfer_wei(
                scope,
                Giver::Holder(EvmHolder::DaFees),
                Receiver::Burn(Sink::UnclaimedDaFee),
                amount(40),
            )
            .unwrap();
        });

        assert_eq!(read_da_fees_pot(rk.eth_accounts()), Wei::ZERO);
        assert_eq!(read_burned_fees(rk.evm_world_state()), amount(40));
        assert_eq!(balance_of(&mut rk, &alice), U256::from(60));
    }

    #[test]
    fn revert_restores_pot_and_payer() {
        let mut host = MockKernelHost::default();
        let mut rk = MockRuntimeKeyspaces::init(&mut host).unwrap();
        let alice = holder(1);
        fund(&mut rk, &alice, 100);

        BlockScope::run(&mut rk, Opening::Start, |scope| {
            Token::transfer_wei(
                scope,
                Giver::Holder(alice),
                Receiver::Holder(EvmHolder::DaFees),
                amount(40),
            )
            .unwrap();
            assert_eq!(read_da_fees_pot(scope.rk().eth_accounts()), amount(40));
            Ok::<_, SafeCopyError>(Close::Revert(()))
        })
        .unwrap();

        assert_eq!(read_da_fees_pot(rk.eth_accounts()), Wei::ZERO);
        assert_eq!(balance_of(&mut rk, &alice), U256::from(100));
    }

    #[test]
    fn short_payer_reports_balance_too_low() {
        let mut host = MockKernelHost::default();
        let mut rk = MockRuntimeKeyspaces::init(&mut host).unwrap();
        let alice = holder(1);
        fund(&mut rk, &alice, 10);

        let error = in_block(&mut rk, |scope| {
            Token::transfer_wei(
                scope,
                Giver::Holder(alice),
                Receiver::Holder(EvmHolder::DaFees),
                amount(11),
            )
            .unwrap_err()
        });

        assert_eq!(
            error,
            TokenError::BalanceTooLow {
                holder: AccountRef::Evm(alice),
                balance: amount(10),
                amount: amount(11),
            }
        );
        assert_eq!(read_da_fees_pot(rk.eth_accounts()), Wei::ZERO);
    }

    #[test]
    fn an_empty_pot_cannot_pay_the_sequencer() {
        let mut host = MockKernelHost::default();
        let mut rk = MockRuntimeKeyspaces::init(&mut host).unwrap();
        let sequencer = holder(9);

        let error = in_block(&mut rk, |scope| {
            Token::transfer_wei(
                scope,
                Giver::Holder(EvmHolder::DaFees),
                Receiver::Holder(sequencer),
                amount(1),
            )
            .unwrap_err()
        });

        assert_eq!(
            error,
            TokenError::BalanceTooLow {
                holder: AccountRef::Evm(EvmHolder::DaFees),
                balance: amount(0),
                amount: amount(1),
            }
        );
        assert_eq!(balance_of(&mut rk, &sequencer), U256::ZERO);
    }

    #[test]
    fn the_pot_fills_and_drains() {
        let mut host = MockKernelHost::default();
        let mut rk = MockRuntimeKeyspaces::init(&mut host).unwrap();
        let eth_accounts = rk.eth_accounts_mut();

        add_to_da_fees_pot(eth_accounts, amount(7)).unwrap();
        add_to_da_fees_pot(eth_accounts, amount(5)).unwrap();
        assert_eq!(read_da_fees_pot(eth_accounts), amount(12));

        sub_from_da_fees_pot(eth_accounts, amount(12)).unwrap();
        assert_eq!(read_da_fees_pot(eth_accounts), Wei::ZERO);
    }

    #[test]
    fn a_full_drain_removes_the_key() {
        let mut host = MockKernelHost::default();
        let mut rk = MockRuntimeKeyspaces::init(&mut host).unwrap();
        let eth_accounts = rk.eth_accounts_mut();

        add_to_da_fees_pot(eth_accounts, amount(9)).unwrap();
        assert!(eth_accounts.get(&DA_FEES_POT).is_some());

        sub_from_da_fees_pot(eth_accounts, amount(4)).unwrap();
        assert!(
            eth_accounts.get(&DA_FEES_POT).is_some(),
            "a partial drain leaves the remainder"
        );

        sub_from_da_fees_pot(eth_accounts, amount(5)).unwrap();
        // Nothing left behind: the keyspace hash, which feeds
        // `state_root`, is the same as if the pot had never been used.
        assert!(eth_accounts.get(&DA_FEES_POT).is_none());
    }

    #[test]
    fn the_pot_refuses_to_overflow() {
        let mut host = MockKernelHost::default();
        let mut rk = MockRuntimeKeyspaces::init(&mut host).unwrap();
        let eth_accounts = rk.eth_accounts_mut();

        add_to_da_fees_pot(eth_accounts, Wei::from_u256(LegacyU256::MAX)).unwrap();
        assert!(matches!(
            add_to_da_fees_pot(eth_accounts, amount(1)),
            Err(EvmDbError::BalanceOverflow { .. })
        ));
        assert_eq!(
            read_da_fees_pot(eth_accounts),
            Wei::from_u256(LegacyU256::MAX)
        );
    }

    #[test]
    fn pot_refuses_overdraw() {
        let mut host = MockKernelHost::default();
        let mut rk = MockRuntimeKeyspaces::init(&mut host).unwrap();
        let eth_accounts = rk.eth_accounts_mut();

        add_to_da_fees_pot(eth_accounts, amount(3)).unwrap();
        assert!(matches!(
            sub_from_da_fees_pot(eth_accounts, amount(4)),
            Err(EvmDbError::BalanceUnderflow { .. })
        ));
        assert_eq!(read_da_fees_pot(eth_accounts), amount(3));
    }

    /// Funds `holder` in a block's safe copy of `live`, closed with `close`.
    fn fund_in_block(
        live: &mut MockRuntimeKeyspaces<'_>,
        opening: Opening,
        holder: &EvmHolder,
        close: fn(()) -> Close<()>,
    ) -> Result<(), SafeCopyError> {
        BlockScope::run(live, opening, |scope| {
            fund(scope.rk_mut(), holder, 100);
            Ok(close(()))
        })
    }

    #[test]
    fn a_committed_block_reaches_the_live_keyspaces() {
        let mut host = MockKernelHost::default();
        let mut live = MockRuntimeKeyspaces::init(&mut host).unwrap();
        let alice = holder(1);

        fund_in_block(&mut live, Opening::Start, &alice, Close::Commit).unwrap();

        assert_eq!(balance_of(&mut live, &alice), U256::from(100));
        assert!(matches!(live.resume_safe(), Err(SafeCopyError::NoCopy)));
        drop(live);
        assert!(host.store_has(&TMP_PATH).unwrap().is_none());
    }

    #[test]
    fn a_suspended_block_is_resumed_and_left_out_of_the_live_keyspaces() {
        let mut host = MockKernelHost::default();
        let mut live = MockRuntimeKeyspaces::init(&mut host).unwrap();
        let alice = holder(1);

        fund_in_block(&mut live, Opening::Start, &alice, Close::Suspend).unwrap();
        assert_eq!(balance_of(&mut live, &alice), U256::ZERO);

        let resumed = BlockScope::run(
            &mut live,
            Opening::Resume,
            |scope| -> Result<_, SafeCopyError> {
                Ok(Close::Revert(balance_of(scope.rk_mut(), &alice)))
            },
        )
        .unwrap();
        assert_eq!(resumed, U256::from(100));
    }

    #[test]
    fn a_reverted_block_leaves_no_copy_to_resume() {
        let mut host = MockKernelHost::default();
        let mut live = MockRuntimeKeyspaces::init(&mut host).unwrap();
        let alice = holder(1);

        fund_in_block(&mut live, Opening::Start, &alice, Close::Revert).unwrap();

        assert_eq!(balance_of(&mut live, &alice), U256::ZERO);
        assert_eq!(
            fund_in_block(&mut live, Opening::Resume, &alice, Close::Revert),
            Err(SafeCopyError::NoCopy)
        );
    }

    #[test]
    fn a_failed_block_is_reverted() {
        let mut host = MockKernelHost::default();
        let mut live = MockRuntimeKeyspaces::init(&mut host).unwrap();
        let alice = holder(1);

        let result = BlockScope::run(&mut live, Opening::Start, |scope| {
            fund(scope.rk_mut(), &alice, 100);
            Err::<Close<()>, _>(SafeCopyError::NotACopy)
        });

        assert_eq!(result, Err(SafeCopyError::NotACopy));
        assert_eq!(balance_of(&mut live, &alice), U256::ZERO);
        assert!(matches!(live.resume_safe(), Err(SafeCopyError::NoCopy)));
        drop(live);
        assert!(host.store_has(&TMP_PATH).unwrap().is_none());
    }
}
