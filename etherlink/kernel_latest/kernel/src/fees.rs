// SPDX-FileCopyrightText: 2024 TriliTech <contact@trili.tech>
// SPDX-FileCopyrightText: 2025-2026 Functori <contact@functori.com>
// SPDX-FileCopyrightText: 2025 Nomadic Labs <contact@nomadic-labs.com>
//
// SPDX-License-Identifier: MIT

//! Adjustments & calculation of fees, over-and-above the execution gas fee.
//!
//! Users submit transactions which contain three values related to fees:
//! - `gas_limit`
//! - `max_fee_per_gas`
//! - `max_priority_fee_per_gas`
//!
//! We ignore `tx.max_priority_fee_per_gas` completely. For every transaction, we act as if the
//! user set `tx.max_priority_fee_per_gas = 0`. We therefore only care about `tx.gas_limit` and
//! `tx.max_fee_per_gas`.
//!
//! Additionally, we charge a _data-availability_ fee, for each tx posted through L1.

use crate::error::Error;
use crate::simulation::SimulationOutcome;
use crate::transaction::TransactionContent;

use primitive_types::{H160, H256, U256};
use revm_etherlink::{
    storage::block_scope::BlockScope, storage::fees::update_burned_fees, EvmKernelError,
};
use tezos_ethereum::access_list::AccessListItem;
use tezos_ethereum::block::BlockFees;
use tezos_ethereum::tx_common::EthereumTransactionCommon;
use tezos_smart_rollup_host::storage::StorageV1;
use tezos_smart_rollup_keyspace::KeySpaceLoader;
use tezosx_token::{EvmHolder, Giver, Receiver, Sink, Token};
use tezosx_types::{wei_to_evm_gas, Wei, ONE_MUTEZ_WEI};

use std::mem::size_of;

// /!\
//     If you update these constants, you need to update the evm-node as well.
//     The node uses the constants to compute the DA fees without calling the
//     kernel, therefore they need to be synchronised.
//
//     If you happen to change the constants, it is recommended to write them
//     to the storage instead. If they're written in the storage, we don't need
//     need to default to a duplicated constant.
// /!\

/// Minimum base fee per gas, set to 1 Gwei.
pub const MINIMUM_BASE_FEE_PER_GAS: u64 = 10_u64.pow(9);

/// Conversion factor from Michelson gas to EVM gas as evaluated by macro-benchmarks.
pub const DEFAULT_MICHELSON_TO_EVM_GAS_MULTIPLIER: u64 = 45;

// We assume a tx (with empty data) consumes roughly 150 bytes in the inbox.
//
// This is a slight underestimate (when external message framing is included), but this is
// compensated by charging double the expected L1 gas fee for each byte.
const ASSUMED_TX_ENCODED_SIZE: usize = 150;

// 4 mutez per byte.
//
// The fee for injection on L1 is composed of the following
// (at default minimal nanotez per gas / default minimal fee):
// - base cost for 'add smart rollup message': 259 mutez
// - cost per new message (tx chunk): 5 mutez
// - cost per additional byte: 1 mutez
//
// To avoid a more complex calculation, simplify by assuming double the
// default cost per byte, to cover the static fees.
//
// Since multiple messages are grouped up into a single operation of
// 'add smart rollup messages', together they will cover the larger base
// fee for this operation.
pub(crate) const DA_FEE_PER_BYTE: u64 = 4 * ONE_MUTEZ_WEI;

/// Instructions for 'balancing the books'.
#[derive(Debug)]
pub struct FeeUpdates {
    /// Gas price the receipt reports. Presentation only.
    pub overall_gas_price: U256,
    /// Gas amount the receipt reports: everything the caller paid,
    /// expressed at [`Self::overall_gas_price`] and rounded up.
    /// Presentation only.
    pub overall_gas_used: U256,
    /// Execution fee revm already debited from the caller: the gas it
    /// used, at the block's base fee. Recorded as burned.
    pub execution_gas_fees: Wei,
    /// The DA fee, sitting in `DaFees` from the pre-charge that opened
    /// this transaction, for the settlement to pay to the sequencer pool
    /// or burn. Zero for the transactions that pay none.
    pub da_fee: Wei,
}

impl TransactionContent {
    /// The data-availability fee this transaction pays: what the
    /// pre-charge moves into `DaFees` and what the settlement takes back
    /// out. One derivation for both ends, so the two amounts cannot
    /// disagree.
    ///
    /// Zero for the transactions that pay none — deposits are
    /// inbox-triggered, and a delayed transaction's inclusion was paid
    /// for on L1.
    pub fn da_fee(&self, block_fees: &BlockFees) -> Wei {
        match self {
            Self::Ethereum(tx) => da_fee(
                block_fees.da_fee_per_byte(),
                &tx.data,
                &tx.access_list,
                tx.authorization_list.as_deref().unwrap_or_default().len(),
            ),
            Self::Deposit(_)
            | Self::FaDeposit(_)
            | Self::EthereumDelayed(_)
            | Self::TezosDelayed(_) => Wei::ZERO,
        }
    }

    /// Returns fee updates of the transaction.
    ///
    /// *NB* this is not the gas price used _for execution_, but rather the gas price that
    /// should be reported in the transaction receipt.
    ///
    /// # Prerequisites
    /// The user must have already paid for 'execution gas fees'.
    pub fn fee_updates(
        &self,
        block_fees: &BlockFees,
        execution_gas_used: U256,
    ) -> Result<FeeUpdates, Error> {
        match self {
            Self::Deposit(_) | Self::FaDeposit(_) => {
                Ok(FeeUpdates::for_deposit(execution_gas_used))
            }
            Self::Ethereum(_) | Self::EthereumDelayed(_) | Self::TezosDelayed(_) => {
                FeeUpdates::of_gas_and_da_fee(
                    block_fees,
                    execution_gas_used,
                    self.da_fee(block_fees),
                )
            }
        }
    }
}

impl FeeUpdates {
    fn for_deposit(gas_used: U256) -> Self {
        Self {
            overall_gas_used: gas_used,
            overall_gas_price: U256::zero(),
            execution_gas_fees: Wei::ZERO,
            da_fee: Wei::ZERO,
        }
    }

    fn of_gas_and_da_fee(
        block_fees: &BlockFees,
        execution_gas_used: U256,
        da_fee: Wei,
    ) -> Result<Self, Error> {
        let gas_price = block_fees.base_fee_per_gas();
        // A gas times a base fee cannot saturate: both fit in a u64.
        let execution_gas_fees =
            Wei::from_u256(execution_gas_used.saturating_mul(gas_price));

        // What the receipt reports: everything the caller paid, expressed
        // as an amount of gas at the block's price. Rounded up, so it
        // sits slightly above the sum of the two real terms; that
        // difference is presentation and is charged to nobody.
        let total_fees = da_fee.checked_add(execution_gas_fees).map_err(|_| {
            Error::Overflow("the DA and execution fees overflow U256".to_string())
        })?;
        let gas_used = U256::from(u64::from(
            wei_to_evm_gas(total_fees, gas_price).map_err(EvmKernelError::from)?,
        ));

        Ok(Self {
            overall_gas_price: gas_price,
            overall_gas_used: gas_used,
            execution_gas_fees,
            da_fee,
        })
    }

    pub fn modify_outcome(&self, outcome: &mut SimulationOutcome) {
        outcome.gas_used = self.overall_gas_used.as_u64();
    }

    pub fn apply<Host>(
        &self,
        scope: &mut BlockScope<'_, '_, Host>,
        sequencer_pool_address: Option<H160>,
    ) -> Result<(), anyhow::Error>
    where
        Host: StorageV1 + KeySpaceLoader,
    {
        tezos_evm_logging::log!(tezos_evm_logging::Level::Debug, "Applying {self:?}");

        // revm debited the caller for execution and its commit funnel
        // wrote that debit out, so there is no balance left for this to
        // move: recording the term on the burned total is a metric, not a
        // transfer, which is why it does not go through Token.
        #[allow(clippy::disallowed_methods)]
        update_burned_fees(
            scope.rk_mut().evm_world_state_mut(),
            self.execution_gas_fees,
        )?;

        // The pool if there is one, the burn sink otherwise.
        let receiver = match sequencer_pool_address {
            Some(sequencer) => Receiver::Holder(EvmHolder::Account(sequencer)),
            None => Receiver::Burn(Sink::UnclaimedDaFee),
        };
        let da_fee = self.da_fee;
        Token::transfer_wei(scope, Giver::Holder(EvmHolder::DaFees), receiver, da_fee)
            .map_err(|e| {
                anyhow::anyhow!(
                    "Failed to pay the DA fee of {da_fee} to {receiver:?}: {e}"
                )
            })?;
        scope
            .ensure_da_fees_drained()
            .map_err(|e| anyhow::anyhow!("DA fee settlement left the container: {e}"))?;
        Ok(())
    }
}

/// Adjust a simulation outcome, to take non-execution fees into account.
///
/// This is done by adjusting `gas_used` upwards.
pub fn simulation_add_gas_for_fees(
    mut outcome: SimulationOutcome,
    block_fees: &BlockFees,
    tx_data: &[u8],
) -> Result<SimulationOutcome, EvmKernelError> {
    // Simulation does not have an access list or authorization list
    let gas_for_fees = gas_for_fees(
        block_fees.da_fee_per_byte(),
        // We select minimum base fee per gas, to ensure that the user has sufficient gas
        // even if the base_fee_per_gas falls by the time they submit their tx.
        block_fees.minimum_base_fee_per_gas(),
        tx_data,
        &[],
        0,
    )?;

    outcome.gas_used = outcome.gas_used.saturating_add(gas_for_fees);
    Ok(outcome)
}

/// Returns the gas limit for executing this transaction.
///
/// This is strictly lower than the gas limit set by the user, as additional gas is required
/// in order to pay for the *data availability fee*.
///
/// The user pre-pays this (in addition to the data availability fee) prior to execution.
/// If execution does not use all of the execution gas limit, they will be partially refunded.
/// `da_fee` is the transaction's DA fee (see `TransactionContent::da_fee`): a
/// zero one, as for a transaction sent through the delayed inbox, reserves no gas.
pub fn tx_execution_gas_limit(
    tx: &EthereumTransactionCommon,
    fees: &BlockFees,
    da_fee: Wei,
) -> Result<u64, EvmKernelError> {
    if da_fee.is_zero() {
        return Ok(tx.gas_limit_with_fees());
    }

    let gas_for_fees = u64::from(
        wei_to_evm_gas(da_fee, fees.minimum_base_fee_per_gas())
            .map_err(EvmKernelError::from)?,
    );

    let gas_limit = tx.gas_limit_with_fees();
    gas_limit
        .checked_sub(gas_for_fees)
        .ok_or(EvmKernelError::GasToFeesUnderflow {
            gas_limit,
            gas_for_fees,
        })
}

/// Calculate gas for fees
pub(crate) fn gas_for_fees(
    da_fee_per_byte: U256,
    gas_price: U256,
    tx_data: &[u8],
    tx_access_list: &[AccessListItem],
    authorization_list_len: usize,
) -> Result<u64, EvmKernelError> {
    let fees = da_fee(
        da_fee_per_byte,
        tx_data,
        tx_access_list,
        authorization_list_len,
    );

    wei_to_evm_gas(fees, gas_price)
        .map(u64::from)
        .map_err(EvmKernelError::from)
}

// Size of a single EIP-7702 authorization entry:
// chain_id (U256=32) + address (H160=20) + nonce (u64=8)
// + y_parity (u8=1) + r (U256=32) + s (U256=32) = 125 bytes
const AUTHORIZATION_ENTRY_SIZE: usize = size_of::<U256>()
    + size_of::<H160>()
    + size_of::<u64>()
    + size_of::<u8>()
    + 2 * size_of::<U256>();

/// Data availability fee for a transaction with given data size.
pub(crate) fn da_fee(
    da_fee_per_byte: U256,
    tx_data: &[u8],
    access_list: &[AccessListItem],
    authorization_list_len: usize,
) -> Wei {
    let access_data_size: usize = access_list
        .iter()
        .map(|ali| size_of::<H160>() + size_of::<H256>() * ali.storage_keys.len())
        .sum();

    let authorization_data_size = authorization_list_len * AUTHORIZATION_ENTRY_SIZE;

    let size = U256::from(tx_data.len())
        .saturating_add(ASSUMED_TX_ENCODED_SIZE.into())
        .saturating_add(access_data_size.into())
        .saturating_add(authorization_data_size.into());
    Wei::from_u256(size.saturating_mul(da_fee_per_byte))
}

#[cfg(test)]
mod tests {
    #![allow(clippy::disallowed_methods)]
    use super::*;
    use crate::apply::tests::in_block;
    use crate::transaction::TransactionContent;
    use alloy_primitives::Bytes;
    use primitive_types::{H160, U256};
    use revm::context::result::{ExecutionResult, Output, ResultGas};
    use revm_etherlink::helpers::legacy::{alloy_to_u256, h160_to_alloy, u256_to_alloy};
    use revm_etherlink::storage::fees::{read_burned_fees, read_da_fees_pot};
    use revm_etherlink::storage::world_state_handler::StorageAccount;
    use revm_etherlink::ExecutionOutcome;
    use tezos_evm_runtime::runtime::MockKernelHost;
    use tezos_evm_runtime::runtime_keyspaces::RuntimeKeyspaces;
    use tezos_smart_rollup_keyspace::KeySpace;

    use proptest::prelude::*;

    proptest! {
        #[test]
        fn fee_updates_consistent(
            da_fee in any::<u64>().prop_map(U256::from),
            data in any::<Vec<u8>>(),
            execution_gas_used in (1_u64..).prop_map(U256::from),
            [min_fee_per_gas, base_fee_per_gas, max_fee_per_gas] in [1_u64.., 1_u64.., 1_u64..]
                .prop_map(|mut prices| {prices.sort(); prices} )
                .prop_map(|[a, b, c]| [a.into(), b.into(), c.into()]),
        ) {
            // Arrange
            let data_size = data.len();
            let tx = mock_tx(max_fee_per_gas, data);
            let block_fees = BlockFees::new(min_fee_per_gas, base_fee_per_gas, da_fee);

            // Act
            let content = TransactionContent::Ethereum(tx);
            let updates = content.fee_updates(&block_fees, execution_gas_used).unwrap();

            // Assert
            let expected_execution_gas_fees = base_fee_per_gas * execution_gas_used;
            let expected_da_fee = da_fee * (data_size + ASSUMED_TX_ENCODED_SIZE);

            assert_eq!(updates.overall_gas_price, base_fee_per_gas, "gas price should be 'base fee per gas'");
            assert_eq!(updates.execution_gas_fees.as_u256(), expected_execution_gas_fees, "inconsistent execution fee");
            assert_eq!(updates.da_fee.as_u256(), expected_da_fee, "inconsistent DA fee");
            // The receipt reports the two real terms as an amount of gas
            // at the block's price, rounded up. Presentation: the
            // rounding is charged to nobody and recorded nowhere.
            let paid = expected_da_fee + expected_execution_gas_fees;
            assert_eq!(
                updates.overall_gas_used,
                (paid + base_fee_per_gas - 1) / base_fee_per_gas,
                "inconsistent reported gas"
            );
        }
    }

    #[test]
    fn simulation_covers_extra_fees() {
        let tx_data = &[0, 1, 2];

        let fee = ((tx_data.len() + ASSUMED_TX_ENCODED_SIZE) as u64) * DA_FEE_PER_BYTE;

        expect_extra_gas(fee / 4, 4, DA_FEE_PER_BYTE, tx_data);
        expect_extra_gas(fee / 5, 5, DA_FEE_PER_BYTE, tx_data);
        expect_extra_gas(fee / 6, 6, DA_FEE_PER_BYTE, tx_data);
        // expect extra gas to cover rounding
        expect_extra_gas(fee / 7 + 1, 7, DA_FEE_PER_BYTE, tx_data);
    }

    #[test]
    fn no_pool_burns_the_da_fee() {
        // Arrange
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();

        let address = address_from_str("af1276cbb260bb13deddb4209ae99ae6e497f446");
        let balance = U256::from(1000);
        set_balance(rk.eth_accounts_mut(), address, balance);

        let execution_gas_fees = balance / 3;
        let da_fee = balance / 4;

        let fee_updates = FeeUpdates {
            overall_gas_used: U256::zero(),
            overall_gas_price: U256::zero(),
            execution_gas_fees: Wei::from_u256(execution_gas_fees),
            da_fee: Wei::from_u256(da_fee),
        };

        // Act
        pre_charge_da_fee(&mut rk, address, Wei::from_u256(da_fee));
        let result = in_block(&mut rk, |scope| fee_updates.apply(scope, None));

        // Assert
        assert!(result.is_ok());
        assert_eq!(
            balance - da_fee,
            get_balance(rk.eth_accounts_mut(), address)
        );
        // The pot is credited at the pre-charge and drained here, both
        // with the same amount: the settlement leaves it empty.
        assert_eq!(read_da_fees_pot(rk.eth_accounts()), Wei::ZERO);

        // No sequencer pool, so the DA fee is burned alongside the
        // execution fee.
        let burned = read_burned_fees(rk.evm_world_state()).as_u256();
        assert_eq!(execution_gas_fees + da_fee, burned);
    }

    #[test]
    fn settlement_pays_the_da_fee_to_the_sequencer_pool() {
        // Arrange
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let sequencer_address =
            address_from_str("0123456789ABCDEF0123456789ABCDEF01234567");

        let address = address_from_str("af1276cbb260bb13deddb4209ae99ae6e497f446");
        let balance = U256::from(1000);
        set_balance(rk.eth_accounts_mut(), address, balance);

        let sequencer_balance = U256::from(500);
        set_balance(rk.eth_accounts_mut(), sequencer_address, sequencer_balance);

        let execution_gas_fees = balance / 3;
        let da_fee = balance / 4;

        let fee_updates = FeeUpdates {
            overall_gas_used: U256::zero(),
            overall_gas_price: U256::zero(),
            execution_gas_fees: Wei::from_u256(execution_gas_fees),
            da_fee: Wei::from_u256(da_fee),
        };

        // Act
        pre_charge_da_fee(&mut rk, address, Wei::from_u256(da_fee));
        let result = in_block(&mut rk, |scope| {
            fee_updates.apply(scope, Some(sequencer_address))
        });

        // Assert
        assert!(result.is_ok());
        assert_eq!(
            balance - da_fee,
            get_balance(rk.eth_accounts_mut(), address)
        );
        assert_eq!(read_da_fees_pot(rk.eth_accounts()), Wei::ZERO);

        // Only the execution fee is burned; the DA fee changed hands.
        let burned = read_burned_fees(rk.evm_world_state()).as_u256();
        assert_eq!(execution_gas_fees, burned);

        assert_eq!(
            sequencer_balance + da_fee,
            get_balance(rk.eth_accounts_mut(), sequencer_address)
        );
    }

    #[test]
    fn rounding_surplus_is_never_burned() {
        // Arrange: a DA fee that leaves a remainder against the base fee,
        // so the ceil-rounded receipt figure sits strictly above the two
        // real terms.
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();

        let base_fee_per_gas = U256::from(7);
        let block_fees = BlockFees::new(U256::one(), base_fee_per_gas, U256::from(3));
        let execution_gas_used = U256::from(11);

        let content =
            TransactionContent::Ethereum(mock_tx(U256::from(100), vec![1, 2, 3]));
        let fee_updates = content
            .fee_updates(&block_fees, execution_gas_used)
            .unwrap();

        let reported = fee_updates.overall_gas_price * fee_updates.overall_gas_used;
        let taken =
            fee_updates.execution_gas_fees.as_u256() + fee_updates.da_fee.as_u256();
        assert!(reported > taken, "this case must have a rounding surplus");

        let address = address_from_str("af1276cbb260bb13deddb4209ae99ae6e497f446");
        set_balance(
            rk.eth_accounts_mut(),
            address,
            fee_updates.da_fee.as_u256() * 2,
        );

        // Act
        pre_charge_da_fee(&mut rk, address, content.da_fee(&block_fees));
        in_block(&mut rk, |scope| fee_updates.apply(scope, None)).unwrap();

        // Assert: without a pool the DA fee is burned too, and nothing
        // beyond the two real terms is.
        let burned = read_burned_fees(rk.evm_world_state()).as_u256();
        assert_eq!(
            execution_gas_used * base_fee_per_gas + fee_updates.da_fee.as_u256(),
            burned
        );
        assert_eq!(taken, burned, "the burned total records money nobody paid");
    }

    #[test]
    fn zero_fee_settlement_touches_no_account() {
        // Arrange: a deposit's fee updates — nothing to place anywhere.
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let sequencer_address =
            address_from_str("0123456789ABCDEF0123456789ABCDEF01234567");

        let fee_updates = FeeUpdates {
            overall_gas_used: U256::zero(),
            overall_gas_price: U256::zero(),
            execution_gas_fees: Wei::ZERO,
            da_fee: Wei::ZERO,
        };

        // Act
        in_block(&mut rk, |scope| {
            fee_updates.apply(scope, Some(sequencer_address))
        })
        .unwrap();

        // Assert: Token short-circuits a zero amount, so the settlement
        // neither reads nor writes the pool account. Its record is not
        // created here — and a record in the legacy split-field layout
        // would not be migrated here either.
        assert!(
            StorageAccount::from_address(&h160_to_alloy(&sequencer_address))
                .unwrap()
                .info_without_migration(rk.eth_accounts())
                .unwrap()
                .is_none()
        );
    }

    #[test]
    fn settlement_of_an_underfilled_pot_pays_nobody() {
        // Arrange: the pot holds less than the settlement is about to
        // place, which the pre-charge makes impossible in production.
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let sequencer_address =
            address_from_str("0123456789ABCDEF0123456789ABCDEF01234567");

        let address = address_from_str("af1276cbb260bb13deddb4209ae99ae6e497f446");
        set_balance(rk.eth_accounts_mut(), address, U256::from(1000));

        let fee_updates = FeeUpdates {
            overall_gas_used: U256::zero(),
            overall_gas_price: U256::zero(),
            execution_gas_fees: Wei::ZERO,
            da_fee: Wei::from_u256(U256::from(100)),
        };

        // Act
        pre_charge_da_fee(&mut rk, address, Wei::from_u256(U256::from(99)));
        let result = in_block(&mut rk, |scope| {
            fee_updates.apply(scope, Some(sequencer_address))
        });

        // Assert: the drain debits the pot before it credits anyone, so
        // the shortfall stops the settlement with the pot untouched and
        // no credit conjured. (`BlockScope`'s own tests pin the typed
        // `BalanceTooLow` this reports.)
        assert!(result.is_err());
        assert_eq!(
            Wei::from_u256(U256::from(99)),
            read_da_fees_pot(rk.eth_accounts())
        );
        assert_eq!(
            U256::zero(),
            get_balance(rk.eth_accounts_mut(), sequencer_address)
        );
    }

    #[test]
    fn settlement_of_an_overfilled_pot_fails() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let sequencer_address =
            address_from_str("0123456789ABCDEF0123456789ABCDEF01234567");

        let address = address_from_str("af1276cbb260bb13deddb4209ae99ae6e497f446");
        set_balance(rk.eth_accounts_mut(), address, U256::from(1000));

        let fee_updates = FeeUpdates {
            overall_gas_used: U256::zero(),
            overall_gas_price: U256::zero(),
            execution_gas_fees: Wei::ZERO,
            da_fee: Wei::from_u256(U256::from(100)),
        };

        pre_charge_da_fee(&mut rk, address, Wei::from_u256(U256::from(101)));
        let result = in_block(&mut rk, |scope| {
            fee_updates.apply(scope, Some(sequencer_address))
        });

        assert!(result.is_err());
        assert_eq!(
            Wei::from_u256(U256::from(1)),
            read_da_fees_pot(rk.eth_accounts())
        );
    }

    #[test]
    fn da_fee_includes_access_lists() {
        // Arrange
        let ali = AccessListItem {
            address: H160::zero(),
            storage_keys: vec![H256::zero(), H256::zero()],
        };
        let al = &[ali.clone(), ali];

        let data = &[1, 2, 3];

        // Act
        let fee = da_fee(super::DA_FEE_PER_BYTE.into(), data, al, 0);

        // Assert
        let expected_bytes = data.len() + 2 * (20 /* address */ + 2 * 32/* keys */);
        let expected_fee =
            (expected_bytes + ASSUMED_TX_ENCODED_SIZE) as u64 * DA_FEE_PER_BYTE;

        assert_eq!(fee, Wei::from_u256(expected_fee.into()));
    }

    #[test]
    fn fee_settlement_with_zero_base_fee_is_an_error() {
        let block_fees = BlockFees::new(U256::zero(), U256::zero(), U256::zero());
        let result = FeeUpdates::of_gas_and_da_fee(&block_fees, U256::one(), Wei::ZERO);
        assert!(matches!(result, Err(Error::Simulation(_))));
    }

    #[test]
    fn fee_settlement_overflow_is_an_error() {
        let block_fees = BlockFees::new(U256::one(), U256::one(), U256::zero());
        let result = FeeUpdates::of_gas_and_da_fee(
            &block_fees,
            U256::one(),
            Wei::from_u256(U256::MAX),
        );
        assert!(matches!(result, Err(Error::Overflow(_))));
    }

    fn address_from_str(s: &str) -> H160 {
        let data = &hex::decode(s).unwrap();
        H160::from_slice(data)
    }

    fn get_balance(eth_accounts: &mut impl KeySpace, address: H160) -> U256 {
        let account = StorageAccount::from_address(&h160_to_alloy(&address)).unwrap();
        let info = account.info(eth_accounts).unwrap();
        alloy_to_u256(&info.balance)
    }

    fn set_balance(eth_accounts: &mut impl KeySpace, address: H160, balance: U256) {
        let mut account = StorageAccount::from_address(&h160_to_alloy(&address)).unwrap();
        let mut info = account.info(eth_accounts).unwrap();
        assert!(info.balance.is_zero());
        info.balance = info.balance.saturating_add(u256_to_alloy(&balance));
        account.set_info(eth_accounts, info).unwrap();
    }

    /// The DA pre-charge `apply_ethereum_transaction_common` performs
    /// before the settlement runs: the same transfer, so the pot the
    /// settlement drains was filled the way production fills it.
    fn pre_charge_da_fee(
        rk: &mut RuntimeKeyspaces<'_, MockKernelHost>,
        address: H160,
        da_fee: Wei,
    ) {
        in_block(rk, |scope| {
            Token::transfer_wei(
                scope,
                Giver::Holder(EvmHolder::Account(address)),
                Receiver::Holder(EvmHolder::DaFees),
                da_fee,
            )
            .unwrap();
        });
    }

    fn mock_execution_outcome(gas_used: u64) -> SimulationOutcome {
        let outcome = ExecutionOutcome {
            withdrawals: vec![],
            result: ExecutionResult::Success {
                reason: revm::context::result::SuccessReason::Return,
                gas: ResultGas::default().with_total_gas_spent(gas_used),
                logs: vec![],
                output: Output::Call(Bytes::new()),
            },
        };
        SimulationOutcome { gas_used, outcome }
    }

    fn mock_tx(max_fee_per_gas: U256, data: Vec<u8>) -> EthereumTransactionCommon {
        EthereumTransactionCommon::new(
            tezos_ethereum::transaction::TransactionType::Eip1559,
            None,
            0,
            U256::zero(),
            max_fee_per_gas,
            0,
            Some(H160::zero()),
            U256::zero(),
            data,
            vec![],
            None,
            None,
        )
    }

    fn expect_extra_gas(extra: u64, min_gas_price: u64, da_fee: u64, tx_data: &[u8]) {
        // Arrange
        let initial_gas_used = 100;
        let block_fees = BlockFees::new(min_gas_price.into(), U256::one(), da_fee.into());

        let simulated_outcome = mock_execution_outcome(initial_gas_used);

        // Act
        let res =
            simulation_add_gas_for_fees(simulated_outcome, &block_fees, tx_data).unwrap();

        // Assert
        assert_eq!(
            initial_gas_used + extra,
            res.gas_used,
            "unexpected extra gas at price {min_gas_price} and data_len {}",
            tx_data.len()
        );
    }
}
