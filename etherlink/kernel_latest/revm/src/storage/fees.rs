// SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>
//
// SPDX-License-Identifier: MIT

//! Fee storage of the EVM ledger.

use tezos_ethereum::keyspace::KeySpaceExtU256;
use tezos_smart_rollup_keyspace::{Key, KeySpace, KeySpaceError};
use tezosx_types::Wei;

// Total of the burned fees, inside the `/evm/world_state` keyspace.
const EVM_BURNED_FEES_KEY: Key = Key::from_static(b"/fees/burned");

fn read_wei(evm_world_state: &impl KeySpace, key: &Key) -> Option<Wei> {
    evm_world_state.get_u256_le(key).map(Wei::from_u256)
}

fn write_wei(
    evm_world_state: &mut impl KeySpace,
    key: &Key,
    value: &Wei,
) -> Result<(), KeySpaceError> {
    evm_world_state.write_u256_le(key, value.as_u256_ref())
}

/// Adds `burned_fee` to the total that [`read_burned_fees`] reads, with
/// saturation. Errors when the write fails.
pub fn update_burned_fees(
    evm_world_state: &mut impl KeySpace,
    burned_fee: Wei,
) -> Result<(), KeySpaceError> {
    let current = read_burned_fees(evm_world_state);
    let new = current.saturating_add(burned_fee);
    write_wei(evm_world_state, &EVM_BURNED_FEES_KEY, &new)
}

/// Returns the burned-fees total of the `/evm/world_state` keyspace, zero when
/// it is absent or holds fewer than 32 bytes.
pub fn read_burned_fees(evm_world_state: &impl KeySpace) -> Wei {
    read_wei(evm_world_state, &EVM_BURNED_FEES_KEY).unwrap_or(Wei::ZERO)
}

/// Key of the DA-fee pot, in the accounts keyspace.
///
/// Not an account, and unable to be mistaken for one: an account's
/// subtree is `/` followed by the 40 hex digits of its address, so no
/// address can produce this key. Living in the accounts keyspace is the
/// point — the pot lives in the same storage mirror as the balances it
/// is filled from, so whatever takes back the payer's debit takes the pot
/// back with it.
///
/// A drained pot holds no key: an absent cell reads as zero, so the
/// writer removes the key rather than store one, and the keyspace hash
/// that feeds `state_root` is the same as if the pot had never been
/// used.
pub(crate) const DA_FEES_POT: Key = Key::from_static(b"/da_fees");

/// The wei the DA-fee pot holds.
///
/// An absent cell is an empty pot, so zero — whether it was never
/// filled or has been drained.
pub fn read_da_fees_pot(eth_accounts: &impl KeySpace) -> Wei {
    read_wei(eth_accounts, &DA_FEES_POT).unwrap_or(Wei::ZERO)
}

#[cfg(test)]
mod tests {
    #![allow(clippy::disallowed_methods)]

    use tezos_evm_runtime::runtime::MockKernelHost;
    use tezos_evm_runtime::runtime_keyspaces::RuntimeKeyspaces;
    use tezos_smart_rollup_host::{path::RefPath, storage::StorageV1};

    use super::*;

    #[test]
    fn update_burned_fees() {
        // Arrange
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();

        let fst = Wei::from_u256(17.into());
        let snd = Wei::from_u256(19.into());

        // Act
        let result_fst = super::update_burned_fees(rk.evm_world_state_mut(), fst);
        let result_snd = super::update_burned_fees(rk.evm_world_state_mut(), snd);

        // Assert
        assert!(result_fst.is_ok());
        assert!(result_snd.is_ok());

        let burned = super::read_burned_fees(rk.evm_world_state());
        assert_eq!(fst.saturating_add(snd), burned);
    }

    /// The burned fees resolve to `/evm/world_state/fees/burned`.
    #[test]
    fn evm_burned_fees_key_keeps_its_durable_path() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let burned = Wei::from_u256(primitive_types::U256::from(23));

        super::update_burned_fees(rk.evm_world_state_mut(), burned).unwrap();

        let mut bytes = [0u8; 32];
        burned.as_u256().to_little_endian(&mut bytes);
        assert_eq!(
            rk.host()
                .store_read_all(&RefPath::assert_from(b"/evm/world_state/fees/burned"))
                .unwrap(),
            bytes
        );
        assert_eq!(super::read_burned_fees(rk.evm_world_state()), burned);
    }

    #[test]
    fn an_unfilled_pot_holds_nothing() {
        let mut host = MockKernelHost::default();
        let rk = RuntimeKeyspaces::init(&mut host).unwrap();
        assert_eq!(read_da_fees_pot(rk.eth_accounts()), Wei::ZERO);
    }
}
