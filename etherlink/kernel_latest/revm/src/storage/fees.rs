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

/// Adds `burned_fee` to the burned-fees total of the `/evm/world_state`
/// keyspace, with saturation. A total that is absent or shorter than 32 bytes
/// counts as zero. Errors when the write fails.
pub fn update_burned_fees(
    evm_world_state: &mut impl KeySpace,
    burned_fee: Wei,
) -> Result<(), KeySpaceError> {
    let current = read_wei(evm_world_state, &EVM_BURNED_FEES_KEY).unwrap_or(Wei::ZERO);
    let new = current.saturating_add(burned_fee);
    write_wei(evm_world_state, &EVM_BURNED_FEES_KEY, &new)
}

pub fn read_burned_fees(evm_world_state: &impl KeySpace) -> Wei {
    read_wei(evm_world_state, &EVM_BURNED_FEES_KEY).unwrap_or(Wei::ZERO)
}

#[cfg(test)]
mod tests {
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
}
