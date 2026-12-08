// SPDX-FileCopyrightText: 2025 Functori <contact@functori.com>
// SPDX-FileCopyrightText: 2025 Nomadic Labs <contact@nomadic-labs.com>
//
// SPDX-License-Identifier: MIT

use revm::primitives::hardfork::SpecId;
use tezos_smart_rollup_keyspace::extensions::KeySpaceExtNum;
use tezos_smart_rollup_keyspace::{Key, KeySpace, KeySpaceError};

const EVM_VERSION_KEY: Key = Key::from_static(b"/evm_version");

#[derive(Default, Clone, Copy, PartialEq, Debug)]
#[repr(u32)]
pub enum EVMVersion {
    Shanghai = 0,
    Cancun = 1,
    Prague = 2,
    #[default]
    Osaka = 3,
    Amsterdam = 4,
}

impl EVMVersion {
    pub fn to_le_bytes(&self) -> [u8; 4] {
        (*self as u32).to_le_bytes()
    }

    pub fn from_le_bytes(bytes: [u8; 4]) -> Self {
        match u32::from_le_bytes(bytes) {
            0 => EVMVersion::Shanghai,
            1 => EVMVersion::Cancun,
            2 => EVMVersion::Prague,
            3 => EVMVersion::Osaka,
            4 => EVMVersion::Amsterdam,
            _ => EVMVersion::default(),
        }
    }
}

impl From<EVMVersion> for SpecId {
    fn from(evm_version: EVMVersion) -> Self {
        match evm_version {
            EVMVersion::Shanghai => SpecId::SHANGHAI,
            EVMVersion::Cancun => SpecId::CANCUN,
            EVMVersion::Prague => SpecId::PRAGUE,
            EVMVersion::Osaka => SpecId::OSAKA,
            EVMVersion::Amsterdam => SpecId::AMSTERDAM,
        }
    }
}

/// Writes `evm_version` in `evm_world_state`.
///
/// Fails when the key space rejects the write.
pub fn store_evm_version(
    evm_world_state: &mut impl KeySpace,
    evm_version: EVMVersion,
) -> Result<(), KeySpaceError> {
    evm_world_state.store_le(&EVM_VERSION_KEY, &(evm_version as u32))
}

/// Returns the EVM version stored in `evm_world_state`.
///
/// When the key is absent, writes [`EVMVersion::default`] there and returns
/// it. When the stored bytes are not a known version, returns the default and
/// leaves them in place. Fails only when the write of the default fails.
pub fn read_or_set_evm_version(
    evm_world_state: &mut impl KeySpace,
) -> Result<EVMVersion, KeySpaceError> {
    match evm_world_state.get(&EVM_VERSION_KEY) {
        Some(bytes) => Ok(bytes
            .try_into()
            .map(EVMVersion::from_le_bytes)
            .unwrap_or_default()),
        None => {
            let evm_version = EVMVersion::default();
            store_evm_version(evm_world_state, evm_version)?;
            Ok(evm_version)
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use tezos_evm_runtime::runtime::MockKernelHost;
    use tezos_evm_runtime::runtime_keyspaces::RuntimeKeyspaces;
    use tezos_smart_rollup_host::{path::RefPath, storage::StorageV1};

    const LEGACY_EVM_VERSION: RefPath =
        RefPath::assert_from(b"/evm/world_state/evm_version");

    const ALL_VERSIONS: [EVMVersion; 5] = [
        EVMVersion::Shanghai,
        EVMVersion::Cancun,
        EVMVersion::Prague,
        EVMVersion::Osaka,
        EVMVersion::Amsterdam,
    ];

    #[test]
    fn every_evm_version_round_trips_through_le_bytes() {
        for version in ALL_VERSIONS {
            assert_eq!(EVMVersion::from_le_bytes(version.to_le_bytes()), version);
        }
    }

    #[test]
    fn amsterdam_is_encoded_as_4() {
        assert_eq!(EVMVersion::Amsterdam.to_le_bytes(), [4, 0, 0, 0]);
        assert_eq!(
            EVMVersion::from_le_bytes([4, 0, 0, 0]),
            EVMVersion::Amsterdam
        );
    }

    #[test]
    fn unknown_evm_version_reads_as_default() {
        assert_eq!(
            EVMVersion::from_le_bytes([5, 0, 0, 0]),
            EVMVersion::default()
        );
        assert_eq!(
            EVMVersion::from_le_bytes([4, 0, 0, 1]),
            EVMVersion::default()
        );
    }

    #[test]
    fn evm_versions_map_to_their_spec_id() {
        assert_eq!(SpecId::from(EVMVersion::Shanghai), SpecId::SHANGHAI);
        assert_eq!(SpecId::from(EVMVersion::Cancun), SpecId::CANCUN);
        assert_eq!(SpecId::from(EVMVersion::Prague), SpecId::PRAGUE);
        assert_eq!(SpecId::from(EVMVersion::Osaka), SpecId::OSAKA);
        assert_eq!(SpecId::from(EVMVersion::Amsterdam), SpecId::AMSTERDAM);
    }

    #[test]
    fn evm_version_uses_the_world_state_keyspace() {
        let mut host = MockKernelHost::default();
        let mut keyspaces = RuntimeKeyspaces::init(&mut host).unwrap();
        let version = EVMVersion::Cancun;

        store_evm_version(keyspaces.evm_world_state_mut(), version).unwrap();

        assert_eq!(
            keyspaces
                .host()
                .store_read_all(&LEGACY_EVM_VERSION)
                .unwrap(),
            version.to_le_bytes()
        );
        assert_eq!(
            read_or_set_evm_version(keyspaces.evm_world_state_mut()).unwrap(),
            version
        );
    }

    #[test]
    fn missing_evm_version_is_defaulted_in_the_world_state_keyspace() {
        let mut host = MockKernelHost::default();
        let mut keyspaces = RuntimeKeyspaces::init(&mut host).unwrap();
        let default = EVMVersion::default();

        assert_eq!(
            read_or_set_evm_version(keyspaces.evm_world_state_mut()).unwrap(),
            default
        );
        assert_eq!(
            keyspaces
                .host()
                .store_read_all(&LEGACY_EVM_VERSION)
                .unwrap(),
            default.to_le_bytes()
        );
    }

    #[test]
    fn malformed_evm_version_defaults_without_overwriting_storage() {
        let mut host = MockKernelHost::default();
        let mut keyspaces = RuntimeKeyspaces::init(&mut host).unwrap();
        keyspaces
            .host_mut()
            .store_write_all(&LEGACY_EVM_VERSION, &[1, 2, 3])
            .unwrap();

        assert_eq!(
            read_or_set_evm_version(keyspaces.evm_world_state_mut()).unwrap(),
            EVMVersion::default()
        );
        assert_eq!(
            keyspaces
                .host()
                .store_read_all(&LEGACY_EVM_VERSION)
                .unwrap(),
            [1, 2, 3]
        );
    }
}
