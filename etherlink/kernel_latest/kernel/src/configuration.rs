// SPDX-FileCopyrightText: 2024 Nomadic Labs <contact@nomadic-labs.com>
// SPDX-FileCopyrightText: 2025 Functori <contact@functori.com>
//
// SPDX-License-Identifier: MIT

use crate::{
    blueprint_storage::DEFAULT_MAX_BLUEPRINT_LOOKAHEAD_IN_SECONDS,
    chains::{DebugFeatures, EvmLimits, ExperimentalFeatures, TezosXChainConfig},
    delayed_inbox::DelayedInbox,
    retrieve_minimum_base_fee_per_gas,
    storage::{
        dal_slots, enable_dal, is_enable_fa_bridge, max_blueprint_lookahead_in_seconds,
        read_admin, read_delayed_transaction_bridge, read_evm_chain_id,
        read_kernel_governance, read_kernel_security_governance,
        read_maximum_allowed_ticks, read_michelson_runtime_chain_id,
        read_or_set_maximum_gas_per_transaction, read_sequencer_governance,
        store_michelson_runtime_chain_id, ADMIN_KEY, DELAYED_BRIDGE_KEY,
        KERNEL_GOVERNANCE_KEY, KERNEL_SECURITY_GOVERNANCE_KEY, SEQUENCER_GOVERNANCE_KEY,
    },
    tick_model::constants::{MAXIMUM_GAS_LIMIT, MAX_ALLOWED_TICKS},
};
use primitive_types::U256;
use revm_etherlink::storage::version::read_or_set_evm_version;
use revm_etherlink::storage::world_state_handler::{
    read_sequencer, read_ticketer, NATIVE_TOKEN_TICKETER_KEY, SEQUENCER_KEY_KEY,
};
use tezos_crypto_rs::{
    blake2b,
    hash::{ChainId, ContractKt1Hash},
};
use tezos_evm_logging::{log, Level::*};
use tezos_evm_runtime::runtime::evm_node_flag;
use tezos_evm_runtime::runtime_keyspaces::BlueprintKeyspaces;
use tezos_smart_rollup_encoding::public_key::PublicKey;
use tezos_smart_rollup_keyspace::{Key, KeySpace, KeySpaceError};
use tezosx_types::StorageReadErrorKind;

/// EVM chain id of the sandbox chain that the test suites run on.
pub const EVM_CHAIN_ID: u32 = 1337;

#[derive(Debug, Clone, Default)]
pub struct DalConfiguration {
    pub slot_indices: Vec<u8>,
}

pub struct SequencerConfig {
    pub delayed_bridge: ContractKt1Hash,
    pub delayed_inbox: Box<DelayedInbox>,
    pub sequencer: PublicKey,
    pub dal: Option<DalConfiguration>,
    pub max_blueprint_lookahead_in_seconds: i64,
}

pub enum ConfigurationMode {
    Proxy,
    Sequencer(SequencerConfig),
}

impl std::fmt::Display for SequencerConfig {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let SequencerConfig {
            delayed_bridge,
            delayed_inbox: _, // Ignoring delayed_inbox
            sequencer,
            dal,
            max_blueprint_lookahead_in_seconds,
        } = self;
        write!(
            f,
            "Sequencer {{ delayed_bridge: {delayed_bridge:?}, sequencer: {sequencer:?}, dal: {dal:?}, max_blueprints_lookahead_in_seconds: {max_blueprint_lookahead_in_seconds} }}"
        )
    }
}

impl std::fmt::Display for ConfigurationMode {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            ConfigurationMode::Proxy => write!(f, "Proxy"),
            ConfigurationMode::Sequencer(seq) => write!(f, "{seq}"),
        }
    }
}

/// Configuration shared by every mode (proxy and sequencer alike).
pub struct CommonConfig {
    pub tezos_contracts: TezosContracts,
    pub maximum_allowed_ticks: u64,
    pub enable_fa_bridge: bool,
    pub evm_node_flag: bool,
}

impl Default for CommonConfig {
    fn default() -> Self {
        Self {
            tezos_contracts: TezosContracts::default(),
            maximum_allowed_ticks: MAX_ALLOWED_TICKS,
            enable_fa_bridge: false,
            evm_node_flag: false,
        }
    }
}

pub struct Configuration {
    pub common: CommonConfig,
    pub mode: ConfigurationMode,
}

impl Default for Configuration {
    fn default() -> Self {
        Self {
            common: CommonConfig::default(),
            mode: ConfigurationMode::Proxy,
        }
    }
}

impl std::fmt::Display for Configuration {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(
            f,
            "Tezos Contracts: {}, Mode: {}, Enable FA Bridge: {}",
            &self.common.tezos_contracts, &self.mode, &self.common.enable_fa_bridge
        )
    }
}

#[derive(Debug, PartialEq, Clone, Default)]
pub struct TezosContracts {
    pub ticketer: Option<ContractKt1Hash>,
    pub admin: Option<ContractKt1Hash>,
    pub sequencer_governance: Option<ContractKt1Hash>,
    pub kernel_governance: Option<ContractKt1Hash>,
    pub kernel_security_governance: Option<ContractKt1Hash>,
}

impl std::fmt::Display for TezosContracts {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let TezosContracts {
            ticketer,
            admin,
            sequencer_governance,
            kernel_governance,
            kernel_security_governance,
        } = self;
        write!(
            f,
            "Ticketer is {ticketer:?}. Administrator is {admin:?}. Sequencer governance is {sequencer_governance:?}. Kernel governance is {kernel_governance:?}. Kernel security governance is {kernel_security_governance:?}."
        )
    }
}
fn contains(contract: &Option<ContractKt1Hash>, expected: &ContractKt1Hash) -> bool {
    contract.as_ref() == Some(expected)
}

impl TezosContracts {
    pub fn is_admin(&self, contract: &ContractKt1Hash) -> bool {
        contains(&self.admin, contract)
    }
    pub fn is_sequencer_governance(&self, contract: &ContractKt1Hash) -> bool {
        contains(&self.sequencer_governance, contract)
    }
    pub fn is_ticketer(&self, contract: &ContractKt1Hash) -> bool {
        contains(&self.ticketer, contract)
    }
    pub fn is_kernel_governance(&self, contract: &ContractKt1Hash) -> bool {
        contains(&self.kernel_governance, contract)
    }

    pub fn is_kernel_security_governance(&self, contract: &ContractKt1Hash) -> bool {
        contains(&self.kernel_security_governance, contract)
    }
}

fn read_and_log_b58<T, E: std::fmt::Display>(
    result: Result<Option<T>, E>,
    key: &Key,
) -> Option<T> {
    match result {
        Ok(Some(value)) => Some(value),
        Ok(None) => {
            log!(Info, "No value provided at key {}", key);
            None
        }
        Err(err) => {
            log!(
                Error,
                "Failed to read the value from storage at key {}: {}",
                key,
                err
            );
            None
        }
    }
}

// The Tezos contracts are read through their respective keyspace handles.
fn fetch_tezos_contracts(bk: &BlueprintKeyspaces<impl KeySpace>) -> TezosContracts {
    // 1. Fetch the kernel's ticketer.
    let ticketer = read_and_log_b58(
        read_ticketer(bk.common_world_state()),
        &NATIVE_TOKEN_TICKETER_KEY,
    );
    // 2. Fetch the kernel's administrator, returns `None` if it is badly
    //    encoded or absent.
    let admin = read_and_log_b58(read_admin(bk.base()), &ADMIN_KEY);
    // 3. Fetch the sequencer governance.
    let sequencer_governance = read_and_log_b58(
        read_sequencer_governance(bk.common_world_state()),
        &SEQUENCER_GOVERNANCE_KEY,
    );
    // 4. Fetch the kernel_governance contract, returns `None` if it is badly
    //    encoded or absent.
    let kernel_governance =
        read_and_log_b58(read_kernel_governance(bk.base()), &KERNEL_GOVERNANCE_KEY);
    // 5. Fetch the kernel_security_governance contract, returns `None` if it is badly
    //    encoded or absent.
    let kernel_security_governance = read_and_log_b58(
        read_kernel_security_governance(bk.base()),
        &KERNEL_SECURITY_GOVERNANCE_KEY,
    );

    TezosContracts {
        ticketer,
        admin,
        sequencer_governance,
        kernel_governance,
        kernel_security_governance,
    }
}

/// Reads the EVM limits from `evm_world_state`, the `/evm/world_state`
/// keyspace.
///
/// When the maximum gas per transaction is absent, the default is written
/// there, and a failed write is ignored.
///
/// When the minimum base fee per gas is absent, the default is written there,
/// and a failed write is only logged.
pub fn fetch_evm_limits(evm_world_state: &mut impl KeySpace) -> EvmLimits {
    let maximum_gas_limit = read_or_set_maximum_gas_per_transaction(evm_world_state)
        .unwrap_or(MAXIMUM_GAS_LIMIT);

    let minimum_base_fee_per_gas = retrieve_minimum_base_fee_per_gas(evm_world_state);

    EvmLimits {
        maximum_gas_limit,
        minimum_base_fee_per_gas,
    }
}

fn fetch_dal_configuration(
    base: &impl KeySpace,
    is_evm_node: bool,
) -> Option<DalConfiguration> {
    if enable_dal(base, is_evm_node) {
        let slot_indices: Vec<u8> = dal_slots(base)?;
        Some(DalConfiguration { slot_indices })
    } else {
        None
    }
}

/// Derive the Michelson runtime chain ID from the EVM chain ID by
/// hashing the EVM chain ID bytes with Blake2B-256 and taking the
/// first 4 bytes.  This follows the same pattern as Tezos L1's
/// `Chain_id.of_block_hash` (hash + truncate to 4 bytes).
fn derive_michelson_chain_id(evm_chain_id: U256) -> ChainId {
    let mut evm_chain_id_bytes = [0u8; 32];
    evm_chain_id.to_little_endian(&mut evm_chain_id_bytes);
    let hash = blake2b::digest_256(&evm_chain_id_bytes);
    ChainId::from(<[u8; 4]>::try_from(&hash[..4]).unwrap())
}

fn fetch_michelson_runtime_chain_id(
    tez_world_state: &mut impl KeySpace,
    evm_chain_id: U256,
) -> Result<ChainId, KeySpaceError> {
    match read_michelson_runtime_chain_id(tez_world_state)? {
        Some(michelson_chain_id) => Ok(michelson_chain_id),
        None => {
            let michelson_chain_id = derive_michelson_chain_id(evm_chain_id);
            log!(
                Info,
                "No Michelson runtime chain id in storage, deriving it from the EVM chain id."
            );
            store_michelson_runtime_chain_id(tez_world_state, &michelson_chain_id)?;
            Ok(michelson_chain_id)
        }
    }
}

/// Reads the chain configuration of the TezosX kernel.
///
/// The EVM chain id is read from the `/evm/world_state` keyspace of `bk`.
/// Errors with [`StorageReadErrorKind::NotFound`] when it is absent.
///
/// The Michelson chain id is read from the `/tez/world_state` keyspace of
/// `bk`. When it is absent, the id is derived from the EVM chain id and
/// written there. Errors when that read or write fails.
///
/// The minimum base fee per gas is read from the `/evm/world_state` keyspace
/// of `bk`. When it is absent, the default is written there, and a failed
/// write is only logged.
///
/// The maximum gas per transaction is read from the `/evm/world_state`
/// keyspace of `bk`. When it is absent, the default is written there, and a
/// failed write is ignored.
pub fn fetch_tezosx_configuration(
    bk: &mut BlueprintKeyspaces<impl KeySpace>,
) -> Result<TezosXChainConfig, KeySpaceError<StorageReadErrorKind>> {
    // Read both runtime chain ids from storage. The Michelson runtime chain id
    // is derived from the EVM chain id and persisted if absent.
    let evm_chain_id = read_evm_chain_id(bk.evm_world_state())?;
    let limits = fetch_evm_limits(bk.evm_world_state_mut());
    let spec_id = read_or_set_evm_version(bk.evm_world_state_mut())?.into();
    let experimental_features = ExperimentalFeatures::read_from_storage(bk.base());
    let debug_features = DebugFeatures::read_from_storage(bk.base());
    let michelson_chain_id =
        fetch_michelson_runtime_chain_id(bk.tez_world_state_mut(), evm_chain_id)?;
    Ok(TezosXChainConfig::create_config(
        evm_chain_id,
        limits,
        spec_id,
        experimental_features,
        debug_features,
        michelson_chain_id,
    ))
}

pub fn fetch_common_config(bk: &BlueprintKeyspaces<impl KeySpace>) -> CommonConfig {
    let tezos_contracts = fetch_tezos_contracts(bk);
    let maximum_allowed_ticks =
        read_maximum_allowed_ticks(bk.base()).unwrap_or(MAX_ALLOWED_TICKS);
    let enable_fa_bridge = is_enable_fa_bridge(bk.base());
    let evm_node_flag = evm_node_flag(bk.base());
    CommonConfig {
        tezos_contracts,
        maximum_allowed_ticks,
        enable_fa_bridge,
        evm_node_flag,
    }
}

pub fn fetch_configuration(bk: &BlueprintKeyspaces<impl KeySpace>) -> Configuration {
    // A sequencer key that is missing or does not decode leaves the kernel in
    // proxy mode.
    let sequencer =
        read_and_log_b58(read_sequencer(bk.common_world_state()), &SEQUENCER_KEY_KEY);
    let common = fetch_common_config(bk);
    let dal: Option<DalConfiguration> =
        fetch_dal_configuration(bk.base(), common.evm_node_flag);
    match sequencer {
        Some(sequencer) => {
            let delayed_bridge = read_and_log_b58(
                read_delayed_transaction_bridge(bk.base()),
                &DELAYED_BRIDGE_KEY,
            )
            // The sequencer must declare a delayed transaction bridge. This
            // default value is only to facilitate the testing.
            .unwrap_or_else(|| {
                ContractKt1Hash::from_base58_check("KT18amZmM5W7qDWVt2pH6uj7sCEd3kbzLrHT")
                    .unwrap()
            });
            // Default to 5 minutes.
            let max_blueprint_lookahead_in_seconds =
                max_blueprint_lookahead_in_seconds(bk.base())
                    .unwrap_or(DEFAULT_MAX_BLUEPRINT_LOOKAHEAD_IN_SECONDS);
            match DelayedInbox::from_base(bk.base()) {
                Ok(delayed_inbox) => Configuration {
                    common,
                    mode: ConfigurationMode::Sequencer(SequencerConfig {
                        delayed_bridge,
                        delayed_inbox: Box::new(delayed_inbox),
                        sequencer,
                        dal,
                        max_blueprint_lookahead_in_seconds,
                    }),
                },
                Err(err) => {
                    log!(Fatal, "The kernel failed to created the delayed inbox, reverting configuration to proxy ({:?})", err);
                    Configuration::default()
                }
            }
        }
        None => Configuration {
            common,
            mode: ConfigurationMode::Proxy,
        },
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::load_keyspaces;
    use tezos_evm_runtime::runtime::MockKernelHost;
    use tezos_smart_rollup_keyspace::KeySpaceLoader;

    const SEQUENCER: &str = "edpkuSLWfVU1Vq7Jg9FucPyKmma6otcMHac9zG4oU1KMHSTBpJuGQ2";
    const GOVERNANCE: &str = "KT18amZmM5W7qDWVt2pH6uj7sCEd3kbzLrHT";

    /// The configuration of a storage that holds `value` at `key` of the
    /// keyspace `name`. The tests spell out the name and the key: the EVM node
    /// reads these paths.
    fn configuration_with(name: &str, key: &'static [u8], value: &str) -> Configuration {
        let mut host = MockKernelHost::default();
        host.load_or_create(name.parse().unwrap())
            .unwrap()
            .set(&Key::from_static(key), value.as_bytes())
            .unwrap();
        let bk = load_keyspaces(&mut host).unwrap();
        fetch_configuration(&bk)
    }

    #[test]
    fn sequencer_key_in_common_world_state_gives_sequencer_mode() {
        let conf = configuration_with("/common_world_state", b"/sequencer", SEQUENCER);
        match conf.mode {
            ConfigurationMode::Sequencer(config) => {
                assert_eq!(config.sequencer.to_b58check(), SEQUENCER)
            }
            ConfigurationMode::Proxy => panic!("expected the sequencer mode"),
        }
    }

    #[test]
    fn sequencer_key_only_in_evm_world_state_gives_proxy_mode() {
        let conf = configuration_with("/evm/world_state", b"/sequencer", SEQUENCER);
        assert!(matches!(conf.mode, ConfigurationMode::Proxy));
    }

    #[test]
    fn sequencer_governance_is_read_in_common_world_state() {
        let conf = configuration_with(
            "/common_world_state",
            b"/sequencer_governance",
            GOVERNANCE,
        );
        assert_eq!(
            conf.common.tezos_contracts.sequencer_governance,
            Some(ContractKt1Hash::from_base58_check(GOVERNANCE).unwrap())
        );
    }

    #[test]
    fn sequencer_governance_only_in_evm_world_state_is_not_read() {
        let conf =
            configuration_with("/evm/world_state", b"/sequencer_governance", GOVERNANCE);
        assert_eq!(conf.common.tezos_contracts.sequencer_governance, None);
    }

    const TICKETER: &str = "KT1DWVsu4Jtu2ficZ1qtNheGPunm5YVniegT";

    #[test]
    fn ticketer_is_read_in_common_world_state() {
        let conf = configuration_with("/common_world_state", b"/ticketer", TICKETER);
        assert_eq!(
            conf.common.tezos_contracts.ticketer,
            Some(ContractKt1Hash::from_base58_check(TICKETER).unwrap())
        );
    }

    #[test]
    fn ticketer_only_in_evm_world_state_is_not_read() {
        let conf = configuration_with("/evm/world_state", b"/ticketer", TICKETER);
        assert_eq!(conf.common.tezos_contracts.ticketer, None);
    }
}
