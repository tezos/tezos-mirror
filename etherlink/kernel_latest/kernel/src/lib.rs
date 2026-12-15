// SPDX-FileCopyrightText: 2023 Nomadic Labs <contact@nomadic-labs.com>
// SPDX-FileCopyrightText: 2023-2024 TriliTech <contact@trili.tech>
// SPDX-FileCopyrightText: 2023-2025 Functori <contact@functori.com>
// SPDX-FileCopyrightText: 2023 Marigold <contact@marigold.dev>
//
// SPDX-License-Identifier: MIT

use crate::configuration::{
    fetch_configuration, fetch_tezosx_configuration, Configuration,
};
use crate::error::Error;
use crate::migration::storage_migration;
use crate::stage_one::fetch_blueprints;
use crate::storage::read_sequencer_pool_address;
use anyhow::Context;
use block::health_check;
use delayed_inbox::DelayedInbox;
use fallback_upgrade::fallback_backup_kernel;
use inbox::StageOneStatus;
use migration::MigrationStatus;
use primitive_types::U256;
use revm_etherlink::precompiles::initializer::init_precompile_bytecodes;
use storage::{
    enter_stage_one, leave_stage_one, read_da_fee, read_kernel_version,
    read_minimum_base_fee_per_gas, read_tracer_input, store_da_fee, store_kernel_version,
    store_minimum_base_fee_per_gas, store_storage_version, STORAGE_VERSION,
};
use tezos_evm_logging::{log, set_global_verbosity, Level::*};
use tezos_evm_runtime::extensions::WithGas;
use tezos_evm_runtime::runtime::{read_logs_verbosity, IrminCompatStorage, KernelHost};
use tezos_evm_runtime::runtime_keyspaces::{
    BigMapsTreeHost, BlueprintKeyspaces, RuntimeKeyspaces, BASE_KEYSPACE_NAME,
};
use tezos_smart_rollup::entrypoint;
use tezos_smart_rollup_host::reveal::HostReveal;
use tezos_smart_rollup_host::storage::CoreStorage;
use tezos_smart_rollup_host::wasm::WasmHost;
use tezos_smart_rollup_keyspace::{
    KeySpace, KeySpaceError, KeySpaceLoader, KeySpaceLoaderError,
};
use tezos_tracing::trace_kernel;

/// Loads the `/base` keyspace and applies the log verbosity it records.
pub(crate) fn load_base<Host: KeySpaceLoader>(
    host: &mut Host,
) -> Result<Host::KeySpace, KeySpaceLoaderError> {
    let base = host.load_or_create(BASE_KEYSPACE_NAME)?;
    set_global_verbosity(read_logs_verbosity(&base));
    Ok(base)
}

/// [`load_base`] for the entrypoints that return instead of failing: the
/// error is logged and becomes `None`.
pub(crate) fn load_base_or_log<Host: KeySpaceLoader>(
    host: &mut Host,
) -> Option<Host::KeySpace> {
    load_base(host)
        .inspect_err(|err| log!(Error, "Failed to load the /base keyspace: {err:?}"))
        .ok()
}

/// Loads the keyspaces of the stages before block production and applies
/// the log verbosity `/base` records.
pub(crate) fn load_keyspaces<Host: KeySpaceLoader>(
    host: &mut Host,
) -> Result<BlueprintKeyspaces<Host::KeySpace>, KeySpaceLoaderError> {
    let bk = BlueprintKeyspaces::load(host)?;
    set_global_verbosity(read_logs_verbosity(bk.base()));
    Ok(bk)
}

/// [`load_keyspaces`] for the entrypoints that return instead of failing:
/// the error is logged and becomes `None`.
pub(crate) fn load_keyspaces_or_log<Host: KeySpaceLoader>(
    host: &mut Host,
) -> Option<BlueprintKeyspaces<Host::KeySpace>> {
    load_keyspaces(host)
        .inspect_err(|err| log!(Error, "Failed to load the keyspaces: {err:?}"))
        .ok()
}

mod apply;
mod block;
mod block_in_progress;
mod block_storage;
mod blueprint;
mod blueprint_storage;
mod bridge;
mod chains;
mod configuration;
mod dal;
mod dal_slot_import_signal;
mod delayed_inbox;
mod error;
mod event;
mod evm_node_entrypoint;
mod fallback_upgrade;
mod fees;
mod gas_price;
mod inbox;
mod journal;
mod l2block;
mod linked_list;
mod migration;
mod outbox_queue;
mod parsing;
pub mod registry_impl;
mod sequencer_blueprint;
mod simulation;
mod stage_one;

// DO NOT RENAME: function name is used during benchmark
// Never inlined when the kernel is compiled for benchmarks, to ensure the
// function is visible in the profiling results.
#[trace_kernel]
#[cfg_attr(feature = "benchmark", inline(never))]
pub fn stage_one<Host>(
    host: &mut Host,
    bk: &mut BlueprintKeyspaces<impl KeySpace>,
    smart_rollup_address: [u8; 20],
    chain_config: &chains::TezosXChainConfig,
    configuration: &mut Configuration,
) -> Result<StageOneStatus, anyhow::Error>
where
    Host: HostReveal + WasmHost,
{
    log!(Debug, "Entering stage one.");
    log!(Debug, "Chain Configuration: {chain_config:?}");
    log!(Debug, "Configuration: {}", configuration);

    enter_stage_one(bk.base_mut())?;
    let res = fetch_blueprints(
        host,
        bk,
        smart_rollup_address,
        configuration,
        chain_config.get_evm_chain_id(),
    );
    leave_stage_one(bk.base_mut());
    res
}
mod state_hash;
mod storage;
mod sub_block;
mod tick_model;
mod transaction;
mod upgrade;

extern crate alloc;

// This needs to be set to the frozen commit on snapshot time
const KERNEL_VERSION: &str = env!("GIT_HASH");

#[trace_kernel]
pub fn stage_zero<Host>(
    host: &mut Host,
    bk: &mut BlueprintKeyspaces<impl KeySpace>,
) -> Result<MigrationStatus, Error>
where
    Host: IrminCompatStorage + WasmHost + KeySpaceLoader,
{
    log!(Debug, "Entering stage zero.");
    init_storage_versioning(bk.base_mut())?;
    storage_migration(host, bk)
}

/// Writes [`KERNEL_VERSION`] in `base` unless `base` already holds it. Fails
/// when the write fails.
///
/// A stored version that is not UTF-8 text is logged, then replaced.
fn store_kernel_version_if_changed(
    base: &mut impl KeySpace,
) -> Result<(), KeySpaceError> {
    match read_kernel_version(base) {
        Ok(Some(version)) if version == KERNEL_VERSION => Ok(()),
        Ok(_) => store_kernel_version(base, KERNEL_VERSION),
        Err(err) => {
            log!(
                Error,
                "Replacing the kernel version that does not read: {err}"
            );
            store_kernel_version(base, KERNEL_VERSION)
        }
    }
}

/// Writes [`STORAGE_VERSION`] in `base` when `base` holds no storage version,
/// and leaves a version already there untouched. Fails when the write fails.
fn init_storage_versioning(base: &mut impl KeySpace) -> Result<(), KeySpaceError> {
    use crate::storage::STORAGE_VERSION_KEY;
    if base.contains(&STORAGE_VERSION_KEY) {
        Ok(())
    } else {
        store_storage_version(base, STORAGE_VERSION)
    }
}

fn retrieve_minimum_base_fee_per_gas(evm_world_state: &mut impl KeySpace) -> U256 {
    match read_minimum_base_fee_per_gas(evm_world_state) {
        Some(minimum_base_fee_per_gas) => minimum_base_fee_per_gas,
        None => {
            let minimum_base_fee_per_gas = crate::fees::MINIMUM_BASE_FEE_PER_GAS.into();
            if let Err(err) =
                store_minimum_base_fee_per_gas(evm_world_state, &minimum_base_fee_per_gas)
            {
                log!(Error, "Can't store the default minimum_base_fee: {:?}", err);
            }
            minimum_base_fee_per_gas
        }
    }
}

#[cfg(test)]
fn retrieve_base_fee_per_gas(
    evm_world_state: &impl KeySpace,
    minimum_base_fee_per_gas: U256,
) -> U256 {
    match block_storage::read_current_etherlink_block(evm_world_state) {
        Ok(Some(current_block)) => {
            let current_base_fee_per_gas = current_block.base_fee_per_gas;
            if current_base_fee_per_gas < minimum_base_fee_per_gas {
                minimum_base_fee_per_gas
            } else {
                current_base_fee_per_gas
            }
        }
        Ok(None) | Err(_) => minimum_base_fee_per_gas,
    }
}

fn read_or_init_da_fee(
    evm_world_state: &mut impl KeySpace,
) -> Result<U256, KeySpaceError> {
    match read_da_fee(evm_world_state) {
        Some(da_fee) => Ok(da_fee),
        None => {
            let da_fee = U256::from(fees::DA_FEE_PER_BYTE);
            store_da_fee(evm_world_state, &da_fee)?;
            Ok(da_fee)
        }
    }
}

#[cfg(test)]
fn retrieve_block_fees<Host>(
    rk: &mut RuntimeKeyspaces<'_, Host>,
) -> Result<tezos_ethereum::block::BlockFees, Error>
where
    Host: KeySpaceLoader,
{
    let minimum_base_fee_per_gas =
        retrieve_minimum_base_fee_per_gas(rk.evm_world_state_mut());
    let base_fee_per_gas =
        retrieve_base_fee_per_gas(rk.evm_world_state(), minimum_base_fee_per_gas);
    let da_fee = read_or_init_da_fee(rk.evm_world_state_mut())?;
    let block_fees = tezos_ethereum::block::BlockFees::new(
        minimum_base_fee_per_gas,
        base_fee_per_gas,
        da_fee,
    );

    Ok(block_fees)
}

pub fn run<Host>(
    host: &mut Host,
    bk: BlueprintKeyspaces<impl KeySpace>,
) -> Result<(), anyhow::Error>
where
    Host: HostReveal + WasmHost + WithGas + BigMapsTreeHost,
{
    // Reboot by default, to ensure the health check implemented before the stage 2 is executed in
    // the same L1 level
    host.mark_for_reboot()
        .expect("This function should never fail");
    match single_run(host, bk) {
        Ok(SingleRunStatus::Reboot) => Ok(()),
        Ok(SingleRunStatus::Finished) => {
            host.clear_reboot_mark()
                .expect("This function should never fail");
            Ok(())
        }
        Err(err) => {
            host.clear_reboot_mark()
                .expect("This function should never fail");
            Err(err)
        }
    }
}

pub enum SingleRunStatus {
    Reboot,
    Finished,
}

pub fn single_run<Host>(
    host: &mut Host,
    mut bk: BlueprintKeyspaces<impl KeySpace>,
) -> Result<SingleRunStatus, anyhow::Error>
where
    Host: HostReveal + WasmHost + WithGas + BigMapsTreeHost,
{
    // We always start by doing the migration if needed.
    match stage_zero(host, &mut bk) {
        Ok(MigrationStatus::None) => {
            // No migration in progress. However as we want to have the kernel
            // version written in the storage, we check for its existence
            // at every kernel run.
            // The alternative is to enforce every new kernels use the
            // installer configuration to initialize this value.
            store_kernel_version_if_changed(bk.base_mut())?;
        }
        // If the migration is still in progress or was finished, we abort the
        // current kernel run.
        Ok(MigrationStatus::InProgress) => {
            return Ok(SingleRunStatus::Reboot);
        }
        Ok(MigrationStatus::Done) => {
            // If a migration was finished, we update the kernel version
            // in the storage.
            store_kernel_version_if_changed(bk.base_mut())?;
            let configuration = fetch_configuration(&bk);
            log!(Info, "Configuration after migration: {}", configuration);
            return Ok(SingleRunStatus::Reboot);
        }
        Err(error @ Error::MigrationFailed(_)) => {
            // If the migration failed we backup to the previous kernel
            // and force a reboot to reload the kernel.
            log!(Error, "{error}");
            let (base, kernel) = bk.base_and_kernel_mut();
            fallback_backup_kernel(base, kernel)?;
            return Ok(SingleRunStatus::Reboot);
        }
        Err(err) => return Err(err.into()),
    };

    // In the very worst case, we want to be able to upgrade the kernel at
    // any time. The kernel upgrades are retrieved from the inbox, therefore
    // we need be able to to always reach the inbox and the kernel upgrade
    // message.
    //
    // Therefore, the code between here and block production is allowed to
    // fail. It should already not be the case, but we do not want to
    // take the risk.

    // Fetch kernel metadata:

    // 1. Fetch the smart rollup address via the host function, it cannot fail.
    let smart_rollup_address = host.reveal_metadata().raw_rollup_address;
    // 2. Fetch the chain configuration. Fails when the EVM chain id is not set.
    let chain_configuration = fetch_tezosx_configuration(&mut bk)?;
    // 3. Fetch the per mode configuration of the kernel. Returns the default
    //    configuration if it fails.
    let mut configuration = fetch_configuration(&bk);
    let sequencer_pool_address = read_sequencer_pool_address(bk.common_world_state());

    // Performing health check to recover from a potentially corrupted durable storage. We do it
    // before the stage one because stage one reboots and would clear the flag.
    if !configuration.common.evm_node_flag {
        health_check(host, &mut bk, &mut configuration)?;
    }

    let mut eth_accounts = host.load_or_create(
        tezos_evm_runtime::runtime_keyspaces::ETH_ACCOUNTS_KEYSPACE_NAME,
    )?;

    // Initialize custom precompile
    let tezosx_enabled = chain_configuration.tezos_runtime_feature_flag();
    init_precompile_bytecodes(&mut eth_accounts, tezosx_enabled)
        .map_err(|_| Error::RevmPrecompileInitError)?;

    // Run the stage one, this is a no-op if the inbox was already consumed
    // by another kernel run. This ensures that if the migration does not
    // consume all reboots. At least one reboot will be used to consume the
    // inbox.
    let stage_one_status = stage_one(
        host,
        &mut bk,
        smart_rollup_address,
        &chain_configuration,
        &mut configuration,
    )
    .context("Failed during stage 1")?;

    match stage_one_status {
        StageOneStatus::Reboot => {
            #[cfg(not(target_arch = "riscv64"))]
            return Ok(SingleRunStatus::Reboot);
        }
        StageOneStatus::Simulation => {
            drop(eth_accounts);
            let mut base = bk.into_base();
            let mut rk = RuntimeKeyspaces::init(host)?;
            let registry = chain_configuration.init_registry();
            chain_configuration.start_simulation_mode(&mut rk, &mut base, &registry)?;
            return Ok(SingleRunStatus::Finished);
        }
        StageOneStatus::Done | StageOneStatus::Skipped => (),
    };

    let trace_input = read_tracer_input(bk.base())?;

    // Start processing blueprints
    #[cfg(not(feature = "benchmark-bypass-stage2"))]
    {
        log!(Debug, "Entering stage two.");
        drop(eth_accounts);
        if let block::ComputationResult::Finished = block::produce(
            host,
            bk,
            &chain_configuration,
            &mut configuration,
            sequencer_pool_address,
            trace_input,
        )
        .context("Failed during stage 2")?
        {
            return Ok(SingleRunStatus::Finished);
        }
    }

    #[cfg(feature = "benchmark-bypass-stage2")]
    {
        log!(Benchmarking, "Shortcircuiting computation");
        #[cfg(not(target_arch = "riscv64"))]
        {
            return Ok(SingleRunStatus::Finished);
        }
    }

    log!(Debug, "End of kernel run.");
    Ok(SingleRunStatus::Reboot)
}

// `kernel_loop` shouldn't be called in tests, as it won't use `MockInternal` for the
// internal runtime. Use `kernel` instead.
#[entrypoint::main]
pub fn kernel_loop<Host: IrminCompatStorage + CoreStorage + HostReveal + WasmHost>(
    host: &mut Host,
) {
    kernel(host)
}

pub fn kernel<Host>(host: &mut Host)
where
    Host: IrminCompatStorage + CoreStorage + HostReveal + WasmHost,
{
    let mut kernel_host: KernelHost<Host, &mut Host> = KernelHost::init(host);

    // Install EtherlinkCrypto (libsecp256k1 ecrecover) once, before any
    // precompile runs. Warn if another crypto() user pinned the default backend
    // first — ecrecover then falls back to k256 (a slowdown, not a wrong result).
    if !revm_etherlink::precompiles::crypto::ensure_etherlink_crypto_installed() {
        log!(
            Error,
            "EtherlinkCrypto could not be installed: a crypto provider was already set; ecrecover falls back to the default backend"
        );
    }

    let reboot_counter = kernel_host
        .reboot_left()
        .expect("The kernel failed to get the number of reboot left");
    if reboot_counter == 1000 {
        tezos_smart_rollup_debug::debug_msg!(
            "------------------ Kernel Invocation ------------------\n"
        )
    }

    let Some(bk) = load_keyspaces_or_log(&mut kernel_host) else {
        return;
    };
    match run(&mut kernel_host, bk) {
        Ok(()) => (),
        Err(err) => {
            log!(Fatal, "The kernel produced an error: {:?}", err);
        }
    }
}

#[cfg(test)]
mod tests {
    #![allow(clippy::disallowed_methods)]
    use std::str::FromStr;
    use tezos_evm_runtime::runtime::MockKernelHost;

    use crate::block_storage::internal_for_tests::read_transaction_receipt_status;
    use crate::configuration::EVM_CHAIN_ID;
    use crate::fees;
    use crate::parsing::RollupType;
    use crate::run;
    use crate::storage::tests::store_evm_chain_id;
    use crate::storage::ENABLE_FA_BRIDGE_KEY;
    use alloy_primitives::keccak256;
    use alloy_sol_types::sol;
    use pretty_assertions::assert_eq;
    use primitive_types::{H160, U256};
    use revm_etherlink::helpers::legacy::{
        alloy_to_h160, h160_to_alloy, h256_to_alloy, ticket_hash, u256_to_alloy,
        FaDeposit,
    };
    use revm_etherlink::precompiles::constants::{FA_BRIDGE_SOL_ADDR, SYSTEM_SOL_ADDR};
    use revm_etherlink::precompiles::send_outbox_message::RouterInterface;
    use revm_etherlink::storage::world_state_handler::{
        StorageAccount, NATIVE_TOKEN_TICKETER_KEY,
    };
    use tezos_crypto_rs::hash::ContractKt1Hash;
    use tezos_data_encoding::enc::BinWriter;
    use tezos_data_encoding::nom::NomReader;
    use tezos_ethereum::block::BlockFees;
    use tezos_ethereum::transaction::TransactionStatus;
    use tezos_ethereum::{
        transaction::TransactionType, tx_common::EthereumTransactionCommon,
    };
    use tezos_evm_runtime::runtime_keyspaces::RuntimeKeyspaces;

    use alloy_sol_types::SolCall;
    use tezos_protocol::contract::Contract;
    use tezos_smart_rollup::michelson::ticket::FA2_1Ticket;
    use tezos_smart_rollup::michelson::{
        MichelsonBytes, MichelsonContract, MichelsonNat, MichelsonOption, MichelsonPair,
    };
    use tezos_smart_rollup::outbox::{OutboxMessage, OutboxMessageTransaction};
    use tezos_smart_rollup::types::Entrypoint;
    use tezos_smart_rollup_encoding::inbox::ExternalMessageFrame;
    use tezos_smart_rollup_encoding::smart_rollup::SmartRollupAddress;
    use tezos_smart_rollup_keyspace::{Key, KeySpace, KeySpaceLoader};
    use tezos_smart_rollup_mock::TransferMetadata;

    const DUMMY_CHAIN_ID: U256 = U256::one();

    fn set_balance(eth_accounts: &mut impl KeySpace, address: &H160, balance: U256) {
        let mut account = StorageAccount::from_address(&h160_to_alloy(address)).unwrap();
        let mut info = account.info(eth_accounts).unwrap();
        info.balance = u256_to_alloy(&balance);
        account.set_info(eth_accounts, info).unwrap();
    }

    /// Create ticket with dummy creator and content
    pub fn dummy_ticket() -> FA2_1Ticket {
        use tezos_crypto_rs::hash::HashTrait;

        let ticketer = ContractKt1Hash::try_from_bytes(&[1u8; 20]).unwrap();
        FA2_1Ticket::new(
            Contract::from_b58check(&ticketer.to_base58_check()).unwrap(),
            MichelsonPair(0.into(), MichelsonOption(None)),
            1i32,
        )
        .expect("Failed to construct ticket")
    }

    /// Return ticket creator and content in forged form
    pub fn ticket_id(ticket: &FA2_1Ticket) -> ([u8; 22], Vec<u8>) {
        let mut ticketer = Vec::new();
        ticket.creator().0.bin_write(&mut ticketer).unwrap();

        let mut content = Vec::new();
        ticket.contents().bin_write(&mut content).unwrap();

        (ticketer.try_into().unwrap(), content)
    }
    sol!(
        kernel_wrapper,
        "../revm/contracts/predeployed/abi/fa_bridge.abi"
    );

    #[test]
    fn load_block_fees_new() {
        // Arrange
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();

        // Act
        let result = crate::retrieve_block_fees(&mut rk);

        // Assert
        let expected = BlockFees::new(
            fees::MINIMUM_BASE_FEE_PER_GAS.into(),
            fees::MINIMUM_BASE_FEE_PER_GAS.into(),
            fees::DA_FEE_PER_BYTE.into(),
        );

        assert!(result.is_ok());
        assert_eq!(expected, result.unwrap());
    }

    #[test]
    fn load_min_block_fees() {
        // Arrange
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();

        let min_base_fee = U256::from(17);
        crate::storage::store_minimum_base_fee_per_gas(
            rk.evm_world_state_mut(),
            &min_base_fee,
        )
        .unwrap();

        // Act
        let result = crate::retrieve_block_fees(&mut rk);

        // Assert
        let expected =
            BlockFees::new(min_base_fee, min_base_fee, fees::DA_FEE_PER_BYTE.into());

        assert!(result.is_ok());
        assert_eq!(expected, result.unwrap());
    }

    #[test]
    fn test_xtz_withdrawal_applied() {
        // init host
        let mut host = MockKernelHost::default();
        let level;
        {
            let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
            rk.common_world_state_mut()
                .set(
                    &NATIVE_TOKEN_TICKETER_KEY,
                    b"KT1DWVsu4Jtu2ficZ1qtNheGPunm5YVniegT",
                )
                .unwrap();
            store_evm_chain_id(rk.evm_world_state_mut(), &DUMMY_CHAIN_ID).unwrap();

            // run level in order to initialize outbox counter (by SOL message)
            level = rk
                .host_mut()
                .unprefixed_mut()
                .unwrap()
                .host
                .run_level(|_| ());

            // provision sender account
            let sender =
                H160::from_str("af1276cbb260bb13deddb4209ae99ae6e497f446").unwrap();
            let sender_initial_balance = U256::from(10000000000000000000u64);
            set_balance(rk.eth_accounts_mut(), &sender, sender_initial_balance);

            // cast calldata "withdraw_base58(string)" "tz1RjtZUVeLhADFHDL8UwDZA6vjWWhojpu5w":
            let data = hex::decode(
                "cda4fee2\
                 0000000000000000000000000000000000000000000000000000000000000020\
                 0000000000000000000000000000000000000000000000000000000000000024\
                 747a31526a745a5556654c6841444648444c385577445a4136766a5757686f6a70753577\
                 00000000000000000000000000000000000000000000000000000000",
            )
            .unwrap();

            // create and sign precompile call
            let gas_price = U256::from(40000000000u64);
            let to = H160::from_str("ff00000000000000000000000000000000000001").unwrap();
            let tx = EthereumTransactionCommon::new(
                TransactionType::Legacy,
                Some(DUMMY_CHAIN_ID),
                0,
                gas_price,
                gas_price,
                30_000_000,
                Some(to),
                U256::from(1000000000000000000u64),
                data,
                vec![],
                None,
                None,
            );

            // corresponding caller's address is 0xaf1276cbb260bb13deddb4209ae99ae6e497f446
            let tx_payload = tx
                .sign_transaction(
                    "dcdff53b4f013dbcdc717f89fe3bf4d8b10512aae282b48e01d7530470382701"
                        .to_string(),
                )
                .unwrap()
                .to_bytes();

            let tx_hash = keccak256(&tx_payload);

            // encode as external message and submit to inbox
            let mut contents = Vec::new();
            contents.push(0x00); // simple tx tag
            contents.extend_from_slice(tx_hash.as_slice());
            contents.extend_from_slice(&tx_payload);

            let message = ExternalMessageFrame::Targetted {
                address: SmartRollupAddress::from_b58check(
                    "sr163Lv22CdE8QagCwf48PWDTquk6isQwv57",
                )
                .unwrap(),
                contents,
            };

            rk.host_mut()
                .unprefixed_mut()
                .unwrap()
                .host
                .add_external(message);
            // `rk` holds `/evm/eth_accounts`, which `run` loads again: it is
            // dropped at the end of this block.
        }

        // run kernel twice to get to the stage with block creation:
        let bk = crate::load_keyspaces(&mut host).unwrap();
        run(&mut host, bk).expect("Kernel error");
        let bk = crate::load_keyspaces(&mut host).unwrap();
        run(&mut host, bk).expect("Kernel error");

        // verify outbox is not empty
        let outbox = host.host.outbox_at(level + 1);
        assert!(!outbox.is_empty());

        // check message contents:
        let message_bytes = &outbox[0];
        let (remaining, decoded_message) =
            OutboxMessage::nom_read(message_bytes.as_slice()).unwrap();
        assert!(remaining.is_empty());

        let ticketer =
            Contract::from_b58check("KT1DWVsu4Jtu2ficZ1qtNheGPunm5YVniegT").unwrap();
        let ticket = FA2_1Ticket::new(
            ticketer.clone(),
            MichelsonPair(0.into(), MichelsonOption(None)),
            1000000u64,
        )
        .unwrap();
        let receiver =
            Contract::from_b58check("tz1RjtZUVeLhADFHDL8UwDZA6vjWWhojpu5w").unwrap();
        let parameters: RouterInterface =
            MichelsonPair(MichelsonContract(receiver), ticket);
        let destination = ticketer;
        let entrypoint = Entrypoint::try_from("burn".to_string()).unwrap();

        let expected_transaction = OutboxMessageTransaction {
            parameters,
            destination,
            entrypoint,
        };
        let expected_message =
            OutboxMessage::AtomicTransactionBatch(vec![expected_transaction].into());

        assert_eq!(expected_message, decoded_message);
    }

    /// Returns the miner of the block that a run makes with `pool` at
    /// `/sequencer_pool_address` of the keyspace `name`. The tests spell out the
    /// name and the key: the EVM node reads this path.
    fn miner_of_a_block_with_pool_address_at(name: &str, pool: H160) -> H160 {
        let mut host = MockKernelHost::default();
        host.load_or_create(name.parse().unwrap())
            .unwrap()
            .set(
                &Key::from_static(b"/sequencer_pool_address"),
                pool.as_bytes(),
            )
            .unwrap();
        {
            let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
            store_evm_chain_id(rk.evm_world_state_mut(), &DUMMY_CHAIN_ID).unwrap();
        }
        host.host.run_level(|_| ());

        let bk = crate::load_keyspaces(&mut host).unwrap();
        run(&mut host, bk).expect("Kernel error");
        let bk = crate::load_keyspaces(&mut host).unwrap();
        run(&mut host, bk).expect("Kernel error");

        let rk = RuntimeKeyspaces::init(&mut host).unwrap();
        crate::block_storage::read_current_etherlink_block(rk.evm_world_state())
            .unwrap()
            .expect("a block is produced")
            .miner
            .expect("the block has a miner")
    }

    /// The miner of a block is the pool address of `/common_world_state`.
    #[test]
    fn block_miner_is_the_pool_address_of_the_common_world_state() {
        let pool = H160::from_low_u64_be(0x9001);
        assert_eq!(
            miner_of_a_block_with_pool_address_at("/common_world_state", pool),
            pool
        );
        assert_eq!(
            miner_of_a_block_with_pool_address_at("/evm/world_state", pool),
            H160::zero()
        );
    }

    fn send_fa_deposit(enable_fa_bridge: bool) -> Option<TransactionStatus> {
        // init host
        let mut host = MockKernelHost::default();
        // enable FA bridge feature
        if enable_fa_bridge {
            crate::load_base(&mut host)
                .unwrap()
                .set(&ENABLE_FA_BRIDGE_KEY, [1u8])
                .unwrap();
        }
        {
            let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
            store_evm_chain_id(rk.evm_world_state_mut(), &U256::from(EVM_CHAIN_ID))
                .unwrap();

            // init rollup parameters (legacy optimized forge)
            // type:
            //   (or
            //     (or (pair %deposit (bytes %routing_info)
            //                        (ticket %ticket (pair %content (nat %token_id)
            //                                                       (option %metadata bytes))))
            //         (bytes %b))
            //     (bytes %c))
            // value:
            // {
            //   "deposit": {
            //     "routing_info": "01" * 20 + "02" * 20,
            //     "ticket": (
            //         "KT1TxqZ8QtKvLu3V3JH7Gx58n7Co8pgtpQU5",
            //         (1, None),
            //         42
            //     )
            //   }
            // }
            let params = hex::decode(
                "\
                0505050507070a00000028010101010101010101010101010101010101010102\
                0202020202020202020202020202020202020207070a0000001601d496def47a\
                3be89f5d54c6e6bb13cc6645d6e166000707070700010306002a",
            )
            .unwrap();
            let (_, payload) =
                RollupType::nom_read(&params).expect("Failed to decode params");

            let metadata = TransferMetadata::new(
                "KT1TxqZ8QtKvLu3V3JH7Gx58n7Co8pgtpQU5",
                "tz1P2Po7YM526ughEsRbY4oR9zaUPDZjxFrb",
            );
            rk.host_mut()
                .unprefixed_mut()
                .unwrap()
                .host
                .add_transfer(payload, &metadata);
            // `rk` holds `/evm/eth_accounts`, which `run` loads again: it is
            // dropped at the end of this block.
        }

        // run kernel
        let bk = crate::load_keyspaces(&mut host).unwrap();
        run(&mut host, bk).expect("Kernel error");
        // QUESTION: looks like to get to the stage with block creation we need to call main twice (maybe check blueprint instead?) [1]
        let bk = crate::load_keyspaces(&mut host).unwrap();
        run(&mut host, bk).expect("Kernel error");

        // reconstruct ticket
        let ticket = FA2_1Ticket::new(
            Contract::Originated(
                ContractKt1Hash::from_base58_check(
                    "KT1TxqZ8QtKvLu3V3JH7Gx58n7Co8pgtpQU5",
                )
                .unwrap(),
            ),
            MichelsonPair::<MichelsonNat, MichelsonOption<MichelsonBytes>>(
                1u32.into(),
                MichelsonOption(None),
            ),
            42i32,
        )
        .expect("Failed to construct ticket");

        // reconstruct deposit
        let deposit = FaDeposit {
            amount: 42.into(),
            proxy: Some(H160([2u8; 20])),
            inbox_level: host.host.level(), // level not yet advanced
            inbox_msg_id: 2,
            receiver: H160([1u8; 20]),
            ticket_hash: ticket_hash(&ticket).unwrap(),
        };
        // smart rollup address as a seed
        let tx_hash = deposit.hash(&[0u8; 20]);

        // read transaction receipt
        let rk = RuntimeKeyspaces::init(&mut host).unwrap();
        read_transaction_receipt_status(rk.evm_world_state(), &tx_hash.0).ok()
    }

    #[test]
    fn test_fa_deposit_applied_if_feature_enabled() {
        assert_eq!(send_fa_deposit(true), Some(TransactionStatus::Success));
    }

    #[test]
    fn test_fa_deposit_rejected_if_feature_disabled() {
        assert_eq!(send_fa_deposit(false), None);
    }

    fn send_fa_withdrawal(enable_fa_bridge: bool) -> Vec<Vec<u8>> {
        // init host
        let mut host = MockKernelHost::default();
        let level;
        // enable FA bridge feature
        if enable_fa_bridge {
            crate::load_base(&mut host)
                .unwrap()
                .set(&ENABLE_FA_BRIDGE_KEY, [1u8])
                .unwrap();
        }
        {
            let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
            store_evm_chain_id(rk.evm_world_state_mut(), &U256::from(EVM_CHAIN_ID))
                .unwrap();

            // run level in order to initialize outbox counter (by SOL message)
            level = rk
                .host_mut()
                .unprefixed_mut()
                .unwrap()
                .host
                .run_level(|_| ());

            // provision sender account
            let sender =
                H160::from_str("af1276cbb260bb13deddb4209ae99ae6e497f446").unwrap();
            let sender_initial_balance = U256::from(10000000000000000000u64);
            set_balance(rk.eth_accounts_mut(), &sender, sender_initial_balance);

            // construct ticket
            let ticket = dummy_ticket();
            let ticket_hash = h256_to_alloy(&ticket_hash(&ticket).unwrap());
            let (_, bytes) = ticket.amount().to_bytes_le();
            let amount = U256::from_little_endian(&bytes);

            let mut system = StorageAccount::from_address(&SYSTEM_SOL_ADDR).unwrap();

            // patch ticket table
            let ticket_balance = system
                .read_ticket_balance(
                    rk.eth_accounts(),
                    &revm::primitives::U256::from_be_slice(ticket_hash.as_ref()),
                    &h160_to_alloy(&sender),
                )
                .unwrap();
            system
                .write_ticket_balance(
                    rk.eth_accounts_mut(),
                    &revm::primitives::U256::from_be_slice(ticket_hash.as_ref()),
                    &h160_to_alloy(&sender),
                    &(ticket_balance + u256_to_alloy(&amount)),
                )
                .unwrap();

            // construct withdraw calldata
            let (ticketer, content) = ticket_id(&ticket);
            let routing_info = hex::decode("0000000000000000000000000000000000000000000001000000000000000000000000000000000000000000").unwrap();

            let data = kernel_wrapper::withdrawCall::new((
                h160_to_alloy(&sender),
                routing_info.into(),
                u256_to_alloy(&amount),
                ticketer.into(),
                content.into(),
            ))
            .abi_encode();

            // create and sign precompile call
            let gas_price = U256::from(40000000000u64);
            let to = alloy_to_h160(&FA_BRIDGE_SOL_ADDR);
            let tx = EthereumTransactionCommon::new(
                TransactionType::Legacy,
                Some(U256::from(1337)),
                0,
                gas_price,
                gas_price,
                10_000_000,
                Some(to),
                U256::zero(),
                data,
                vec![],
                None,
                None,
            );

            // corresponding caller's address is 0xaf1276cbb260bb13deddb4209ae99ae6e497f446
            let tx_payload = tx
                .sign_transaction(
                    "dcdff53b4f013dbcdc717f89fe3bf4d8b10512aae282b48e01d7530470382701"
                        .to_string(),
                )
                .unwrap()
                .to_bytes();

            let tx_hash = keccak256(&tx_payload);

            // encode as external message and submit to inbox
            let mut contents = Vec::new();
            contents.push(0x00); // simple tx tag
            contents.extend_from_slice(tx_hash.as_slice());
            contents.extend_from_slice(&tx_payload);

            let message = ExternalMessageFrame::Targetted {
                address: SmartRollupAddress::from_b58check(
                    "sr163Lv22CdE8QagCwf48PWDTquk6isQwv57",
                )
                .unwrap(),
                contents,
            };

            rk.host_mut()
                .unprefixed_mut()
                .unwrap()
                .host
                .add_external(message);
            // `rk` holds `/evm/eth_accounts`, which `run` loads again: it is
            // dropped at the end of this block.
        }

        // run kernel
        let bk = crate::load_keyspaces(&mut host).unwrap();
        run(&mut host, bk).expect("Kernel error");
        // QUESTION: looks like to get to the stage with block creation we need to call main twice (maybe check blueprint instead?) [2]
        let bk = crate::load_keyspaces(&mut host).unwrap();
        run(&mut host, bk).expect("Kernel error");

        host.host.outbox_at(level + 1)
    }

    #[test]
    fn test_fa_withdrawal_applied_if_feature_enabled() {
        // verify outbox is not empty
        assert_eq!(send_fa_withdrawal(true).len(), 1);
    }
}
