// SPDX-FileCopyrightText: 2022-2024 TriliTech <contact@trili.tech>
// SPDX-FileCopyrightText: 2023 Nomadic Labs <contact@nomadic-labs.com>
// SPDX-FileCopyrightText: 2023 Functori <contact@functori.com>
// SPDX-FileCopyrightText: 2023 Marigold <contact@marigold.dev>
//
// SPDX-License-Identifier: MIT

use crate::blueprint_storage::{read_next_blueprint_number, store_sequencer_blueprint};
use crate::bridge::Deposit;
use crate::chains::{ExperimentalFeatures, TezosXTransaction};
use crate::configuration::{CommonConfig, SequencerConfig, TezosContracts};
use crate::dal::fetch_and_parse_sequencer_blueprint_from_dal;
use crate::dal_slot_import_signal::DalSlotImportSignals;
use crate::delayed_inbox::DelayedInbox;
use crate::parsing::{
    Input, InputResult, Parsable, ProxyInput, SequencerBlueprintRes::*, SequencerInput,
    SequencerParsingContext, MAX_SIZE_PER_CHUNK,
};

use crate::error::{ChunkedTransactionError, KernelUpgradeError};
use crate::sequencer_blueprint::UnsignedSequencerBlueprint;
use crate::storage::{
    chunked_transaction_hash_exists, chunked_transaction_key,
    chunked_transaction_num_chunks, clear_events, create_chunked_transaction,
    read_l1_level, read_last_info_per_level_timestamp, remove_chunked_transaction,
    remove_sequencer, store_l1_level, store_last_info_per_level_timestamp,
    store_transaction_chunk,
};
use crate::tick_model::constants::TICKS_FOR_BLUEPRINT_INTERCEPT;
use crate::tick_model::maximum_ticks_for_sequencer_chunk;
use crate::transaction::{Transaction, TransactionContent};
use crate::upgrade;
use crate::upgrade::*;
use crate::Error;
use primitive_types::U256;
use revm_etherlink::helpers::legacy::FaDeposit;
use sha3::{Digest, Keccak256};
use tezos_ethereum::transaction::{TransactionHash, TRANSACTION_HASH_SIZE};
use tezos_ethereum::tx_common::EthereumTransactionCommon;
use tezos_evm_logging::{log, Level::*};
use tezos_evm_runtime::runtime_keyspaces::BlueprintKeyspaces;

use tezos_smart_rollup_host::reveal::HostReveal;
use tezos_smart_rollup_host::storage::StorageV1;
use tezos_smart_rollup_host::wasm::WasmHost;
use tezos_smart_rollup_keyspace::KeySpace;

#[derive(Debug, PartialEq)]
pub struct ProxyInboxContent {
    pub transactions: Vec<TezosXTransaction>,
}

pub fn read_input<Host, Mode: Parsable>(
    host: &mut Host,
    smart_rollup_address: [u8; 20],
    tezos_contracts: &TezosContracts,
    inbox_is_empty: &mut bool,
    parsing_context: &mut Mode::Context,
    enable_fa_deposits: bool,
) -> Result<InputResult<Mode>, Error>
where
    Host: WasmHost,
{
    let input = host.read_input()?;

    match input {
        Some(input) => {
            *inbox_is_empty = false;
            Ok(InputResult::parse(
                input,
                smart_rollup_address,
                tezos_contracts,
                parsing_context,
                enable_fa_deposits,
            ))
        }
        None => Ok(InputResult::NoInput),
    }
}

/// The InputHandler abstracts how the input is handled once it has been parsed.
pub trait InputHandler
where
    Self: Parsable + std::fmt::Debug,
{
    /// Abstracts the type used to store the inputs once handled
    type Inbox;

    fn handle_input<Host>(
        host: &mut Host,
        bk: &mut BlueprintKeyspaces<impl KeySpace>,
        input: Self,
        inbox_content: &mut Self::Inbox,
        common: &CommonConfig,
    ) -> anyhow::Result<()>
    where
        Host: HostReveal;

    fn handle_deposit<Host>(
        host: &mut Host,
        bk: &mut BlueprintKeyspaces<impl KeySpace>,
        deposit: Deposit,
        inbox_content: &mut Self::Inbox,
        common: &CommonConfig,
    ) -> anyhow::Result<()>
    where
        Host: HostReveal;

    fn handle_fa_deposit<Host>(
        host: &mut Host,
        bk: &mut BlueprintKeyspaces<impl KeySpace>,
        fa_deposit: FaDeposit,
        inbox_content: &mut Self::Inbox,
        common: &CommonConfig,
    ) -> anyhow::Result<()>
    where
        Host: HostReveal;
}

impl InputHandler for ProxyInput {
    // In case of the proxy, the Inbox is unchanged: we keep the InboxContent as
    // everything is doable in a single kernel_run.
    type Inbox = ProxyInboxContent;

    fn handle_input<Host>(
        _: &mut Host,
        bk: &mut BlueprintKeyspaces<impl KeySpace>,
        input: Self,
        inbox_content: &mut Self::Inbox,
        _common_config: &CommonConfig,
    ) -> anyhow::Result<()> {
        match input {
            Self::SimpleTransaction(tx) => inbox_content
                .transactions
                .push(TezosXTransaction::Ethereum(tx)),
            Self::NewChunkedTransaction {
                tx_hash,
                num_chunks,
                chunk_hashes,
            } => create_chunked_transaction(
                bk.base_mut(),
                &tx_hash,
                num_chunks,
                chunk_hashes,
            )?,
            Self::TransactionChunk {
                tx_hash,
                i,
                chunk_hash,
                data,
            } => {
                if let Some(tx) =
                    handle_transaction_chunk(bk.base_mut(), tx_hash, i, chunk_hash, data)?
                {
                    inbox_content.transactions.push(tx.into())
                }
            }
        }
        Ok(())
    }

    fn handle_deposit<Host>(
        host: &mut Host,
        _bk: &mut BlueprintKeyspaces<impl KeySpace>,
        deposit: Deposit,
        inbox_content: &mut Self::Inbox,
        _common_config: &CommonConfig,
    ) -> anyhow::Result<()>
    where
        Host: HostReveal,
    {
        inbox_content
            .transactions
            .push(handle_deposit(host, deposit));
        Ok(())
    }

    #[cfg_attr(feature = "benchmark", inline(never))]
    fn handle_fa_deposit<Host>(
        host: &mut Host,
        _bk: &mut BlueprintKeyspaces<impl KeySpace>,
        fa_deposit: FaDeposit,
        inbox_content: &mut Self::Inbox,
        _common_config: &CommonConfig,
    ) -> anyhow::Result<()>
    where
        Host: HostReveal,
    {
        inbox_content
            .transactions
            .push(handle_fa_deposit(host, fa_deposit));
        Ok(())
    }
}

fn handle_blueprint_chunk(
    base: &mut impl KeySpace,
    blueprint: UnsignedSequencerBlueprint,
) -> anyhow::Result<()> {
    log!(Benchmarking, "Handling a blueprint input");
    log!(
        Debug,
        "Storing chunk {} of sequencer blueprint number {}",
        blueprint.chunk_index,
        blueprint.number
    );
    store_sequencer_blueprint(base, blueprint).map_err(Error::into)
}

impl InputHandler for SequencerInput {
    // For the sequencer, inputs are stored directly in the storage. The delayed
    // inbox represents part of the storage, but `Unit` would also be enough as
    // there is nothing to return in the end.
    type Inbox = DelayedInbox;

    fn handle_input<Host>(
        host: &mut Host,
        bk: &mut BlueprintKeyspaces<impl KeySpace>,
        input: Self,
        delayed_inbox: &mut Self::Inbox,
        common: &CommonConfig,
    ) -> anyhow::Result<()>
    where
        Host: HostReveal,
    {
        log!(Debug, "Handling input in sequencer mode: {:?}", input);
        match input {
            Self::DelayedInput(tx) => {
                let previous_timestamp = read_last_info_per_level_timestamp(bk.base())?;
                let level = read_l1_level(bk.base())?;
                log!(Benchmarking, "Handling a delayed input");
                delayed_inbox.save_transaction(
                    bk,
                    TezosXTransaction::Ethereum(tx),
                    previous_timestamp,
                    level,
                    common,
                )
            }
            Self::SequencerBlueprint(SequencerBlueprint(seq_blueprint)) => {
                handle_blueprint_chunk(bk.base_mut(), seq_blueprint)
            }
            Self::SequencerBlueprint(
                InvalidNumberOfChunks | InvalidSignature | InvalidNumber | Unparsable,
            ) => {
                log!(Debug, "Sequencer blueprint refused because: {:?}", input);
                Ok(())
            }
            Self::DalSlotImportSignals(DalSlotImportSignals {
                signals,
                signature: _,
            }) => {
                log!(Debug, "Importing {} DAL signals", &signals.0.len());
                let params = host.reveal_dal_parameters();
                let slot_size = params.slot_size;
                let page_size = params.page_size;
                let next_blueprint_number: U256 =
                    read_next_blueprint_number(bk.common_world_state())?;
                let base = bk.base_mut();
                for signal in signals.0.iter() {
                    let published_level = signal.published_level;
                    let slot_indices = &signal.slot_indices;
                    for slot_index in slot_indices.0.iter() {
                        log!(
                            Debug,
                            "Handling a signal for slot index {} and published_level {}",
                            slot_index,
                            published_level
                        );
                        if let Some(unsigned_seq_blueprints) =
                            fetch_and_parse_sequencer_blueprint_from_dal(
                                host,
                                slot_size,
                                page_size,
                                &next_blueprint_number,
                                *slot_index,
                                published_level,
                            )
                        {
                            log!(
                                Debug,
                                "DAL slot is a blueprint of {} chunks",
                                unsigned_seq_blueprints.len()
                            );
                            for chunk in unsigned_seq_blueprints {
                                handle_blueprint_chunk(base, chunk)?
                            }
                        }
                    }
                }
                Ok(())
            }
        }
    }

    fn handle_deposit<Host>(
        host: &mut Host,
        bk: &mut BlueprintKeyspaces<impl KeySpace>,
        deposit: Deposit,
        delayed_inbox: &mut Self::Inbox,
        common: &CommonConfig,
    ) -> anyhow::Result<()>
    where
        Host: HostReveal,
    {
        let previous_timestamp = read_last_info_per_level_timestamp(bk.base())?;
        let level = read_l1_level(bk.base())?;
        let tx = handle_deposit(host, deposit);
        delayed_inbox.save_transaction(bk, tx, previous_timestamp, level, common)
    }

    #[cfg_attr(feature = "benchmark", inline(never))]
    fn handle_fa_deposit<Host>(
        host: &mut Host,
        bk: &mut BlueprintKeyspaces<impl KeySpace>,
        fa_deposit: FaDeposit,
        delayed_inbox: &mut Self::Inbox,
        common: &CommonConfig,
    ) -> anyhow::Result<()>
    where
        Host: HostReveal,
    {
        let previous_timestamp = read_last_info_per_level_timestamp(bk.base())?;
        let level = read_l1_level(bk.base())?;
        let tx = handle_fa_deposit(host, fa_deposit);
        delayed_inbox.save_transaction(bk, tx, previous_timestamp, level, common)
    }
}

fn handle_transaction_chunk(
    base: &mut impl KeySpace,
    tx_hash: TransactionHash,
    i: u16,
    chunk_hash: TransactionHash,
    data: Vec<u8>,
) -> Result<Option<Transaction>, ChunkedTransactionError> {
    // If the number of chunks doesn't exist in the storage, the chunked
    // transaction wasn't created, so the chunk is ignored.
    let Some(num_chunks) = chunked_transaction_num_chunks(base, &tx_hash)? else {
        log!(
            Info,
            "Ignoring chunk {} of unknown transaction {}",
            i,
            hex::encode(tx_hash)
        );
        return Ok(None);
    };
    // Checks that the transaction is not out of bounds.
    if i >= num_chunks {
        return Ok(None);
    }
    // Check if the chunk hash is part of the announced chunked hashes.
    let chunked_transaction_key = chunked_transaction_key(&tx_hash)?;
    if !chunked_transaction_hash_exists(base, &chunked_transaction_key, &chunk_hash)? {
        return Ok(None);
    }
    // Sanity check to verify that the transaction chunk uses the maximum
    // space capacity allowed.
    if i != num_chunks - 1 && data.len() < MAX_SIZE_PER_CHUNK {
        remove_chunked_transaction(base, &tx_hash)?;
        return Ok(None);
    };
    // When the transaction is stored in the storage, it returns the full transaction
    // if `data` was the missing chunk.
    if let Some(data) = store_transaction_chunk(base, &tx_hash, num_chunks, i, data)? {
        let full_data_hash: [u8; TRANSACTION_HASH_SIZE] = Keccak256::digest(&data).into();
        if full_data_hash == tx_hash {
            if let Ok(tx) = EthereumTransactionCommon::from_bytes(&data) {
                let content = TransactionContent::Ethereum(tx);
                return Ok(Some(Transaction { tx_hash, content }));
            }
        }
    }
    Ok(None)
}

fn handle_deposit(host: &mut impl HostReveal, deposit: Deposit) -> TezosXTransaction {
    let seed = host.reveal_metadata().raw_rollup_address;
    let tx_hash = deposit.hash(&seed).into();
    Transaction {
        tx_hash,
        content: TransactionContent::Deposit(deposit),
    }
    .into()
}

#[cfg_attr(feature = "benchmark", inline(never))]
fn handle_fa_deposit(
    host: &mut impl HostReveal,
    fa_deposit: FaDeposit,
) -> TezosXTransaction {
    let seed = host.reveal_metadata().raw_rollup_address;
    let tx_hash = fa_deposit.hash(&seed).into();
    Transaction {
        tx_hash,
        content: TransactionContent::FaDeposit(fa_deposit),
    }
    .into()
}

fn force_kernel_upgrade(
    host: &mut impl HostReveal,
    base: &mut impl KeySpace,
    kernel: &mut impl KeySpace,
) -> Result<(), KernelUpgradeError> {
    match upgrade::read_kernel_upgrade(base)? {
        Some(kernel_upgrade) => {
            let current_timestamp = read_last_info_per_level_timestamp(base)?.i64();
            let activation_timestamp = kernel_upgrade.activation_timestamp.i64();

            if current_timestamp >= (activation_timestamp + 86400i64) {
                // If the kernel upgrade still exist 1 day after it was supposed
                // to be activated. It is possible to force its execution.
                upgrade::upgrade(host, base, kernel, kernel_upgrade.preimage_hash)?
            };
            Ok(())
        }
        None => Ok(()),
    }
}

/// Import DAL slots based on protocol attestation information.
/// This is called when processing DalAttestedSlots internal messages.
fn import_dal_attested_slots<Host>(
    host: &mut Host,
    bk: &mut BlueprintKeyspaces<impl KeySpace>,
    published_level: i32,
    slot_size: u64,
    page_size: u64,
    slot_indices: &[u8],
) -> anyhow::Result<()>
where
    Host: StorageV1 + HostReveal,
{
    // Skip if there are no attested slots
    if slot_indices.is_empty() {
        return Ok(());
    }

    let next_blueprint_number: U256 =
        read_next_blueprint_number(bk.common_world_state())?;
    let base = bk.base_mut();

    log!(
        Debug,
        "Importing {} DAL attested slots for published level {}",
        slot_indices.len(),
        published_level
    );

    for slot_index in slot_indices {
        log!(
            Debug,
            "Importing DAL slot {} at published level {}",
            slot_index,
            published_level
        );

        if let Some(unsigned_seq_blueprints) =
            fetch_and_parse_sequencer_blueprint_from_dal(
                host,
                slot_size,
                page_size,
                &next_blueprint_number,
                *slot_index,
                published_level as u32,
            )
        {
            log!(
                Debug,
                "DAL slot {} successfully parsed as {} unsigned blueprint chunks",
                slot_index,
                unsigned_seq_blueprints.len()
            );
            for chunk in unsigned_seq_blueprints {
                if let Err(e) = handle_blueprint_chunk(base, chunk) {
                    log!(
                        Error,
                        "Failed to handle blueprint chunk from slot {}: {:?}",
                        slot_index,
                        e
                    );
                    return Err(e);
                }
            }
        }
    }

    Ok(())
}

pub fn handle_input<Host, Mode>(
    host: &mut Host,
    bk: &mut BlueprintKeyspaces<impl KeySpace>,
    input: Input<Mode>,
    inbox_content: &mut Mode::Inbox,
    common: &CommonConfig,
) -> anyhow::Result<()>
where
    Host: StorageV1 + HostReveal,
    Mode: Parsable + InputHandler,
{
    let base = bk.base_mut();
    match input {
        Input::ModeSpecific(input) => {
            Mode::handle_input(host, bk, input, inbox_content, common)?
        }
        Input::Upgrade(kernel_upgrade) => {
            store_kernel_upgrade(base, &kernel_upgrade, common)?
        }
        Input::SequencerUpgrade(sequencer_upgrade) => {
            store_sequencer_upgrade(bk, sequencer_upgrade, common)?
        }
        Input::RemoveSequencer => remove_sequencer(bk.common_world_state_mut()),
        Input::Info(info) => {
            // New inbox level detected, remove all previous events.
            clear_events(base)?;
            store_last_info_per_level_timestamp(base, info.info.predecessor_timestamp)?;
            store_l1_level(base, info.level)?
        }
        Input::Deposit((deposit, _chain_id)) => {
            Mode::handle_deposit(host, bk, deposit, inbox_content, common)?
        }
        Input::FaDeposit((fa_deposit, _chain_id)) => {
            Mode::handle_fa_deposit(host, bk, fa_deposit, inbox_content, common)?
        }
        Input::ForceKernelUpgrade => {
            let (base, kernel) = bk.base_and_kernel_mut();
            force_kernel_upgrade(host, base, kernel)?
        }
        Input::DalAttestedSlots {
            published_level,
            slot_size,
            page_size,
            slot_indices,
        } => {
            import_dal_attested_slots(
                host,
                bk,
                published_level,
                slot_size,
                page_size,
                &slot_indices,
            )?;
        }
    }
    Ok(())
}

enum ReadStatus {
    FinishedIgnore,
    FinishedRead,
    Ongoing,
    Simulation,
}

fn read_and_dispatch_input<Host, Mode>(
    host: &mut Host,
    bk: &mut BlueprintKeyspaces<impl KeySpace>,
    smart_rollup_address: [u8; 20],
    common: &CommonConfig,
    parsing_context: &mut Mode::Context,
    inbox_is_empty: &mut bool,
    res: &mut Mode::Inbox,
) -> anyhow::Result<ReadStatus>
where
    Host: StorageV1 + HostReveal + WasmHost,
    Mode: Parsable + InputHandler,
{
    let input: InputResult<Mode> = read_input(
        host,
        smart_rollup_address,
        &common.tezos_contracts,
        inbox_is_empty,
        parsing_context,
        common.enable_fa_bridge,
    )?;
    match input {
        InputResult::NoInput => {
            if *inbox_is_empty {
                // If `inbox_is_empty` is true, that means we haven't see
                // any input in the current call of `read_inbox`. Therefore,
                // the inbox of this level has already been consumed.
                log!(Debug, "Inbox is empty, moving to stage 2.");
                Ok(ReadStatus::FinishedIgnore)
            } else {
                // If it's a `NoInput` and `inbox_is_empty` is false, we
                // have simply reached the end of the inbox.
                log!(Debug, "Reaching end of inbox.");
                Ok(ReadStatus::FinishedRead)
            }
        }
        InputResult::Unparsable => Ok(ReadStatus::Ongoing),
        InputResult::Simulation => Ok(ReadStatus::Simulation),
        InputResult::Input(input) => {
            handle_input(host, bk, input, res, common)?;
            Ok(ReadStatus::Ongoing)
        }
    }
}

pub fn read_proxy_inbox<Host>(
    host: &mut Host,
    bk: &mut BlueprintKeyspaces<impl KeySpace>,
    smart_rollup_address: [u8; 20],
    common: &CommonConfig,
) -> Result<Option<ProxyInboxContent>, anyhow::Error>
where
    Host: StorageV1 + HostReveal + WasmHost,
{
    let mut res = ProxyInboxContent {
        transactions: vec![],
    };
    // The mutable variable is used to retrieve the information of whether the
    // inbox was empty or not. As we consume all the inbox in one go, if the
    // variable remains true, that means that the inbox was already consumed
    // during this kernel run.
    let mut inbox_is_empty = true;
    loop {
        match read_and_dispatch_input::<Host, ProxyInput>(
            host,
            bk,
            smart_rollup_address,
            common,
            &mut (),
            &mut inbox_is_empty,
            &mut res,
        ) {
            Err(err) =>
            // If we failed to read or dispatch the input.
            // We allow ourselves to continue with the inbox consumption.
            // In order to make sure we can retrieve any kernel upgrade
            // present in the inbox.
            {
                log!(
                    Fatal,
                    "An input made `read_and_dispatch_input` fail, we ignore it ({:?})",
                    err
                )
            }
            Ok(ReadStatus::Ongoing) => (),
            Ok(ReadStatus::FinishedRead) => return Ok(Some(res)),
            Ok(ReadStatus::FinishedIgnore) => return Ok(None),
            // The EVM node no longer drives proxy mode, so no simulation
            // trigger reaches this loop.
            Ok(ReadStatus::Simulation) => return Ok(None),
        }
    }
}

/// The StageOne can yield with four possible states:
///
/// - Done: the inbox has been fully read during the current `kernel_run`
///
/// - Reboot: the inbox cannot been read further as there are not enough ticks
///   and needs a reboot before continuing. This is only supported in sequencer
///   mode as the inputs are stored directly in the process.
///
/// - Simulation: a simulation trigger was read from the inbox. Simulation
///   mode is started for the current `kernel_run`, which then finishes
///   immediately without entering stage two.
///
/// - Skipped: the inbox was empty during the current `kernel_run`, implying it
///   has been emptied during a previous `kernel_run` and the kernel is
///   currently processing blueprints. It prevents the automatic reboot after
///   completing the stage one to start the block production, and producing an
///   empty blueprint in proxy mode.
pub enum StageOneStatus {
    Done,
    Reboot,
    Simulation,
    Skipped,
}

pub fn read_sequencer_inbox<Host>(
    host: &mut Host,
    bk: &mut BlueprintKeyspaces<impl KeySpace>,
    smart_rollup_address: [u8; 20],
    config_common: &CommonConfig,
    config_sequencer: &mut SequencerConfig,
) -> Result<StageOneStatus, anyhow::Error>
where
    Host: StorageV1 + HostReveal + WasmHost,
{
    // The mutable variable is used to retrieve the information of whether the
    // inbox was empty or not. As we consume all the inbox in one go, if the
    // variable remains true, that means that the inbox was already consumed
    // during this kernel run.
    let mut inbox_is_empty = true;
    let next_blueprint_number: U256 =
        read_next_blueprint_number(bk.common_world_state())?;
    let experimental_features = ExperimentalFeatures::read_from_storage(bk.base());
    let (legacy_dal_signals_disabled, dal_publishers_whitelist) = (
        crate::storage::is_legacy_dal_signals_disabled(bk.base()),
        crate::storage::read_dal_publishers_whitelist(bk.base()).unwrap_or_default(),
    );
    let maximum_allowed_ticks = config_common.maximum_allowed_ticks;
    let mut parsing_context = SequencerParsingContext {
        sequencer: config_sequencer.sequencer.clone(),
        delayed_bridge: config_sequencer.delayed_bridge.clone(),
        allocated_ticks: maximum_allowed_ticks
            .saturating_sub(TICKS_FOR_BLUEPRINT_INTERCEPT),
        dal_configuration: config_sequencer.dal.clone(),
        buffer_transaction_chunks: None,
        next_blueprint_number,
        experimental_features,
        legacy_dal_signals_disabled,
        dal_publishers_whitelist,
    };
    loop {
        // Checks there will be enough ticks to handle at least another chunk of
        // full size. If it is not the case, asks for reboot.
        if parsing_context.allocated_ticks < maximum_ticks_for_sequencer_chunk() {
            log!(
                Benchmarking,
                "Estimated ticks: {}",
                maximum_allowed_ticks.saturating_sub(parsing_context.allocated_ticks)
            );
            return Ok(StageOneStatus::Reboot);
        };
        match read_and_dispatch_input::<Host, SequencerInput>(
            host,
            bk,
            smart_rollup_address,
            config_common,
            &mut parsing_context,
            &mut inbox_is_empty,
            &mut config_sequencer.delayed_inbox,
        ) {
            Err(err) =>
            // If we failed to read or dispatch the input.
            // We allow ourselves to continue with the inbox consumption.
            // In order to make sure we can retrieve any kernel upgrade
            // present in the inbox.
            {
                log!(
                    Fatal,
                    "An input made `read_and_dispatch_input` fail, we ignore it ({:?})",
                    err
                )
            }
            Ok(ReadStatus::Ongoing) => (),
            Ok(ReadStatus::FinishedRead) => {
                log!(
                    Benchmarking,
                    "Estimated ticks: {}",
                    maximum_allowed_ticks.saturating_sub(parsing_context.allocated_ticks)
                );
                return Ok(StageOneStatus::Done);
            }
            Ok(ReadStatus::FinishedIgnore) => return Ok(StageOneStatus::Skipped),
            Ok(ReadStatus::Simulation) => {
                return Ok(StageOneStatus::Simulation);
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::load_keyspaces;

    use crate::blueprint_storage::{
        blueprint_exists, store_current_block_header, BlockHeader, BlueprintHeader,
        ChainHeader, EVMBlockHeader,
    };
    use crate::configuration::TezosContracts;
    use crate::dal::tests::{chunk_blueprint, dummy_big_blueprint, prepare_dal_slot};
    use crate::dal_slot_import_signal::{
        DalSlotIndicesList, DalSlotIndicesOfLevel, UnsignedDalSlotSignals,
    };
    use crate::parsing::RollupType;
    use crate::storage::*;
    use crate::tick_model::constants::MAX_ALLOWED_TICKS;
    use crate::transaction::TransactionContent::Ethereum;
    use crate::upgrade::SequencerUpgrade;
    use primitive_types::{H160, U256};
    use rlp::Encodable;
    use std::fmt::Write;
    use tezos_crypto_rs::hash::SmartRollupHash;
    use tezos_crypto_rs::hash::UnknownSignature;
    use tezos_crypto_rs::hash::{ContractKt1Hash, HashTrait, SecretKeyEd25519};
    use tezos_data_encoding::types::Bytes;
    use tezos_ethereum::transaction::TRANSACTION_HASH_SIZE;
    use tezos_evm_runtime::runtime::MockKernelHost;
    use tezos_evm_runtime::runtime_keyspaces::RuntimeKeyspaces;
    use tezos_protocol::contract::Contract;
    use tezos_smart_rollup_core::PREIMAGE_HASH_SIZE;
    use tezos_smart_rollup_encoding::inbox::ExternalMessageFrame;
    use tezos_smart_rollup_encoding::michelson::{MichelsonBytes, MichelsonOr};
    use tezos_smart_rollup_encoding::public_key::PublicKey;
    use tezos_smart_rollup_encoding::public_key_hash::PublicKeyHash;
    use tezos_smart_rollup_encoding::smart_rollup::SmartRollupAddress;
    use tezos_smart_rollup_encoding::timestamp::Timestamp;
    use tezos_smart_rollup_host::path::RefPath;
    use tezos_smart_rollup_mock::{MockHost, TransferMetadata};

    const SMART_ROLLUP_ADDRESS: [u8; 20] = [
        20, 19, 18, 17, 16, 15, 14, 13, 12, 11, 10, 9, 8, 7, 6, 5, 4, 3, 2, 1,
    ];

    const ZERO_TX_HASH: TransactionHash = [0; TRANSACTION_HASH_SIZE];

    fn smart_rollup_address() -> SmartRollupAddress {
        SmartRollupAddress::new(
            SmartRollupHash::try_from_bytes(&SMART_ROLLUP_ADDRESS).unwrap(),
        )
    }

    fn input_to_bytes(
        smart_rollup_address: [u8; 20],
        input: Input<ProxyInput>,
    ) -> Vec<u8> {
        let mut buffer = Vec::new();
        // Targetted framing protocol
        buffer.push(0);
        buffer.extend_from_slice(&smart_rollup_address);
        match input {
            Input::ModeSpecific(ProxyInput::SimpleTransaction(tx)) => {
                // Simple transaction tag
                buffer.push(0);
                buffer.extend_from_slice(&tx.tx_hash);
                let mut tx_bytes = match tx.content {
                    Ethereum(tx) => tx.into(),
                    _ => panic!(
                        "Simple transaction can contain only ethereum transactions"
                    ),
                };

                buffer.append(&mut tx_bytes)
            }
            Input::ModeSpecific(ProxyInput::NewChunkedTransaction {
                tx_hash,
                num_chunks,
                chunk_hashes,
            }) => {
                // New chunked transaction tag
                buffer.push(1);
                buffer.extend_from_slice(&tx_hash);
                buffer.extend_from_slice(&u16::to_le_bytes(num_chunks));
                for chunk_hash in chunk_hashes.iter() {
                    buffer.extend_from_slice(chunk_hash)
                }
            }
            Input::ModeSpecific(ProxyInput::TransactionChunk {
                tx_hash,
                i,
                chunk_hash,
                data,
            }) => {
                // Transaction chunk tag
                buffer.push(2);
                buffer.extend_from_slice(&tx_hash);
                buffer.extend_from_slice(&u16::to_le_bytes(i));
                buffer.extend_from_slice(&chunk_hash);
                buffer.extend_from_slice(&data);
            }
            _ => (),
        };
        buffer
    }

    fn make_chunked_transactions(
        tx_hash: TransactionHash,
        data: Vec<u8>,
    ) -> Vec<Input<ProxyInput>> {
        let mut chunk_hashes = vec![];
        let mut chunks: Vec<Input<ProxyInput>> = data
            .chunks(MAX_SIZE_PER_CHUNK)
            .enumerate()
            .map(|(i, bytes)| {
                let data = bytes.to_vec();
                let chunk_hash = Keccak256::digest(&data).into();
                chunk_hashes.push(chunk_hash);
                Input::ModeSpecific(ProxyInput::TransactionChunk {
                    tx_hash,
                    i: i as u16,
                    chunk_hash,
                    data,
                })
            })
            .collect();
        let number_of_chunks = chunks.len() as u16;

        let new_chunked_transaction =
            Input::ModeSpecific(ProxyInput::NewChunkedTransaction {
                tx_hash,
                num_chunks: number_of_chunks,
                chunk_hashes,
            });

        let mut buffer = Vec::new();
        buffer.push(new_chunked_transaction);
        buffer.append(&mut chunks);
        buffer
    }

    fn large_transaction() -> (Vec<u8>, EthereumTransactionCommon) {
        let data: Vec<u8> = hex::decode(["f917e180843b9aca0082520894b53dc01974176e5dff2298c5a94343c2585e3c548a021dfe1f5c5363780000b91770".to_string(), "a".repeat(12_000), "820a96a07fd9567a72223bbc8f70bd2b42011339b61044d16b5a2233534db8ca01f3e57aa03ea489c4bb2b2b52f3c1a18966881114767654c9ab61d46b1fbff78a498043c2".to_string()].join("")).unwrap();
        let tx = EthereumTransactionCommon::from_bytes(&data).unwrap();
        (data, tx)
    }

    #[test]
    fn parse_valid_simple_transaction() {
        let mut host = MockKernelHost::default();
        let mut bk = load_keyspaces(&mut host).unwrap();

        let tx_bytes = &hex::decode("f86d80843b9aca00825208940b52d4d3be5d18a7ab5e4476a2f5382bbf2b38d888016345785d8a000080820a95a0d9ef1298c18c88604e3f08e14907a17dfa81b1dc6b37948abe189d8db5cb8a43a06fc7040a71d71d3cb74bd05ead7046b10668ad255da60391c017eea31555f156").unwrap();
        let tx = EthereumTransactionCommon::from_bytes(tx_bytes).unwrap();
        let tx_hash = Keccak256::digest(tx_bytes).into();
        let input =
            Input::ModeSpecific(ProxyInput::SimpleTransaction(Box::new(Transaction {
                tx_hash,
                content: Ethereum(tx.clone()),
            })));

        host.host
            .add_external(Bytes::from(input_to_bytes(SMART_ROLLUP_ADDRESS, input)));
        let inbox_content = read_proxy_inbox(
            &mut host,
            &mut bk,
            SMART_ROLLUP_ADDRESS,
            &CommonConfig::default(),
        )
        .unwrap()
        .unwrap();
        let expected_transactions = vec![Transaction {
            tx_hash,
            content: Ethereum(tx),
        }
        .into()];
        assert_eq!(inbox_content.transactions, expected_transactions);
    }

    #[test]
    fn parse_valid_chunked_transaction() {
        let address = smart_rollup_address();
        let mut host = MockKernelHost::init(MockHost::with_address(&address));
        let mut bk = load_keyspaces(&mut host).unwrap();

        let (data, tx) = large_transaction();
        let tx_hash: [u8; TRANSACTION_HASH_SIZE] = Keccak256::digest(data.clone()).into();

        let inputs = make_chunked_transactions(tx_hash, data);

        for input in inputs {
            host.host
                .add_external(Bytes::from(input_to_bytes(SMART_ROLLUP_ADDRESS, input)))
        }

        let (host, bk) = (&mut host, &mut bk);
        let inbox_content =
            read_proxy_inbox(host, bk, SMART_ROLLUP_ADDRESS, &CommonConfig::default())
                .unwrap()
                .unwrap();
        let expected_transactions = vec![Transaction {
            tx_hash,
            content: Ethereum(tx),
        }
        .into()];
        assert_eq!(inbox_content.transactions, expected_transactions);
    }

    #[test]
    fn parse_valid_kernel_upgrade() {
        let mut host = MockKernelHost::default();
        let mut bk = load_keyspaces(&mut host).unwrap();

        // Prepare the upgrade's payload
        let preimage_hash: [u8; PREIMAGE_HASH_SIZE] = hex::decode(
            "004b28109df802cb1885ab29461bc1b410057a9f3a848d122ac7a742351a3a1f4e",
        )
        .unwrap()
        .try_into()
        .unwrap();
        let activation_timestamp = Timestamp::from(0i64);

        let kernel_upgrade = KernelUpgrade {
            preimage_hash,
            activation_timestamp,
        };
        let kernel_upgrade_payload = kernel_upgrade.rlp_bytes().to_vec();

        // Create a transfer from the bridge contract, that act as the
        // dictator (or administrator).
        let source =
            PublicKeyHash::from_b58check("tz1NiaviJwtMbpEcNqSP6neeoBYj8Brb3QPv").unwrap();
        let contract =
            Contract::from_b58check("KT1HJphVV3LUxqZnc7YSH6Zdfd3up1DjLqZv").unwrap();
        let sender = match contract {
            Contract::Originated(kt1) => kt1,
            _ => panic!("The contract must be a KT1"),
        };
        let payload: RollupType =
            MichelsonOr::Right(MichelsonBytes(kernel_upgrade_payload));

        let transfer_metadata = TransferMetadata::new(sender.clone(), source);
        host.host.add_transfer(payload, &transfer_metadata);
        let (host, bk) = (&mut host, &mut bk);
        let _inbox_content = read_proxy_inbox(
            host,
            bk,
            [0; 20],
            &CommonConfig {
                tezos_contracts: TezosContracts {
                    ticketer: None,
                    admin: Some(sender),
                    sequencer_governance: None,
                    kernel_governance: None,
                    kernel_security_governance: None,
                },
                ..CommonConfig::default()
            },
        )
        .unwrap()
        .unwrap();
        let expected_upgrade = Some(KernelUpgrade {
            preimage_hash,
            activation_timestamp,
        });

        let stored_kernel_upgrade =
            crate::upgrade::read_kernel_upgrade(bk.base()).unwrap();
        assert_eq!(stored_kernel_upgrade, expected_upgrade);
    }

    #[test]
    // Assert that trying to create a chunked transaction has no impact. Only
    // the first `NewChunkedTransaction` should be considered.
    fn recreate_chunked_transaction() {
        let mut host = MockKernelHost::default();
        let mut bk = load_keyspaces(&mut host).unwrap();

        let chunk_hashes = vec![[1; TRANSACTION_HASH_SIZE], [2; TRANSACTION_HASH_SIZE]];
        let tx_hash = [0; TRANSACTION_HASH_SIZE];
        let new_chunk1 = Input::ModeSpecific(ProxyInput::NewChunkedTransaction {
            tx_hash,
            num_chunks: 2,
            chunk_hashes: chunk_hashes.clone(),
        });
        let new_chunk2 = Input::ModeSpecific(ProxyInput::NewChunkedTransaction {
            tx_hash,
            num_chunks: 42,
            chunk_hashes,
        });

        host.host.add_external(Bytes::from(input_to_bytes(
            SMART_ROLLUP_ADDRESS,
            new_chunk1,
        )));
        host.host.add_external(Bytes::from(input_to_bytes(
            SMART_ROLLUP_ADDRESS,
            new_chunk2,
        )));

        let (host, bk) = (&mut host, &mut bk);
        let _inbox_content =
            read_proxy_inbox(host, bk, SMART_ROLLUP_ADDRESS, &CommonConfig::default())
                .unwrap();

        let num_chunks = chunked_transaction_num_chunks(bk.base(), &tx_hash)
            .unwrap()
            .expect("The number of chunks should exist");
        // Only the first `NewChunkedTransaction` should be considered.
        assert_eq!(num_chunks, 2);
    }

    #[test]
    // Assert that an out of bound chunk is simply ignored and does
    // not make the kernel fail.
    fn out_of_bound_chunk_is_ignored() {
        let mut host = MockKernelHost::default();
        let mut bk = load_keyspaces(&mut host).unwrap();

        let (data, _tx) = large_transaction();
        let tx_hash = ZERO_TX_HASH;

        let mut inputs = make_chunked_transactions(tx_hash, data);
        let new_chunk = inputs.remove(0);
        let chunk = inputs.remove(0);

        // Announce a chunked transaction.
        host.host
            .add_external(Bytes::from(input_to_bytes(SMART_ROLLUP_ADDRESS, new_chunk)));

        // Give a chunk with an invalid `i`.
        let out_of_bound_i = 42;
        let chunk = match chunk {
            Input::ModeSpecific(ProxyInput::TransactionChunk {
                tx_hash,
                i: _,
                chunk_hash,
                data,
            }) => Input::ModeSpecific(ProxyInput::TransactionChunk {
                tx_hash,
                i: out_of_bound_i,
                chunk_hash,
                data,
            }),
            _ => panic!("Expected a transaction chunk"),
        };
        host.host
            .add_external(Bytes::from(input_to_bytes(SMART_ROLLUP_ADDRESS, chunk)));

        let (host, bk) = (&mut host, &mut bk);
        let _inbox_content =
            read_proxy_inbox(host, bk, SMART_ROLLUP_ADDRESS, &CommonConfig::default())
                .unwrap();

        // The out of bounds chunk should not exist.
        let chunked_transaction_key = chunked_transaction_key(&tx_hash).unwrap();
        let transaction_chunk_key =
            transaction_chunk_key(&chunked_transaction_key, out_of_bound_i).unwrap();
        if read_transaction_chunk_data(bk.base(), &transaction_chunk_key).is_some() {
            panic!("The chunk should not exist in the storage")
        }
    }

    #[test]
    // Assert that an unknown chunk is simply ignored and does
    // not make the kernel fail.
    fn unknown_chunk_is_ignored() {
        let mut host = MockKernelHost::default();
        let mut bk = load_keyspaces(&mut host).unwrap();

        let (data, _tx) = large_transaction();
        let tx_hash = ZERO_TX_HASH;

        let mut inputs = make_chunked_transactions(tx_hash, data);
        let chunk = inputs.remove(1);

        // Extract the index of the non existing chunked transaction.
        let index = match chunk {
            Input::ModeSpecific(ProxyInput::TransactionChunk { i, .. }) => i,
            _ => panic!("Expected a transaction chunk"),
        };

        host.host
            .add_external(Bytes::from(input_to_bytes(SMART_ROLLUP_ADDRESS, chunk)));

        let (host, bk) = (&mut host, &mut bk);
        let _inbox_content =
            read_proxy_inbox(host, bk, SMART_ROLLUP_ADDRESS, &CommonConfig::default())
                .unwrap();

        // The unknown chunk should not exist.
        let chunked_transaction_key = chunked_transaction_key(&tx_hash).unwrap();
        let transaction_chunk_key =
            transaction_chunk_key(&chunked_transaction_key, index).unwrap();
        if read_transaction_chunk_data(bk.base(), &transaction_chunk_key).is_some() {
            panic!("The chunk should not exist in the storage")
        }
    }

    #[test]
    // A non-last chunk below `MAX_SIZE_PER_CHUNK` drops the announcement, and
    // the later chunks of the transaction are ignored.
    fn short_non_last_chunk_drops_the_announcement() {
        let mut host = MockKernelHost::default();
        let mut bk = load_keyspaces(&mut host).unwrap();

        let tx_hash = ZERO_TX_HASH;
        let short_data = vec![1u8; MAX_SIZE_PER_CHUNK - 1];
        let short_hash: TransactionHash = Keccak256::digest(&short_data).into();
        let full_data = vec![2u8; MAX_SIZE_PER_CHUNK];
        let full_hash: TransactionHash = Keccak256::digest(&full_data).into();
        let inputs = [
            Input::ModeSpecific(ProxyInput::NewChunkedTransaction {
                tx_hash,
                num_chunks: 3,
                chunk_hashes: vec![short_hash, full_hash, [3; TRANSACTION_HASH_SIZE]],
            }),
            Input::ModeSpecific(ProxyInput::TransactionChunk {
                tx_hash,
                i: 0,
                chunk_hash: short_hash,
                data: short_data,
            }),
            Input::ModeSpecific(ProxyInput::TransactionChunk {
                tx_hash,
                i: 1,
                chunk_hash: full_hash,
                data: full_data,
            }),
        ];
        for input in inputs {
            host.host
                .add_external(Bytes::from(input_to_bytes(SMART_ROLLUP_ADDRESS, input)));
        }

        let (host, bk) = (&mut host, &mut bk);
        let inbox_content =
            read_proxy_inbox(host, bk, SMART_ROLLUP_ADDRESS, &CommonConfig::default())
                .unwrap()
                .unwrap();
        assert_eq!(
            inbox_content,
            ProxyInboxContent {
                transactions: vec![],
            }
        );

        // Nothing is left under the transaction, chunk 1 included.
        let chunked_transaction_key = chunked_transaction_key(&tx_hash).unwrap();
        assert_eq!(
            chunked_transaction_num_chunks(bk.base(), &tx_hash).unwrap(),
            None
        );
        assert!(!chunked_transaction_hash_exists(
            bk.base(),
            &chunked_transaction_key,
            &short_hash
        )
        .unwrap());
        for i in 0..3 {
            let transaction_chunk_key =
                transaction_chunk_key(&chunked_transaction_key, i).unwrap();
            assert_eq!(
                read_transaction_chunk_data(bk.base(), &transaction_chunk_key),
                None
            );
        }
    }

    #[test]
    // Assert that a transaction is marked as complete only when each chunk
    // is stored in the storage. That is, if a transaction chunk is sent twice,
    // it rewrites the chunk.
    //
    // This serves as a non-regression test, a previous optimization made unwanted
    // behavior for very little gain:
    //
    // Level 0:
    // - New chunk of size 2
    // - Chunk 0
    //
    // Level 1:
    // - New chunk of size 2 (ignored)
    // - Chunk 0
    // |--> Oh great! I have the two chunks for my transaction, it is then complete!
    // - Chunk 1
    // |--> Fails because the chunk is unknown
    fn transaction_is_complete_when_each_chunk_is_stored() {
        let mut host = MockKernelHost::default();
        let mut bk = load_keyspaces(&mut host).unwrap();

        let (data, tx) = large_transaction();
        let tx_hash: [u8; TRANSACTION_HASH_SIZE] = Keccak256::digest(data.clone()).into();

        let inputs = make_chunked_transactions(tx_hash, data);
        // The test works if there are 3 inputs: new chunked of size 2, first and second
        // chunks.
        assert_eq!(inputs.len(), 3);

        let new_chunk = inputs[0].clone();
        let chunk0 = inputs[1].clone();

        host.host
            .add_external(Bytes::from(input_to_bytes(SMART_ROLLUP_ADDRESS, new_chunk)));

        host.host
            .add_external(Bytes::from(input_to_bytes(SMART_ROLLUP_ADDRESS, chunk0)));

        let (host, bk) = (&mut host, &mut bk);
        let inbox_content =
            read_proxy_inbox(host, bk, SMART_ROLLUP_ADDRESS, &CommonConfig::default())
                .unwrap()
                .unwrap();
        assert_eq!(
            inbox_content,
            ProxyInboxContent {
                transactions: vec![],
            }
        );

        // On the next level, try to re-give the chunks, but this time in full:
        for input in inputs {
            host.host
                .add_external(Bytes::from(input_to_bytes(SMART_ROLLUP_ADDRESS, input)))
        }
        let inbox_content =
            read_proxy_inbox(host, bk, SMART_ROLLUP_ADDRESS, &CommonConfig::default())
                .unwrap()
                .unwrap();

        let expected_transactions = vec![Transaction {
            tx_hash,
            content: Ethereum(tx),
        }
        .into()];
        assert_eq!(inbox_content.transactions, expected_transactions);
    }

    #[test]
    // A reassembly started at the legacy root completes after the V69 move.
    fn chunked_transaction_survives_the_v69_migration() {
        use tezos_smart_rollup_host::path::{OwnedPath, RefPath};

        let mut host = MockKernelHost::default();

        let (data, tx) = large_transaction();
        let tx_hash: [u8; TRANSACTION_HASH_SIZE] = Keccak256::digest(data.clone()).into();
        let inputs = make_chunked_transactions(tx_hash, data);
        assert_eq!(inputs.len(), 3);

        let Input::ModeSpecific(ProxyInput::NewChunkedTransaction {
            num_chunks,
            chunk_hashes,
            ..
        }) = &inputs[0]
        else {
            panic!("Expected a new chunked transaction")
        };
        let Input::ModeSpecific(ProxyInput::TransactionChunk { data: chunk0, .. }) =
            &inputs[1]
        else {
            panic!("Expected a transaction chunk")
        };
        let mut rlp = rlp::RlpStream::new_list(chunk_hashes.len());
        for chunk_hash in chunk_hashes {
            rlp.append(&chunk_hash.as_slice());
        }
        let legacy = |suffix: &str| {
            OwnedPath::try_from(format!(
                "/chunked_transactions/{}{suffix}",
                hex::encode(tx_hash)
            ))
            .unwrap()
        };
        host.store_write_all(&legacy("/num_chunks"), &num_chunks.to_le_bytes())
            .unwrap();
        host.store_write_all(&legacy("/chunk_hashes"), &rlp.out())
            .unwrap();
        host.store_write_all(&legacy("/0"), chunk0).unwrap();

        host.store_write_all(
            &RefPath::assert_from(b"/base/storage_version"),
            &68u64.to_le_bytes(),
        )
        .unwrap();
        crate::migration::storage_migration(&mut host).unwrap();

        let mut bk = load_keyspaces(&mut host).unwrap();
        host.host.add_external(Bytes::from(input_to_bytes(
            SMART_ROLLUP_ADDRESS,
            inputs[2].clone(),
        )));
        let (host, bk) = (&mut host, &mut bk);
        let inbox_content =
            read_proxy_inbox(host, bk, SMART_ROLLUP_ADDRESS, &CommonConfig::default())
                .unwrap()
                .unwrap();

        let expected_transactions = vec![Transaction {
            tx_hash,
            content: Ethereum(tx),
        }
        .into()];
        assert_eq!(inbox_content.transactions, expected_transactions);
    }

    #[test]
    fn parse_valid_simple_transaction_framed() {
        // Don't use zero-hash for rollup here - as the long string of zeros is still valid under the previous
        // parsing. This won't happen in practice, though
        let address = smart_rollup_address();

        let mut host = MockKernelHost::init(MockHost::with_address(&address));
        let mut bk = load_keyspaces(&mut host).unwrap();

        let tx_bytes = &hex::decode("f86d80843b9aca00825208940b52d4d3be5d18a7ab5\
        e4476a2f5382bbf2b38d888016345785d8a000080820a95a0d9ef1298c18c88604e3f08e14907a17dfa81b1dc6b37948abe189d8db5cb8a43a06\
        fc7040a71d71d3cb74bd05ead7046b10668ad255da60391c017eea31555f156").unwrap();
        let tx_hash = Keccak256::digest(tx_bytes).into();
        let tx = EthereumTransactionCommon::from_bytes(tx_bytes).unwrap();

        let input =
            Input::ModeSpecific(ProxyInput::SimpleTransaction(Box::new(Transaction {
                tx_hash,
                content: Ethereum(tx.clone()),
            })));

        let mut buffer = Vec::new();
        match input {
            Input::ModeSpecific(ProxyInput::SimpleTransaction(tx)) => {
                // Simple transaction tag
                buffer.push(0);
                buffer.extend_from_slice(&tx.tx_hash);
                let mut tx_bytes = match tx.content {
                    Ethereum(tx) => tx.into(),
                    _ => panic!(
                        "Simple transaction can contain only ethereum transactions"
                    ),
                };

                buffer.append(&mut tx_bytes)
            }
            _ => unreachable!("Not tested"),
        };

        let framed = ExternalMessageFrame::Targetted {
            address,
            contents: buffer,
        };

        host.host.add_external(framed);

        let (host, bk) = (&mut host, &mut bk);
        let inbox_content =
            read_proxy_inbox(host, bk, SMART_ROLLUP_ADDRESS, &CommonConfig::default())
                .unwrap()
                .unwrap();
        let expected_transactions = vec![Transaction {
            tx_hash,
            content: Ethereum(tx),
        }
        .into()];
        assert_eq!(inbox_content.transactions, expected_transactions);
    }

    #[test]
    fn empty_inbox_returns_none() {
        let mut host = MockKernelHost::default();
        let mut bk = load_keyspaces(&mut host).unwrap();

        // Even reading the inbox with only the default elements returns
        // an empty inbox content. As we test in isolation there is nothing
        // in the inbox, we mock it by adding a single input.
        host.host.add_external(Bytes::from(vec![]));
        let (host, bk) = (&mut host, &mut bk);
        let inbox_content =
            read_proxy_inbox(host, bk, SMART_ROLLUP_ADDRESS, &CommonConfig::default())
                .unwrap();
        assert!(inbox_content.is_some());

        // Reading again the inbox returns no inbox content at all.
        let inbox_content =
            read_proxy_inbox(host, bk, SMART_ROLLUP_ADDRESS, &CommonConfig::default())
                .unwrap();
        assert!(inbox_content.is_none());
    }

    fn bytes_to_hex(bytes: &[u8]) -> String {
        bytes.iter().fold(String::new(), |mut acc, &b| {
            write!(acc, "{b:02x}").expect("Failed to write to string");
            acc
        })
    }

    #[test]
    fn rlp_encode_decode_dal_slot_signals_with_signature() {
        let signal_1 = DalSlotIndicesOfLevel {
            published_level: 100,
            slot_indices: DalSlotIndicesList(vec![1, 2, 3]),
        };
        let signal_2 = DalSlotIndicesOfLevel {
            published_level: 200,
            slot_indices: DalSlotIndicesList(vec![4, 2, 6]),
        };
        let signal_3 = DalSlotIndicesOfLevel {
            published_level: 100,
            slot_indices: DalSlotIndicesList(vec![10, 2, 5]),
        };

        let signals = UnsignedDalSlotSignals(vec![signal_1, signal_2, signal_3]);

        let signature = UnknownSignature::from_base58_check(
            "sigdGBG68q2vskMuac4AzyNb1xCJTfuU8MiMbQtmZLUCYydYrtTd5Lessn1EFLTDJzjXoYxRasZxXbx6tHnirbEJtikcMHt3"
        ).expect("signature decoding should work");

        let dal_slot_signal_list = DalSlotImportSignals { signals, signature };

        println!("Initial dal_slot_signal_list: {dal_slot_signal_list:?}");

        // Encode the structure
        let encoded = rlp::encode(&dal_slot_signal_list);
        let encoded_hex = bytes_to_hex(&encoded);

        println!("Encoded DAL slot signal (hex): {encoded_hex}");

        // Decode the structure
        let decoded: DalSlotImportSignals =
            rlp::decode(&encoded).expect("RLP decoding should succeed.");

        println!("Decoded dal_slot_signal_list: {decoded:?}");

        // Ensure that the encoded and decoded structures match
        assert_eq!(dal_slot_signal_list, decoded);
    }

    fn insert_blueprint_and_read_inbox(
        head_level: U256,
        sk: &SecretKeyEd25519,
        pk: &PublicKey,
        unsigned_blueprint: &UnsignedSequencerBlueprint,
    ) -> bool {
        // Prepare the host.
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let address = smart_rollup_address();
        let evm_block_header = EVMBlockHeader {
            hash: crate::block::GENESIS_PARENT_HASH,
            receipts_root: vec![],
            transactions_root: vec![],
        };
        store_current_block_header(
            rk.common_world_state_mut(),
            &BlockHeader {
                blueprint_header: BlueprintHeader {
                    number: head_level,
                    timestamp: 0.into(),
                },
                chain_header: ChainHeader::Eth(evm_block_header),
            },
        )
        .unwrap();
        drop(rk);
        let mut bk = load_keyspaces(&mut host).unwrap();

        // Prepare the blueprint.
        let mut blueprint_bytes =
            crate::parsing::tests::sequencer_signed_blueprint_chunk_bytes(
                unsigned_blueprint,
                sk.clone(),
            );
        blueprint_bytes.insert(0, 3);
        let framed = ExternalMessageFrame::Targetted {
            address: address.clone(),
            contents: blueprint_bytes,
        };
        // Add to the inbox.
        host.host.add_external(framed);
        // Consume the inbox
        let delayed_inbox = DelayedInbox::from_base(bk.base()).unwrap();
        let common = CommonConfig {
            tezos_contracts: TezosContracts::default(),
            maximum_allowed_ticks: MAX_ALLOWED_TICKS,
            enable_fa_bridge: false,
            evm_node_flag: false,
        };
        let mut seq = SequencerConfig {
            delayed_bridge: ContractKt1Hash::from_b58check(
                "KT18amZmM5W7qDWVt2pH6uj7sCEd3kbzLrHT",
            )
            .unwrap(),
            delayed_inbox: Box::new(delayed_inbox),
            sequencer: pk.clone(),
            dal: None,
            max_blueprint_lookahead_in_seconds: 100_000i64,
        };
        let (host, bk) = (&mut host, &mut bk);
        let _ = read_sequencer_inbox(host, bk, SMART_ROLLUP_ADDRESS, &common, &mut seq)
            .unwrap();

        // The blueprint was valid if it was stored in the storage.
        blueprint_exists(bk.base(), unsigned_blueprint.number).unwrap()
    }

    #[test]
    fn test_read_sequencer_inbox_blueprint_chunk() {
        let head_level: U256 = U256::from(6);

        // Pick a sequencer public key.
        let pk = PublicKey::from_b58check(
            "edpkv4NmL2YPe8eiVGXUDXmPQybD725ofKirTzGRxs1X9UmaG3voKw",
        )
        .unwrap();

        // This is the secret key associated to the sequencer key in
        // this test.
        let valid_sk = SecretKeyEd25519::from_base58_check(
            "edsk422LGdmDnai4Cya6csM6oFmgHpDQKUhatTURJRAY4h7NHNz9sz",
        )
        .unwrap();

        // Insert a valid blueprint chunk on level 7.
        let blueprint = UnsignedSequencerBlueprint {
            chunk: vec![],
            number: 7.into(),
            nb_chunks: 3,
            chunk_index: 0,
            chain_id: None,
        };
        let is_valid =
            insert_blueprint_and_read_inbox(head_level, &valid_sk, &pk, &blueprint);
        assert!(is_valid);

        // Insert a blueprint chunk on level 7 incorrectly signed.
        let invalid_sk = SecretKeyEd25519::from_base58_check(
            "edsk37VEgDUMt7wje8vxfao55y7JhiamjTbVM1xABSCamFgtcUqhdT",
        )
        .unwrap();
        let is_valid =
            insert_blueprint_and_read_inbox(head_level, &invalid_sk, &pk, &blueprint);
        assert!(!is_valid);

        // Insert a blueprint chunk on level 6.
        let is_valid = insert_blueprint_and_read_inbox(
            head_level,
            &valid_sk,
            &pk,
            &UnsignedSequencerBlueprint {
                number: 6.into(),
                ..blueprint.clone()
            },
        );
        assert!(!is_valid);

        // Insert a blueprint chunk on level 5.
        let is_valid = insert_blueprint_and_read_inbox(
            head_level,
            &valid_sk,
            &pk,
            &UnsignedSequencerBlueprint {
                number: 5.into(),
                ..blueprint
            },
        );
        assert!(!is_valid);
    }

    /// Tells if DAL blueprints 4 and 5 are stored when the live header is 4.
    fn dal_blueprints_stored_after_header_4(
        input: impl FnOnce(i32) -> Input<SequencerInput>,
    ) -> (bool, bool) {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        store_current_block_header(
            rk.common_world_state_mut(),
            &BlockHeader {
                blueprint_header: BlueprintHeader {
                    number: U256::from(4),
                    timestamp: 0.into(),
                },
                chain_header: ChainHeader::Eth(EVMBlockHeader::genesis_header()),
            },
        )
        .unwrap();
        drop(rk);
        let dal_parameters = host.reveal_dal_parameters();
        let published_level =
            (host.host.level() - dal_parameters.attestation_lag as u32) as i32;
        for (slot_index, number) in [(0u8, 4u64), (1, 5)] {
            let chunks = chunk_blueprint(dummy_big_blueprint(1), U256::from(number));
            prepare_dal_slot(&mut host, &chunks, published_level, slot_index);
        }
        let mut bk = load_keyspaces(&mut host).unwrap();
        let mut delayed_inbox = DelayedInbox::from_base(bk.base()).unwrap();
        let common = CommonConfig {
            tezos_contracts: TezosContracts::default(),
            maximum_allowed_ticks: MAX_ALLOWED_TICKS,
            enable_fa_bridge: false,
            evm_node_flag: false,
        };

        handle_input::<_, SequencerInput>(
            &mut host,
            &mut bk,
            input(published_level),
            &mut delayed_inbox,
            &common,
        )
        .unwrap();

        (
            blueprint_exists(bk.base(), U256::from(4)).unwrap(),
            blueprint_exists(bk.base(), U256::from(5)).unwrap(),
        )
    }

    /// A DAL import signal keeps only the chunks that follow the live header.
    #[test]
    fn dal_signal_keeps_the_blueprints_after_the_current_block_header() {
        let stored = dal_blueprints_stored_after_header_4(|published_level| {
            Input::ModeSpecific(SequencerInput::DalSlotImportSignals(
                DalSlotImportSignals {
                    signals: UnsignedDalSlotSignals(vec![DalSlotIndicesOfLevel {
                        published_level: published_level as u32,
                        slot_indices: DalSlotIndicesList(vec![0, 1]),
                    }]),
                    signature: UnknownSignature::from_base58_check(
                        "sigdGBG68q2vskMuac4AzyNb1xCJTfuU8MiMbQtmZLUCYydYrtTd5Lessn1EFLTDJzjXoYxRasZxXbx6tHnirbEJtikcMHt3",
                    )
                    .unwrap(),
                },
            ))
        });
        assert_eq!(stored, (false, true));
    }

    /// DAL attested slots keep only the chunks that follow the live header.
    #[test]
    fn dal_attested_slots_keep_the_blueprints_after_the_current_block_header() {
        let stored = dal_blueprints_stored_after_header_4(|published_level| {
            let params = MockKernelHost::default().reveal_dal_parameters();
            Input::DalAttestedSlots {
                published_level,
                slot_size: params.slot_size,
                page_size: params.page_size,
                slot_indices: vec![0, 1],
            }
        });
        assert_eq!(stored, (false, true));
    }

    /// A sequencer upgrade then a sequencer removal write and delete the live
    /// `/common_world_state` paths.
    #[test]
    fn sequencer_upgrade_and_removal_use_the_common_world_state() {
        let mut host = MockKernelHost::default();
        let mut bk = load_keyspaces(&mut host).unwrap();
        let mut inbox_content = ProxyInboxContent {
            transactions: vec![],
        };
        let common = CommonConfig::default();
        let upgrade = SequencerUpgrade {
            sequencer: PublicKey::from_b58check(
                "edpkuSLWfVU1Vq7Jg9FucPyKmma6otcMHac9zG4oU1KMHSTBpJuGQ2",
            )
            .unwrap(),
            pool_address: H160::from_low_u64_be(42),
            activation_timestamp: Timestamp::from(100i64),
        };
        let upgrade_path = RefPath::assert_from(b"/common_world_state/sequencer_upgrade");
        let sequencer_path = RefPath::assert_from(b"/common_world_state/sequencer");
        host.store_write_all(&sequencer_path, b"a sequencer key")
            .unwrap();

        handle_input::<_, ProxyInput>(
            &mut host,
            &mut bk,
            Input::SequencerUpgrade(upgrade.clone()),
            &mut inbox_content,
            &common,
        )
        .unwrap();
        assert_eq!(
            host.store_read_all(&upgrade_path).unwrap(),
            upgrade.rlp_bytes().to_vec()
        );

        handle_input::<_, ProxyInput>(
            &mut host,
            &mut bk,
            Input::RemoveSequencer,
            &mut inbox_content,
            &common,
        )
        .unwrap();
        assert!(host.store_has(&sequencer_path).unwrap().is_none());
        for old in [
            &b"/evm/world_state/sequencer_upgrade"[..],
            b"/evm/world_state/sequencer",
        ] {
            assert!(host
                .store_has(&RefPath::assert_from(old))
                .unwrap()
                .is_none());
        }
    }
}
