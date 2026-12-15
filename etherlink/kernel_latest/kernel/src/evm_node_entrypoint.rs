// SPDX-FileCopyrightText: 2024 Nomadic Labs <contact@nomadic-labs.com>
// SPDX-FileCopyrightText: 2025 Functori <contact@functori.com>
//
// SPDX-License-Identifier: MIT

//! EVM Node Entrypoints.
//!
//! The module contain functions that may be called by the evm node
//! only. It allows to call specific functions of the kernel without
//! using the inbox and a specific message.

use crate::{
    apply::{ExecutionResult, RuntimeExecutionInfo, TezosExecutionInfo},
    block::bip_from_blueprint,
    blueprint::Blueprint,
    blueprint_storage::read_current_blueprint_header,
    chains::{self, TezosXChainConfig},
    configuration::{fetch_common_config, fetch_tezosx_configuration},
    delayed_inbox::DelayedInbox,
    journal::{with_tezosx_journal, TezosXHashes},
    load_base_or_log, load_keyspaces_or_log, sub_block,
    transaction::Transaction,
};
use mir::ast::{Entrypoint, IntoMicheline, Type};
use mir::gas::Gas;
use mir::parser::Parser;
use primitive_types::{H160, H256, U256};
use revm_etherlink::storage::block_scope::{BlockScope, Close, Opening};
use rlp::{Decodable, DecoderError, Rlp};
use std::collections::HashMap;
use tezos_crypto_rs::hash::OperationHash;
use tezos_crypto_rs::public_key_hash::PublicKeyHash;
use tezos_data_encoding::enc::BinWriter;
use tezos_data_encoding::nom::NomReader;
use tezos_ethereum::rlp_helpers::{
    append_option_canonical, decode_field, decode_field_bool, next,
};
use tezos_evm_logging::{log, Level::*};
use tezos_evm_runtime::extensions::WithGas;
use tezos_evm_runtime::runtime::KernelHost;
use tezos_evm_runtime::runtime_keyspaces::{
    BigMapsTreeHost, RuntimeKeyspaces, SafeCopyError, TEZ_ACCOUNTS_KEYSPACE_NAME,
};
use tezos_execution::{RunCodeError, RunCodeOutput, RunCodeParams};
use tezos_protocol::contract::Contract;
use tezos_smart_rollup_host::storage::CoreStorage;
use tezos_smart_rollup_host::wasm::WasmHost;
use tezos_smart_rollup_keyspace::extensions::{KeySpaceExtBin, KeySpaceExtRlp};
use tezos_smart_rollup_keyspace::{Key, KeySpace, KeySpaceLoader};
use tezosx_interfaces::{AliasInfo, Registry};
use tezosx_types::{canonicalize_native_address, Mutez, RuntimeId};

#[cfg(target_arch = "wasm32")]
use tezos_smart_rollup_core::rollup_host::RollupHost;

// Keys inside the `/base` keyspace. Each resolves to the durable path formed by
// prefixing `/base` to the relative key below.
const DELAYED_INPUT_KEY: Key = Key::from_static(b"/__delayed_input");

const TEZOSX_SIMULATION_INPUT_KEY: Key = Key::from_static(b"/__simulation/input");
const TEZOSX_SIMULATION_RESULT_KEY: Key = Key::from_static(b"/__simulation/result");

pub(crate) const TEZOSX_ENTRYPOINTS_INPUT_KEY: Key =
    Key::from_static(b"/tezosx_entrypoints/input");
pub(crate) const TEZOSX_ENTRYPOINTS_RESULT_KEY: Key =
    Key::from_static(b"/tezosx_entrypoints/result");

pub(crate) const TEZOSX_RUN_CODE_INPUT_KEY: Key =
    Key::from_static(b"/tezosx_run_code/input");
pub(crate) const TEZOSX_RUN_CODE_RESULT_KEY: Key =
    Key::from_static(b"/tezosx_run_code/result");

pub(crate) const TEZOSX_COMPUTE_ALIAS_INPUT_KEY: Key =
    Key::from_static(b"/tezosx_compute_alias/input");
pub(crate) const TEZOSX_COMPUTE_ALIAS_RESULT_KEY: Key =
    Key::from_static(b"/tezosx_compute_alias/result");

#[cfg(target_arch = "wasm32")]
#[no_mangle]
pub extern "C" fn populate_delayed_inbox() {
    let mut sdk_host = unsafe { RollupHost::new() };
    populate_delayed_inbox_with_durable_storage(&mut sdk_host);
}

#[allow(dead_code)]
pub fn populate_delayed_inbox_with_durable_storage<Host>(host: &mut Host)
where
    Host: CoreStorage,
{
    let mut kernel_host: KernelHost<Host, &mut Host> = KernelHost::init(host);
    let Some(mut bk) = load_keyspaces_or_log(&mut kernel_host) else {
        return;
    };
    let transaction = bk
        .base()
        .read_rlp::<Transaction>(&DELAYED_INPUT_KEY)
        .unwrap()
        .unwrap()
        .into();
    let mut delayed_inbox = DelayedInbox::from_base(bk.base()).unwrap();
    let common = fetch_common_config(&bk);
    delayed_inbox
        .save_transaction(&mut bk, transaction, 0.into(), 0u32, &common)
        .unwrap();
}

#[cfg(target_arch = "wasm32")]
#[no_mangle]
pub extern "C" fn drop_delayed_transaction() {
    let mut sdk_host = unsafe { RollupHost::new() };
    drop_delayed_transaction_with_durable_storage(&mut sdk_host);
}

#[allow(dead_code)]
pub fn drop_delayed_transaction_with_durable_storage<Host>(host: &mut Host)
where
    Host: CoreStorage,
{
    let mut kernel_host: KernelHost<Host, &mut Host> = KernelHost::init(host);
    let Some(mut base) = load_base_or_log(&mut kernel_host) else {
        return;
    };
    let transaction_hash = base.read_rlp(&DELAYED_INPUT_KEY).unwrap().unwrap();
    let mut delayed_inbox = DelayedInbox::from_base(&base).unwrap();
    delayed_inbox.delete(&mut base, transaction_hash).unwrap();
}
#[cfg(target_arch = "wasm32")]
#[no_mangle]
pub extern "C" fn single_tx_execution() {
    let mut sdk_host = unsafe { RollupHost::new() };
    let mut kernel_host: KernelHost<RollupHost, &mut RollupHost> =
        KernelHost::init(&mut sdk_host);
    single_tx_execution_fn(&mut kernel_host);
}

#[allow(dead_code)]
pub fn single_tx_execution_fn<Host>(host: &mut Host)
where
    Host: BigMapsTreeHost + CoreStorage + WithGas,
{
    let Some(mut bk) = load_keyspaces_or_log(host) else {
        return;
    };
    let tx_input = match sub_block::take_single_tx_execution_input(bk.base_mut()) {
        Ok(Some(input)) => input,
        Ok(None) => {
            log!(
                Error,
                "No single transaction execution input found in storage"
            );
            return;
        }
        Err(err) => {
            log!(
                Error,
                "Error while reading single transaction execution input: {:?}",
                err
            );
            return;
        }
    };
    match sub_block::handle_run_transaction(host, bk, tx_input) {
        Ok(()) => (),
        Err(err) => {
            log!(
                Error,
                "Error during single transaction execution: {:?}",
                err
            );
        }
    }
}

#[cfg(target_arch = "wasm32")]
#[no_mangle]
pub extern "C" fn assemble_block() {
    let mut sdk_host = unsafe { RollupHost::new() };
    let mut kernel_host: KernelHost<RollupHost, &mut RollupHost> =
        KernelHost::init(&mut sdk_host);
    assemble_block_fn(&mut kernel_host);
}

#[allow(dead_code)]
pub fn assemble_block_fn<Host>(host: &mut Host)
where
    Host: CoreStorage + WasmHost + BigMapsTreeHost,
{
    let Some(mut bk) = load_keyspaces_or_log(host) else {
        return;
    };
    let assemble_block_input = match sub_block::take_assemble_block_input(bk.base_mut()) {
        Ok(Some(input)) => input,
        Ok(None) => {
            log!(Error, "No assemble block input found in storage");
            return;
        }
        Err(err) => {
            log!(Error, "Error while reading assemble block input: {:?}", err);
            return;
        }
    };
    match sub_block::assemble_block(host, bk, assemble_block_input) {
        Ok(()) => (),
        Err(err) => {
            log!(Error, "Error while assembling block: {:?}", err);
        }
    }
}

/// The input of [`tezosx_simulate_fn`], an rlp list of two fields.
struct TezosXSimulationInput {
    /// Whether the simulation skips the check of the transaction signature.
    skip_signature_check: bool,
    /// The transaction, in the format of a version 1 blueprint: the tag of
    /// its runtime, then its encoding.
    transaction_bytes: Vec<u8>,
}

impl Decodable for TezosXSimulationInput {
    fn decode(decoder: &Rlp) -> Result<Self, DecoderError> {
        if decoder.item_count()? != 2 {
            return Err(DecoderError::RlpIncorrectListLen);
        }
        let mut it = decoder.iter();
        let skip_signature_check =
            decode_field_bool(&next(&mut it)?, "skip_signature_check")?;
        let transaction_bytes = decode_field(&next(&mut it)?, "transaction_bytes")?;
        Ok(TezosXSimulationInput {
            skip_signature_check,
            transaction_bytes,
        })
    }
}

#[cfg(target_arch = "wasm32")]
#[no_mangle]
pub extern "C" fn tezosx_simulate() {
    let mut sdk_host = unsafe { RollupHost::new() };
    tezosx_simulate_fn(&mut sdk_host);
}

#[allow(dead_code)]
pub fn tezosx_simulate_fn<Host>(host: &mut Host)
where
    Host: CoreStorage,
    for<'a> KernelHost<Host, &'a mut Host>: BigMapsTreeHost,
{
    let mut kernel_host: KernelHost<Host, &mut Host> = KernelHost::init(host);
    let Some(mut bk) = load_keyspaces_or_log(&mut kernel_host) else {
        return;
    };
    let input = match bk
        .base()
        .read_rlp::<TezosXSimulationInput>(&TEZOSX_SIMULATION_INPUT_KEY)
    {
        Ok(Some(input)) => input,
        Ok(None) => {
            log!(Error, "Tezos X simulation input not found");
            return;
        }
        Err(err) => {
            log!(
                Error,
                "Tezos X simulation: failed to decode input: {:?}",
                err
            );
            return;
        }
    };
    let TezosXSimulationInput {
        skip_signature_check,
        transaction_bytes,
    } = input;
    // Fees checks are always skipped during simulation.

    log!(
        Debug,
        "Tezos X simulation starts, skip signature flag: {skip_signature_check:?}, \
         input length: {:?}",
        transaction_bytes.len()
    );

    let chain_config = match fetch_tezosx_configuration(&mut bk) {
        Ok(chain_config) => chain_config,
        Err(err) => {
            log!(Error, "Failed to read the chain configuration: {:?}", err);
            return;
        }
    };
    let mut base = bk.into_base();
    let mut rk = match RuntimeKeyspaces::init(&mut kernel_host) {
        Ok(rk) => rk,
        Err(err) => {
            log!(Error, "Failed to init the runtime keyspaces: {:?}", err);
            return;
        }
    };
    let blueprint_header = match read_current_blueprint_header(rk.common_world_state()) {
        Ok(Some(h)) => h,
        Ok(None) => {
            log!(
                Error,
                "Tezos X simulation: no blueprint header, no block was produced"
            );
            return;
        }
        Err(err) => {
            log!(
                Error,
                "Tezos X simulation: failed to read blueprint header: {:?}",
                err
            );
            return;
        }
    };
    let registry = chain_config.init_registry();

    // Parse the transaction bytes as a Tezos X transaction (blueprint
    // version 1 format: tag byte + raw bytes).
    let transaction =
        match TezosXChainConfig::transaction_from_bytes(&transaction_bytes, 1) {
            Ok(tx) => tx,
            Err(err) => {
                log!(
                    Error,
                    "Tezos X simulation: failed to parse transaction: {:?}",
                    err
                );
                return;
            }
        };

    let block_in_progress = bip_from_blueprint(
        rk.common_world_state(),
        &chain_config,
        blueprint_header.number,
        H256::zero(),
        H256::zero(),
        Blueprint {
            transactions: vec![],
            timestamp: blueprint_header.timestamp,
        },
    );

    let block_constants = match chain_config.constants(
        rk.evm_world_state_mut(),
        &block_in_progress,
        U256::zero(),
        H160::zero(),
    ) {
        Ok(c) => c,
        Err(err) => {
            log!(
                Error,
                "Tezos X simulation: failed to build block constants: {:?}",
                err
            );
            return;
        }
    };

    // This "tezosx_simulate_fn" function is actually called in two
    // cases: actual simulation (the user has not signed the operation
    // yet, and does not yet know what gas limit and fees are
    // required) and pre-application (the user has signed the
    // operation, all the fields are set, the user wants a detailed
    // receipt before publishing the operation.  We use the
    // `skip_signature_check` boolean from the input to tell these two
    // cases apart; when it is set we are in simulation mode and there
    // is no reason to check minimal fees (they are probably 0
    // anyway), when it is unset we are in preapplication mode and we
    // want to be as close as possible to what will happen during
    // application.
    let skip_fees_check = skip_signature_check;

    // Only the Michelson arm needs an externally-owned journal: it calls
    // `apply_tezos_operation` directly so the HTTP traces of the crossings it
    // dispatches can be captured. The Ethereum arm goes through
    // `apply_transaction`, which builds and owns its own journal, so it has
    // neither a journal to seed here nor traces to collect — hence the empty
    // trace list it returns below.
    let simulated = BlockScope::run(
        &mut rk,
        Opening::Start,
        |scope| -> Result<_, SafeCopyError> {
            let (execution_result, traces) = match transaction {
                chains::TezosXTransaction::Tezos(operation) => {
                    // Seed the journal's origination nonce exactly as
                    // `TezosXChainConfig::apply_tezos_operation` does, so pre-applied
                    // KT1s match the ones application produces: a Michelson operation
                    // uses its real hash, a deposit its blueprint-supplied `tx_hash`.
                    // `apply_tezos_operation` also reads this back as the receipt's
                    // operation hash.
                    let michelson = match &operation.content {
                        chains::TezlinkContent::Tezos(inner) => match inner.hash() {
                            Ok(hash) => hash,
                            Err(err) => {
                                log!(
                                    Error,
                                    "Tezos X simulation: failed to hash operation: {:?}",
                                    err
                                );
                                return Ok(Close::Revert(None));
                            }
                        },
                        chains::TezlinkContent::Deposit(_) => {
                            OperationHash::from(operation.tx_hash)
                        }
                    };
                    // Built through `with_tezosx_journal` like every applied
                    // journal, so this path cannot drift from block production on the
                    // setup it shares. The live simulation block goes in, not
                    // `BlockConstants::dummy()`, so a CRAC dispatched here observes
                    // `BASEFEE`, `GASLIMIT`, ... as execution would. The HTTP-trace
                    // flag is read on the base host, before any safe copy, exactly
                    // as the applied path does. The simulation block
                    // carries no prior operation, hence an internal-operation base of
                    // 0, and no tracer: this entrypoint reports HTTP traces, not EVM
                    // call traces.
                    match with_tezosx_journal(
                        scope.rk_mut(),
                        tezosx_journal::CracId::new(0, 0),
                        &TezosXHashes::from_michelson_operation(michelson),
                        &block_constants.evm_runtime_block_constants,
                        crate::storage::is_http_trace_enabled(&base),
                        &chain_config.debug_features,
                        0,
                        None,
                        |rk, trace_journal| -> anyhow::Result<_> {
                            let enable_gas_refund = chain_config
                                .experimental_features
                                .is_michelson_gas_refund_enabled();
                            let execution_result = chains::apply_tezos_operation(
                                chain_config.michelson_chain_id(),
                                &block_in_progress,
                                rk,
                                &registry,
                                &block_constants.michelson_runtime_block_constants,
                                operation,
                                None,
                                skip_signature_check,
                                skip_fees_check,
                                // Simulation / pre-application: do not enforce branch liveness
                                // (lenient, like skip_signature_check; matches L1 run_operation).
                                true,
                                Some(&block_constants.evm_runtime_block_constants),
                                trace_journal,
                                enable_gas_refund,
                                false, // da fees are disabled in simulation
                            )
                            .map(|x| match x {
                                ExecutionResult::Valid(res) => ExecutionResult::Valid(
                                    RuntimeExecutionInfo::Tezos(res),
                                ),
                                ExecutionResult::Invalid => ExecutionResult::Invalid,
                            });
                            let traces = trace_journal.take_http_traces();
                            Ok((
                                None::<revm::context::result::ExecutionResult>,
                                (execution_result, traces),
                            ))
                        },
                    ) {
                        Ok((_, outcome)) => outcome,
                        Err(err) => (Err(err), vec![]),
                    }
                }
                _ => (
                    chain_config.apply_transaction(
                        &block_in_progress,
                        scope,
                        &registry,
                        &block_constants,
                        transaction,
                        0,
                        None,
                        None,
                        skip_signature_check,
                        skip_fees_check,
                        // This is the [tezosx_simulate] entrypoint, not the replay
                        // path: simulation writes its own aggregate traces via
                        // [store_simulation_http_traces], so the per-tx [http_trace*]
                        // capture is not wanted here.
                        false,
                    ),
                    Vec::new(),
                ),
            };
            Ok(Close::Revert(Some((execution_result, traces))))
        },
    );
    let (execution_result, traces) = match simulated {
        Ok(Some(simulated)) => simulated,
        Ok(None) => return,
        Err(err) => {
            log!(
                Error,
                "Tezos X simulation: cannot open or drop the safe copy: {:?}",
                err
            );
            return;
        }
    };

    let execution_result = match execution_result {
        Ok(result) => result,
        Err(err) => {
            log!(
                Error,
                "Tezos X simulation: operation execution failed: {:?}",
                err
            );
            return;
        }
    };

    // Store captured HTTP traces.
    if let Err(err) = crate::storage::store_simulation_http_traces(&mut base, &traces) {
        log!(
            Error,
            "Tezos X simulation: failed to store HTTP traces: {:?}",
            err
        );
    }

    let applied_operation = match execution_result {
        ExecutionResult::Valid(RuntimeExecutionInfo::Tezos(TezosExecutionInfo {
            op,
            cross_runtime_effects: _,
            consumed_milligas: _,
        })) => op,
        ExecutionResult::Valid(RuntimeExecutionInfo::Ethereum(_)) => {
            log!(
                Error,
                "Tezos X simulation: unexpected Ethereum execution result"
            );
            return;
        }
        ExecutionResult::Invalid => {
            log!(Error, "Tezos X simulation: operation was invalid");
            return;
        }
    };

    log!(
        Debug,
        "Tezos X simulation finished, result: {:?}",
        applied_operation
    );
    let op_bytes = match applied_operation.to_bytes() {
        Ok(b) => b,
        Err(err) => {
            log!(
                Error,
                "Tezos X simulation: failed to serialize result: {:?}",
                err
            );
            return;
        }
    };
    // Result is RLP-encoded as a value containing the serialized operation.
    if let Err(err) = base.store_rlp(&TEZOSX_SIMULATION_RESULT_KEY, &op_bytes) {
        log!(Error, "Error writing Tezos X simulation result: {:?}", err);
    }
}

#[cfg(target_arch = "wasm32")]
#[no_mangle]
pub extern "C" fn tezosx_michelson_entrypoints() {
    let mut sdk_host = unsafe { RollupHost::new() };
    tezosx_michelson_entrypoints_entry(&mut sdk_host);
}

#[allow(dead_code)]
pub fn tezosx_michelson_entrypoints_entry<Host>(host: &mut Host)
where
    Host: CoreStorage,
{
    let mut kernel_host: KernelHost<Host, &mut Host> = KernelHost::init(host);
    let Some(mut base) = load_base_or_log(&mut kernel_host) else {
        return;
    };
    let Ok(tez_accounts) = kernel_host
        .load_or_create(TEZ_ACCOUNTS_KEYSPACE_NAME)
        .inspect_err(|err| log!(Error, "Cannot load the accounts keyspace: {err:?}"))
    else {
        return;
    };
    tezosx_michelson_entrypoints_fn(&tez_accounts, &mut base);
}

/// Answers a contract entrypoints query from the node.
///
/// The node leaves the contract address, a 22-byte binary `AddressHash`, at
/// `/base/tezosx_entrypoints/input` and calls this entrypoint, which puts the
/// encoded entrypoints and enshrined views at
/// `/base/tezosx_entrypoints/result`. This function reads the contract from
/// `tez_accounts`, which must be the `/tez/tez_accounts` keyspace
/// ([`TEZ_ACCOUNTS_KEYSPACE_NAME`]). If the address is absent or does
/// not decode, the function logs an error and leaves the result key untouched.
#[allow(dead_code)]
pub fn tezosx_michelson_entrypoints_fn(
    tez_accounts: &impl KeySpace,
    base: &mut impl KeySpace,
) {
    let input = match base.get(&TEZOSX_ENTRYPOINTS_INPUT_KEY) {
        Some(bytes) => bytes,
        None => {
            log!(Error, "Tezos X entrypoints input not found");
            return;
        }
    };
    handle_query_entrypoints_to(
        tez_accounts,
        base,
        &input,
        &TEZOSX_ENTRYPOINTS_RESULT_KEY,
    );
}

#[cfg(target_arch = "wasm32")]
#[no_mangle]
pub extern "C" fn tezosx_run_code() {
    let mut sdk_host = unsafe { RollupHost::new() };
    tezosx_run_code_fn(&mut sdk_host);
}

/// Input of the `tezosx_run_code` entrypoint. Mirrors the node's
/// `Run_code.input_encoding` (`tezos_backend.ml`) field for field; the
/// unit tests below pin the wire bytes. See
/// [`RunCodeParams`] for the fields' semantics.
#[derive(NomReader)]
#[cfg_attr(test, derive(Debug, PartialEq, BinWriter))]
struct RunCodeInput {
    #[encoding(dynamic, bytes)]
    script: Vec<u8>,
    #[encoding(dynamic, bytes)]
    storage: Vec<u8>,
    #[encoding(dynamic, bytes)]
    input: Vec<u8>,
    entrypoint: String,
    chain_id: tezos_crypto_rs::hash::ChainId,
    /// Must be a KT1.
    self_address: Contract,
    /// Mutez; must be non-negative.
    amount: i64,
    sender: Option<Contract>,
    payer: Option<PublicKeyHash>,
    /// Mutez; must be non-negative.
    balance: Option<i64>,
    /// Gas limit in *gas units* (as on L1), not milligas; must be
    /// non-negative.
    gas: Option<i64>,
    now: Option<i64>,
    level: Option<u32>,
}

/// Result of `tezosx_run_code`, decoded by the node's
/// `Run_code.result_encoding`. The variant order is the union tag; an
/// unknown tag fails the node's decoder outright, never a misclassified
/// script failure.
#[derive(BinWriter)]
enum RunCodeResult {
    /// The resulting storage, Micheline-encoded (optimized-legacy).
    Success(RunCodeStorage),
    /// Ill-typed input or failed execution. Deterministic: do not retry.
    ExecutionError(String),
    /// Durable-storage / host failure. Transient: may retry.
    HostError(String),
}

/// A named field so it can take `#[encoding(dynamic, bytes)]`: on a
/// tuple variant the derive accepts the attribute but ignores it, and
/// the length prefix the node expects disappears.
#[derive(BinWriter)]
struct RunCodeStorage {
    #[encoding(dynamic, bytes)]
    storage: Vec<u8>,
}

impl From<Result<RunCodeOutput, RunCodeError>> for RunCodeResult {
    fn from(result: Result<RunCodeOutput, RunCodeError>) -> Self {
        match result {
            Ok(output) => Self::Success(RunCodeStorage {
                storage: output.storage,
            }),
            Err(RunCodeError::Execution(msg)) => Self::ExecutionError(msg),
            Err(RunCodeError::Host(msg)) => Self::HostError(msg),
        }
    }
}

/// Run an arbitrary Michelson script against the current state without
/// originating it — the primitive behind the node's `run_script_view`.
///
/// [`tezos_execution::run_code`] writes as it interprets, on the live state:
/// the node runs the entrypoint on a state it discards and only reads the
/// result back from `/base`.
#[allow(dead_code)]
pub fn tezosx_run_code_fn<Host>(host: &mut Host)
where
    Host: CoreStorage,
{
    let mut kernel_host: KernelHost<Host, &mut Host> = KernelHost::init(host);
    let Some(mut bk) = load_keyspaces_or_log(&mut kernel_host) else {
        return;
    };
    let input = bk
        .base()
        .read_nom::<RunCodeInput>(&TEZOSX_RUN_CODE_INPUT_KEY);
    // Only fetched with a decoded input: it may persist default chain ids.
    let request = input
        .map(|input| input.map(|input| (input, fetch_tezosx_configuration(&mut bk))));
    // `RuntimeKeyspaces::init` reloads the world states, so release them from
    // `bk`.
    let mut base = bk.into_base();
    let result = match request {
        // Reported through the error channel rather than leaving the node
        // to fail on an absent result key. `Host`, not `Execution`: the
        // caller's script is not what is wrong.
        Ok(None) => RunCodeResult::HostError("run_code input not found".to_string()),
        Err(err) => {
            RunCodeResult::ExecutionError(format!("cannot decode the input: {err}"))
        }
        Ok(Some((_, Err(err)))) => RunCodeResult::HostError(format!(
            "cannot read the chain configuration: {err}"
        )),
        Ok(Some((input, Ok(chain_config)))) => {
            run_code_from_input(&mut kernel_host, &chain_config, input).into()
        }
    };
    if let Err(err) = base.store_bin(&TEZOSX_RUN_CODE_RESULT_KEY, &result) {
        log!(
            Error,
            "Error writing the Tezos X run_code result: {:?}",
            err
        );
    }
}

/// Validate a decoded input against the runtime's ranges, and inject the
/// block's own `now` and `level` where the caller named none. Pure, so
/// the boundary semantics are unit-testable without a host.
fn run_code_params(
    input: RunCodeInput,
    default_now: i64,
    default_level: u32,
    stateful_accounts_enabled: bool,
) -> Result<RunCodeParams, String> {
    use tezos_execution::TezlinkOperationGas;

    let self_address = match input.self_address {
        Contract::Originated(kt1) => kt1,
        Contract::Implicit(pkh) => {
            return Err(format!("`self` must be a KT1, got {pkh}"))
        }
    };
    let amount = Mutez::try_from(input.amount)
        .map_err(|_| "`amount` must not be negative".to_string())?;
    let sender = input.sender.map(tezos_execution::address_from_contract);
    let balance = input
        .balance
        .map(Mutez::try_from)
        .transpose()
        .map_err(|_| "`balance` must not be negative".to_string())?;
    let milligas = match input.gas {
        None => TezlinkOperationGas::MAX_LIMIT,
        Some(gas) => u64::try_from(gas)
            .map_err(|_| "`gas` must not be negative".to_string())?
            .saturating_mul(1000)
            .min(TezlinkOperationGas::MAX_LIMIT),
    };
    // Narrower than L1, which accepts pre-epoch timestamps: the
    // enshrined-view path renders `now` into `X-Tezos-Timestamp`, which
    // the EVM side parses as a u64. Refuse it here, with a clear reason,
    // rather than deep inside a view.
    if let Some(now) = input.now {
        if now < 0 {
            return Err(format!("`now` must not be negative, got {now}"));
        }
    }
    let entrypoint = Entrypoint::try_from(input.entrypoint.as_str())
        .map_err(|e| format!("invalid `entrypoint`: {e:?}"))?;

    Ok(RunCodeParams {
        script: input.script,
        storage: input.storage,
        input: input.input,
        entrypoint,
        self_address,
        sender,
        payer: input.payer,
        amount,
        balance,
        milligas,
        chain_id: input.chain_id,
        level: tezos_tezlink::enc_wrappers::BlockNumber {
            block_number: input.level.unwrap_or(default_level),
        },
        now: tezos_smart_rollup::types::Timestamp::from(input.now.unwrap_or(default_now)),
        stateful_accounts_enabled,
    })
}

/// Validate the input, build the block environment, and run the script on the
/// runtime keyspaces of `host`.
fn run_code_from_input<Host>(
    host: &mut Host,
    chain_config: &TezosXChainConfig,
    input: RunCodeInput,
) -> Result<RunCodeOutput, RunCodeError>
where
    Host: KeySpaceLoader,
{
    let mut rk = RuntimeKeyspaces::init(host).map_err(|err| {
        RunCodeError::Host(format!("cannot load the runtime keyspaces: {err:?}"))
    })?;
    // Reading the block header is durable-storage work: a failure here is
    // infrastructure, not the caller's script being wrong.
    let blueprint_header = read_current_blueprint_header(rk.common_world_state())
        .map_err(|err| {
            RunCodeError::Host(format!("cannot read the blueprint header: {err:?}"))
        })?
        .ok_or_else(|| {
            RunCodeError::Host("no blueprint header, no block was produced".to_owned())
        })?;

    let params = run_code_params(
        input,
        blueprint_header.timestamp.as_u64() as i64,
        blueprint_header.number.low_u32(),
        chain_config
            .experimental_features
            .is_stateful_accounts_enabled(),
    )
    .map_err(RunCodeError::Execution)?;

    let registry = chain_config.init_registry();
    let block_in_progress = bip_from_blueprint(
        rk.common_world_state(),
        chain_config,
        blueprint_header.number,
        H256::zero(),
        H256::zero(),
        Blueprint {
            transactions: vec![],
            timestamp: blueprint_header.timestamp,
        },
    );
    let mut block_constants = chain_config
        .constants(
            rk.evm_world_state_mut(),
            &block_in_progress,
            U256::zero(),
            H160::zero(),
        )
        .map_err(|err| {
            RunCodeError::Host(format!("cannot build block constants: {err:?}"))
        })?;
    // A CRAC into the EVM reads its block from the journal's
    // `outer_block`, so `block.number` / `block.timestamp` must answer
    // with the same pair Michelson sees in `LEVEL` / `NOW`. Only these
    // two: the rest stays gated on the real blueprint level.
    block_constants.evm_runtime_block_constants.number =
        U256::from(params.level.block_number);
    block_constants.evm_runtime_block_constants.timestamp =
        U256::from(params.now.as_u64());
    // There is no operation to seed the identities from, and the state is
    // discarded: no origination address it derives outlives the call.
    with_tezosx_journal(
        &mut rk,
        tezosx_journal::CracId::new(0, 0),
        &TezosXHashes::zero(),
        &block_constants.evm_runtime_block_constants,
        false,
        &chains::DebugFeatures::default(),
        0,
        None,
        |rk, journal| {
            Ok::<_, anyhow::Error>((
                None::<revm::context::result::ExecutionResult>,
                tezos_execution::run_code(rk, &registry, journal, &params),
            ))
        },
    )
    .map_err(|err| RunCodeError::Host(format!("cannot close the journal: {err:?}")))
    .and_then(|(_, outcome)| outcome)
}

/// Query the entrypoints and synthetic views of a contract and write
/// the result through the `/base` keyspace at `result_key`.
///
/// This works for both originated and enshrined smart contracts of
/// the Michelson runtime but is currently only used for enshrined
/// contracts. Synthetic views are returned only for enshrined
/// contracts; for originated contracts the views are already
/// embedded in the on-chain Michelson code and are discovered
/// through `/script` directly.
///
/// Input: binary-encoded contract AddressHash (22 bytes).
fn handle_query_entrypoints_to(
    tez_accounts: &impl KeySpace,
    base: &mut impl KeySpace,
    payload: &[u8],
    result_key: &Key,
) {
    let address = match mir::ast::AddressHash::try_from(payload) {
        Ok(a) => a,
        Err(err) => {
            log!(
                Error,
                "Tezos X entrypoints: invalid AddressHash payload ({} bytes): {:?}",
                payload.len(),
                err
            );
            return;
        }
    };
    // This entrypoint is only used in the context of the Tezos X Michelson runtime.
    // RPC inspection path: no on-chain operation gas to bill against.
    // Gas::default() is the L1 max per op, but the L2 per-op cap depends
    // on the conversion coefficient and is currently larger, so default
    // would reject RPC calls that would succeed in an operation. Use
    // Gas::unmetered() instead.
    let entrypoints = tezos_execution::get_contract_entrypoint(
        tez_accounts,
        &address,
        crate::storage::enable_stateful_accounts(base),
        &mut Gas::unmetered(),
    );
    let views = tezos_execution::get_enshrined_contract_views(tez_accounts, &address)
        .unwrap_or_default();
    let result = match encode_entrypoints_result(entrypoints, views) {
        Ok(bytes) => bytes,
        Err(err) => {
            log!(
                Error,
                "Tezos X entrypoints: failed to encode result: {:?}",
                err
            );
            return;
        }
    };
    if let Err(err) = base.set(result_key, result) {
        log!(Error, "Error writing tezos entrypoints result: {:?}", err);
    }
}

/// Serialize the entrypoints and synthetic views of a contract for
/// the `tezosx_michelson_entrypoints` result.
///
/// RLP encoding (outer 1-element list is the canonical-option
/// `Some` wrapper from [`append_option_canonical`]; the empty list
/// is the canonical `None`):
/// - `List []`                  if `None` (contract not found);
/// - `List [[entries, views]]`  if `Some(map)`, where:
///     * `entries` is an RLP list of pairs `[name_bytes,
///       micheline_type_bytes]` — one per entrypoint;
///     * `views` is an RLP list of triples `[name_bytes,
///       parameter_type_bytes, return_type_bytes]` — one per
///       synthetic view (empty for contracts without synthetic
///       views).
///
/// The micheline_type_bytes are treated as bytes, and encoded using
/// data_encoding via MIR.
///
/// **Determinism warning.** The input is a [`HashMap`], whose iteration order
/// depends on a per-process random seed. Iterating it directly into an RLP
/// (or any other byte-level) encoder would produce output that varies across
/// runs and — critically — across the native vs. WASM kernel executions,
/// which would diverge the rollup PVM. Any new kernel code that serializes a
/// `HashMap` to bytes must apply the same sort-before-encode discipline, or
/// better, use [`BTreeMap`] from the start so the ordering invariant is
/// enforced structurally. The `views` list is already a `Vec` from a
/// `match`-based enumeration, so its order is already deterministic; we
/// nevertheless sort it for symmetry and to keep the canonical form stable
/// against future re-ordering of the enumeration source.
fn encode_entrypoints_result(
    entrypoints_opt: Option<HashMap<Entrypoint, Type>>,
    views: Vec<(&'static str, Type, Type)>,
) -> anyhow::Result<Vec<u8>> {
    let parser = Parser::new();
    let mut gas = Gas::default();
    let encode_type = |ty: Type, gas: &mut Gas| -> anyhow::Result<Vec<u8>> {
        // NB: into_micheline_optimized_legacy linearizes right-comb pairs,
        // producing multi-arg pairs (equivalent to L1 normalize_types=true).
        Ok(ty
            .into_micheline_optimized_legacy(&parser.arena, gas)?
            .encode(gas)??)
    };
    // Pre-encode all entries up front so encoding errors can be surfaced
    // to the caller (the RLP stream API does not let us return errors
    // from inside the encode closure).
    let mut encoded_entries: Option<Vec<(Vec<u8>, Vec<u8>)>> = entrypoints_opt
        .map(|entrypoints| {
            entrypoints
                .into_iter()
                .map(|(name, ty)| {
                    let name_bytes = name.to_string().into_bytes();
                    let type_bytes = encode_type(ty, &mut gas)?;
                    Ok((name_bytes, type_bytes))
                })
                .collect::<anyhow::Result<Vec<_>>>()
        })
        .transpose()?;
    // Sort entries by name before encoding: see the "Determinism
    // warning" on the enclosing function. HashMap iteration order is
    // not stable across runs (and differs between native and WASM),
    // so the resulting bytes must be made canonical here.
    if let Some(entries) = encoded_entries.as_mut() {
        entries.sort_by(|(a, _), (b, _)| a.cmp(b));
    }
    let mut encoded_views: Vec<(Vec<u8>, Vec<u8>, Vec<u8>)> = views
        .into_iter()
        .map(|(name, param_ty, return_ty)| {
            let name_bytes = name.as_bytes().to_vec();
            let param_bytes = encode_type(param_ty, &mut gas)?;
            let return_bytes = encode_type(return_ty, &mut gas)?;
            Ok((name_bytes, param_bytes, return_bytes))
        })
        .collect::<anyhow::Result<Vec<_>>>()?;
    encoded_views.sort_by(|(a, _, _), (b, _, _)| a.cmp(b));
    let mut stream = rlp::RlpStream::new();
    append_option_canonical(&mut stream, &encoded_entries, |s, entries| {
        s.begin_list(2);
        s.begin_list(entries.len());
        for (name_bytes, type_bytes) in entries {
            s.begin_list(2);
            s.append(name_bytes);
            s.append(type_bytes);
        }
        s.begin_list(encoded_views.len());
        for (name_bytes, param_bytes, return_bytes) in &encoded_views {
            s.begin_list(3);
            s.append(name_bytes);
            s.append(param_bytes);
            s.append(return_bytes);
        }
        s
    });
    Ok(stream.out().to_vec())
}

#[cfg(target_arch = "wasm32")]
#[no_mangle]
pub extern "C" fn tezosx_compute_alias() {
    let mut sdk_host = unsafe { RollupHost::new() };
    tezosx_compute_alias_fn(&mut sdk_host);
}

/// Input of the `tezosx_compute_alias` entrypoint. Mirrors the node's
/// `Compute_alias.input_encoding` (`tezosx.ml`); the unit tests below pin
/// the wire bytes.
#[derive(NomReader)]
#[cfg_attr(test, derive(Debug, PartialEq, BinWriter))]
struct ComputeAliasInput {
    /// The runtime the alias lives in.
    target_runtime: RuntimeId,
    /// The native address, in the human-readable form of the other
    /// runtime (b58check for Tezos, hex for Ethereum).
    native_address: String,
}

/// Result of `tezosx_compute_alias`, decoded by the node's
/// `Compute_alias.result_encoding`. The variant order is the union tag.
#[derive(BinWriter)]
#[cfg_attr(test, derive(Debug, PartialEq))]
enum ComputeAliasResult {
    /// The alias, in the human-readable form of the target runtime.
    Success(String),
    /// The input could not be decoded or the alias derived.
    Error(String),
}

/// Derive the alias of a native address in another runtime, exactly as
/// the kernel does when it materializes it. Lets the node follow the
/// kernel's derivation instead of mirroring it, so a kernel changing the
/// derivation (RFC-26051 from storage version 67) needs no node change.
///
/// Pure: reads only the input and the chain configuration, writes only
/// the result.
#[allow(dead_code)]
pub fn tezosx_compute_alias_fn<Host>(host: &mut Host)
where
    Host: CoreStorage,
{
    let mut kernel_host: KernelHost<Host, &mut Host> = KernelHost::init(host);
    let Some(mut bk) = load_keyspaces_or_log(&mut kernel_host) else {
        return;
    };
    let input = bk
        .base()
        .read_nom::<ComputeAliasInput>(&TEZOSX_COMPUTE_ALIAS_INPUT_KEY);
    let result = match input {
        Ok(None) => {
            ComputeAliasResult::Error("compute_alias input not found".to_string())
        }
        Err(err) => ComputeAliasResult::Error(format!("cannot decode the input: {err}")),
        Ok(Some(input)) => match fetch_tezosx_configuration(&mut bk) {
            Ok(chain_config) => {
                compute_alias_from_input(&chain_config.init_registry(), input)
            }
            Err(err) => ComputeAliasResult::Error(format!(
                "cannot read the chain configuration: {err:?}"
            )),
        },
    };
    if let Err(err) = bk
        .base_mut()
        .store_bin(&TEZOSX_COMPUTE_ALIAS_RESULT_KEY, &result)
    {
        log!(
            Error,
            "Error writing the Tezos X compute_alias result: {:?}",
            err
        );
    }
}

fn compute_alias_from_input(
    registry: &impl Registry,
    input: ComputeAliasInput,
) -> ComputeAliasResult {
    let source_runtime = match input.target_runtime {
        RuntimeId::Tezos => RuntimeId::Ethereum,
        RuntimeId::Ethereum => RuntimeId::Tezos,
    };
    let alias_info = AliasInfo {
        runtime: input.target_runtime,
        native_address: canonicalize_native_address(
            source_runtime,
            &input.native_address,
        ),
    };
    match registry.compute_alias(&alias_info) {
        // The EVM runtime renders aliases EIP-55 checksummed; return the
        // canonical lowercase form. A b58check alias is case-sensitive.
        Ok(alias) => ComputeAliasResult::Success(canonicalize_native_address(
            input.target_runtime,
            &alias,
        )),
        Err(err) => ComputeAliasResult::Error(format!("{err:?}")),
    }
}

#[cfg(test)]
mod tests {
    use mir::ast::{Entrypoint, Micheline, Type};
    use mir::gas::Gas;
    use tezos_evm_runtime::runtime::MockKernelHost;
    use tezos_evm_runtime::runtime_keyspaces::RuntimeKeyspaces;

    /// The pinned vectors freeze the wire format shared with the node's
    /// `Run_code` module (`tezos_backend.ml`), which pins the same ones
    /// in `etherlink/bin_node/test/test_run_code_codec.ml` — keep the
    /// two in step, that is what makes them an oracle rather than a
    /// snapshot of this file's own derives.
    mod run_code_codec {
        use super::super::{
            run_code_from_input, run_code_params, RunCodeInput, RunCodeResult,
            RunCodeStorage,
        };
        use crate::blueprint_storage::{
            store_current_block_header, BlockHeader, BlueprintHeader, ChainHeader,
            EVMBlockHeader,
        };
        use crate::configuration::{fetch_tezosx_configuration, EVM_CHAIN_ID};
        use crate::load_keyspaces;
        use crate::storage::tests::store_evm_chain_id;
        use mir::ast::Micheline;
        use mir::gas::Gas;
        use mir::parser::Parser;
        use primitive_types::{H256, U256};
        use tezos_data_encoding::enc::BinWriter;
        use tezos_data_encoding::nom::NomReader;
        use tezos_evm_runtime::runtime::MockKernelHost;
        use tezos_evm_runtime::runtime_keyspaces::RuntimeKeyspaces;
        use tezos_execution::{RunCodeError, RunCodeOutput, TezlinkOperationGas};
        use tezos_protocol::contract::Contract;
        use tezos_smart_rollup::types::Timestamp;

        const KT1: &str = "KT1BRd2ka5q2cPRdXALtXD1QZ38CPam2j1ye";
        const KT1_SENDER: &str = "KT1Lc9a9E7vqt6XYtkUbrErDGLQ55HztXV5N";
        const TZ1: &str = "tz1Nw5nr152qddEjKT2dKBH8XcBMDAg72iLw";

        // Field by field: dynamic bytes (4-byte length prefix) for
        // script / storage / input, dynamic string for the entrypoint,
        // 4 raw bytes of chain id, 22 bytes of contract (`01` + KT1
        // hash + padding), int64 amount, then the six options (`00`
        // absent, `ff` + payload present).
        const FULL_INPUT: &str =
            "000000010200000001030000000200070000000764656661756c74f3d48b2a\
             011f2d825fdd9da219235510335e558520235f4f54000000000000000007\
             ff0183e44ba40860b4042688621bd56fbed9fa12e9c500\
             ff002422090f872dfd3a39471bb23f180e6dfed030f3\
             ff0000000000000063ff00000000000004d2ff0000000000000005ff0000002a";

        const BARE_INPUT: &str =
            "000000010200000001030000000200070000000764656661756c74f3d48b2a\
             011f2d825fdd9da219235510335e558520235f4f54000000000000000007\
             000000000000";

        // Variant tag, then the payload: dynamic bytes for the storage,
        // dynamic string for an error message.
        const SUCCESS_RESULT: &str = "0000000002000c";

        const EXECUTION_ERROR_RESULT: &str = "0100000010696c6c2d747970656420736372697074";

        const HOST_ERROR_RESULT: &str = "020000001273746f7261676520756e7265616461626c65";

        fn contract(b58: &str) -> Contract {
            Contract::from_b58check(b58).expect("valid address")
        }

        fn pkh(b58: &str) -> tezos_crypto_rs::public_key_hash::PublicKeyHash {
            tezos_crypto_rs::public_key_hash::PublicKeyHash::from_b58check(b58)
                .expect("valid pkh")
        }

        fn full_input() -> RunCodeInput {
            RunCodeInput {
                script: vec![0x02],
                storage: vec![0x03],
                // Micheline `int 7`.
                input: vec![0x00, 0x07],
                entrypoint: "default".to_string(),
                chain_id: tezos_crypto_rs::hash::ChainId::from([0xf3, 0xd4, 0x8b, 0x2a]),
                self_address: contract(KT1),
                amount: 7,
                sender: Some(contract(KT1_SENDER)),
                payer: Some(pkh(TZ1)),
                balance: Some(99),
                gas: Some(1234),
                now: Some(5),
                level: Some(42),
            }
        }

        fn micheline_bytes(micheline: Micheline<'_>) -> Vec<u8> {
            micheline
                .encode(&mut Gas::default())
                .expect("encoding fits the default gas budget")
                .expect("the value is encodable")
        }

        /// Runs `script` from `storage` with `input` on a host holding a
        /// current block header, as [`tezosx_run_code_fn`] does.
        fn run(
            host: &mut MockKernelHost,
            script: Micheline<'_>,
            storage: Micheline<'_>,
            input: Micheline<'_>,
        ) -> Result<RunCodeOutput, RunCodeError> {
            let mut rk = RuntimeKeyspaces::init(&mut *host).unwrap();
            store_evm_chain_id(rk.evm_world_state_mut(), &U256::from(EVM_CHAIN_ID))
                .unwrap();
            store_current_block_header(
                rk.common_world_state_mut(),
                &BlockHeader {
                    blueprint_header: BlueprintHeader {
                        number: 7.into(),
                        timestamp: Timestamp::from(10),
                    },
                    chain_header: ChainHeader::Eth(EVMBlockHeader {
                        hash: H256::zero(),
                        receipts_root: vec![],
                        transactions_root: vec![],
                    }),
                },
            )
            .unwrap();
            drop(rk);
            let mut bk = load_keyspaces(host).unwrap();
            let input = RunCodeInput {
                script: micheline_bytes(script),
                storage: micheline_bytes(storage),
                input: micheline_bytes(input),
                gas: None,
                ..full_input()
            };
            let chain_config = fetch_tezosx_configuration(&mut bk).unwrap();
            drop(bk);
            run_code_from_input(host, &chain_config, input)
        }

        /// The returned storage names the big map the run allocated.
        #[test]
        fn run_code_returns_the_resulting_storage() {
            let mut host = MockKernelHost::default();
            let parser = Parser::new();

            let result = run(
                &mut host,
                parser
                    .parse_top_level(
                        "parameter nat; storage (big_map nat nat); \
                         code { UNPAIR; PUSH nat 1; SOME; SWAP; UPDATE; \
                         NIL operation; PAIR }",
                    )
                    .unwrap(),
                parser.parse("{}").unwrap(),
                parser.parse("7").unwrap(),
            );

            assert_eq!(
                result.unwrap().storage,
                micheline_bytes(parser.parse("0").unwrap())
            );
        }

        // The flag of stateful accounts in `/base` enables SLH-DSA.
        #[test]
        fn run_code_accepts_slh_dsa_keys_only_with_stateful_accounts() {
            use tezos_smart_rollup_keyspace::{Key, KeySpace};
            let mut host = MockKernelHost::default();
            let parser = Parser::new();
            let mut run = |stateful_accounts_enabled| {
                let flag = Key::from_static(b"/feature_flags/enable_stateful_accounts");
                let mut base = crate::load_base(&mut host).unwrap();
                if stateful_accounts_enabled {
                    base.set(&flag, []).unwrap();
                }
                drop(base);
                run(
                    &mut host,
                    parser
                        .parse_top_level(
                            "parameter nat; storage unit; \
                             code { PUSH key \"SLpk1s8JAG7bvj8qEETpaRk9VnZ4n7F3U6dht9rLaJE73TSUeVbunb\"; \
                             DROP; CDR; NIL operation; PAIR }",
                        )
                        .unwrap(),
                    parser.parse("Unit").unwrap(),
                    parser.parse("7").unwrap(),
                )
                .map(|output| output.storage)
            };
            match run(false) {
                Err(RunCodeError::Execution(e)) => {
                    assert!(e.contains("SlhDsaDisabled"), "{e}")
                }
                other => panic!("SLH-DSA is refused, got {other:?}"),
            }
            assert_eq!(
                run(true).unwrap(),
                micheline_bytes(parser.parse("Unit").unwrap())
            );
        }

        fn bare_input() -> RunCodeInput {
            RunCodeInput {
                sender: None,
                payer: None,
                balance: None,
                gas: None,
                now: None,
                level: None,
                ..full_input()
            }
        }

        fn encode(input: &RunCodeInput) -> Vec<u8> {
            let mut bytes = Vec::new();
            input.bin_write(&mut bytes).expect("the input encodes");
            bytes
        }

        #[test]
        fn input_wire_format_is_pinned() {
            for (input, pinned) in
                [(full_input(), FULL_INPUT), (bare_input(), BARE_INPUT)]
            {
                assert_eq!(hex::encode(encode(&input)), pinned);
                // Against the literal, not against `encode`'s output:
                // decoding is the direction the kernel actually runs.
                let decoded = RunCodeInput::nom_read_exact(
                    &hex::decode(pinned).expect("valid hex"),
                )
                .expect("the pinned input decodes");
                assert_eq!(decoded, input);
            }
        }

        #[test]
        fn truncated_input_does_not_decode() {
            let bytes = encode(&full_input());
            RunCodeInput::nom_read_exact(&bytes[..bytes.len() / 2])
                .expect_err("a truncated input must not decode");
        }

        /// Every input the wire can carry but the runtime cannot honour,
        /// with the reason it is refused here rather than deeper in.
        #[test]
        fn rejects_out_of_range_inputs() {
            let cases: [(&str, RunCodeInput, &str); 5] = [
                (
                    "an implicit `self`",
                    RunCodeInput {
                        self_address: contract(TZ1),
                        ..full_input()
                    },
                    "must be a KT1",
                ),
                (
                    // Narrower than L1, which accepts pre-epoch
                    // timestamps: `now` is rendered into
                    // `X-Tezos-Timestamp`, which the EVM side reads as a
                    // u64.
                    "a negative `now`",
                    RunCodeInput {
                        now: Some(-5),
                        ..full_input()
                    },
                    "must not be negative",
                ),
                (
                    "a negative `amount`",
                    RunCodeInput {
                        amount: -1,
                        ..full_input()
                    },
                    "must not be negative",
                ),
                (
                    "a negative `balance`",
                    RunCodeInput {
                        balance: Some(-1),
                        ..full_input()
                    },
                    "must not be negative",
                ),
                (
                    "a negative `gas`",
                    RunCodeInput {
                        gas: Some(-1),
                        ..full_input()
                    },
                    "must not be negative",
                ),
            ];
            for (label, input, expected) in cases {
                let err = match run_code_params(input, 0, 0, false) {
                    Ok(_) => panic!("{label} must not validate"),
                    Err(err) => err,
                };
                assert!(
                    err.contains(expected),
                    "{label}: expected an error mentioning {expected:?}, got {err:?}"
                );
            }
        }

        #[test]
        fn clamps_gas_to_the_operation_cap() {
            let params = |gas| {
                run_code_params(
                    RunCodeInput {
                        gas,
                        ..full_input()
                    },
                    0,
                    0,
                    false,
                )
                .expect("validates")
            };
            assert_eq!(params(None).milligas, TezlinkOperationGas::MAX_LIMIT);
            assert_eq!(
                params(Some(i64::MAX)).milligas,
                TezlinkOperationGas::MAX_LIMIT
            );
            assert_eq!(params(Some(1234)).milligas, 1_234_000);
        }

        /// Absent options must fall back, not zero out — a `0` would
        /// silently run at the epoch / level 0.
        #[test]
        fn absent_options_fall_back_to_the_block() {
            let params =
                run_code_params(bare_input(), 1234, 42, false).expect("validates");
            assert_eq!(params.now.as_u64(), 1234);
            assert_eq!(params.level.block_number, 42);
            assert!(params.sender.is_none());
            assert!(params.payer.is_none());
            assert_eq!(params.balance, None);
        }

        #[test]
        fn result_wire_format_is_pinned() {
            let encode = |result: &RunCodeResult| {
                let mut bytes = Vec::new();
                result.bin_write(&mut bytes).expect("the result encodes");
                hex::encode(bytes)
            };
            let pinned = [
                (
                    RunCodeResult::Success(RunCodeStorage {
                        storage: vec![0x00, 0x0c],
                    }),
                    SUCCESS_RESULT,
                ),
                (
                    RunCodeResult::ExecutionError("ill-typed script".to_string()),
                    EXECUTION_ERROR_RESULT,
                ),
                (
                    RunCodeResult::HostError("storage unreadable".to_string()),
                    HOST_ERROR_RESULT,
                ),
            ];
            for (result, expected) in pinned {
                assert_eq!(encode(&result), expected);
            }
        }
    }
    use crate::load_base;
    use mir::parser::Parser;
    use std::collections::HashMap;
    use tezos_smart_rollup_keyspace::KeySpace;

    use crate::evm_node_entrypoint::tezosx_michelson_entrypoints_fn;

    use super::{
        encode_entrypoints_result, TEZOSX_ENTRYPOINTS_INPUT_KEY,
        TEZOSX_ENTRYPOINTS_RESULT_KEY,
    };
    use tezos_execution::enshrined_contracts::EnshrinedContracts;

    /// Decodes the output of `encode_entrypoints_result` back into a
    /// `(entrypoints, views)` pair, performing a full roundtrip through
    /// Micheline. The `views` map is keyed by view name and stores
    /// `(parameter_type, return_type)`.
    #[allow(clippy::type_complexity)]
    fn decode_result(
        bytes: &[u8],
    ) -> Option<(HashMap<String, Type>, HashMap<String, (Type, Type)>)> {
        let parser = Parser::new();
        let mut gas = Gas::default();
        let decode_type = |bytes: &[u8], gas: &mut Gas| -> Type {
            let micheline =
                Micheline::decode_raw(&parser.arena, bytes, &mut Gas::default())
                    .expect("unmetered Gas cannot OOG")
                    .expect("decode micheline");
            micheline.parse_ty(gas).expect("parse type")
        };
        let rlp = rlp::Rlp::new(bytes);
        assert!(rlp.is_list(), "expected RLP list");
        match rlp.item_count().expect("item count") {
            0 => None,
            1 => {
                let inner = rlp.at(0).expect("inner list");
                assert!(inner.is_list(), "expected inner RLP list");
                assert_eq!(
                    inner.item_count().expect("inner count"),
                    2,
                    "inner list must contain [entries, views]"
                );
                let entries_rlp = inner.at(0).expect("entries list");
                let views_rlp = inner.at(1).expect("views list");
                let entries_n = entries_rlp.item_count().expect("entries count");
                let mut entries = HashMap::with_capacity(entries_n);
                for i in 0..entries_n {
                    let pair = entries_rlp.at(i).expect("pair");
                    assert!(pair.is_list(), "expected pair to be a list");
                    assert_eq!(pair.item_count().expect("pair count"), 2);
                    let name_bytes: Vec<u8> =
                        pair.at(0).expect("name").as_val().expect("name val");
                    let type_bytes: Vec<u8> =
                        pair.at(1).expect("type").as_val().expect("type val");
                    let name = String::from_utf8(name_bytes).expect("utf8 name");
                    entries.insert(name, decode_type(&type_bytes, &mut gas));
                }
                let views_n = views_rlp.item_count().expect("views count");
                let mut views = HashMap::with_capacity(views_n);
                for i in 0..views_n {
                    let triple = views_rlp.at(i).expect("triple");
                    assert!(triple.is_list(), "expected triple to be a list");
                    assert_eq!(triple.item_count().expect("triple count"), 3);
                    let name_bytes: Vec<u8> =
                        triple.at(0).expect("name").as_val().expect("name val");
                    let param_bytes: Vec<u8> =
                        triple.at(1).expect("param").as_val().expect("param val");
                    let return_bytes: Vec<u8> =
                        triple.at(2).expect("return").as_val().expect("return val");
                    let name = String::from_utf8(name_bytes).expect("utf8 name");
                    views.insert(
                        name,
                        (
                            decode_type(&param_bytes, &mut gas),
                            decode_type(&return_bytes, &mut gas),
                        ),
                    );
                }
                Some((entries, views))
            }
            n => panic!("unexpected outer RLP list length: {n}"),
        }
    }

    /// Encode then decode a map of entrypoints (and no views),
    /// asserting the roundtrip preserves it.
    fn assert_roundtrip(map: HashMap<Entrypoint, Type>) {
        let expected: HashMap<String, Type> = map
            .iter()
            .map(|(k, v)| (k.to_string(), v.clone()))
            .collect();
        let encoded = encode_entrypoints_result(Some(map), vec![]).expect("encode ok");
        let (decoded, views) = decode_result(&encoded).expect("roundtrip should be Some");
        assert_eq!(decoded, expected);
        assert!(views.is_empty(), "no views expected");
    }

    #[test]
    fn test_encode_none() {
        let result = encode_entrypoints_result(None, vec![]).expect("encode ok");
        // RLP empty list: 0xc0
        assert_eq!(result, vec![0xc0]);
    }

    #[test]
    fn test_encode_empty_map() {
        let result =
            encode_entrypoints_result(Some(HashMap::new()), vec![]).expect("encode ok");
        // Must be distinct from None
        assert_ne!(
            result,
            encode_entrypoints_result(None, vec![]).expect("encode ok")
        );
        assert_roundtrip(HashMap::new());
    }

    #[test]
    fn test_encode_single_entry() {
        let mut map = HashMap::new();
        map.insert(
            Entrypoint::try_from("default").expect("valid"),
            Type::String,
        );
        assert_roundtrip(map);
    }

    #[test]
    fn test_encode_multiple_entries_same_type() {
        let ty = Type::new_pair(Type::String, Type::new_pair(Type::Bytes, Type::Int));
        let mut map = HashMap::new();
        map.insert(Entrypoint::try_from("transfer").expect("valid"), ty.clone());
        map.insert(Entrypoint::try_from("approve").expect("valid"), ty);
        assert_roundtrip(map);
    }

    #[test]
    fn test_encode_multiple_entries_different_types() {
        let mut map = HashMap::new();
        map.insert(
            Entrypoint::try_from("default").expect("valid"),
            Type::String,
        );
        map.insert(
            Entrypoint::try_from("transfer").expect("valid"),
            Type::new_pair(Type::Bytes, Type::Int),
        );
        map.insert(Entrypoint::try_from("approve").expect("valid"), Type::Nat);
        assert_roundtrip(map);
    }

    /// Regression test for the determinism guarantee documented on
    /// `encode_entrypoints_result`. The same logical input must produce
    /// byte-identical output regardless of `HashMap` insertion order
    /// (and, by extension, of any per-process hash-seed randomization),
    /// because the bytes end up in the rollup PVM state.
    #[test]
    fn test_encode_is_deterministic_regardless_of_insertion_order() {
        let entries = [
            ("alpha", Type::String),
            ("beta", Type::Nat),
            ("gamma", Type::Bytes),
            ("delta", Type::Int),
        ];

        let mut forward = HashMap::new();
        for (name, ty) in entries.iter() {
            forward.insert(Entrypoint::try_from(*name).expect("valid"), ty.clone());
        }

        let mut reversed = HashMap::new();
        for (name, ty) in entries.iter().rev() {
            reversed.insert(Entrypoint::try_from(*name).expect("valid"), ty.clone());
        }

        let encoded_forward =
            encode_entrypoints_result(Some(forward), vec![]).expect("encode ok");
        let encoded_reversed =
            encode_entrypoints_result(Some(reversed), vec![]).expect("encode ok");
        assert_eq!(encoded_forward, encoded_reversed);
    }

    /// Stronger guarantee: the encoded entries are emitted in
    /// lexicographic byte order of their names. Pinning the actual
    /// ordering catches any future change that might preserve
    /// determinism while shifting the canonical key (e.g. a switch to a
    /// non-byte-wise comparator that is invariant on ASCII but differs
    /// on multi-byte UTF-8).
    #[test]
    fn test_encode_emits_entries_in_lexicographic_byte_order() {
        let mut map = HashMap::new();
        map.insert(Entrypoint::try_from("zulu").expect("valid"), Type::Unit);
        map.insert(Entrypoint::try_from("alpha").expect("valid"), Type::Unit);
        map.insert(Entrypoint::try_from("mike").expect("valid"), Type::Unit);

        let encoded = encode_entrypoints_result(Some(map), vec![]).expect("encode ok");

        let outer = rlp::Rlp::new(&encoded);
        let inner = outer.at(0).expect("inner list");
        let entries_rlp = inner.at(0).expect("entries");
        let names: Vec<String> = (0..entries_rlp.item_count().expect("entry count"))
            .map(|i| {
                let pair = entries_rlp.at(i).expect("pair");
                let bytes: Vec<u8> =
                    pair.at(0).expect("name").as_val().expect("name val");
                String::from_utf8(bytes).expect("utf8 name")
            })
            .collect();

        assert_eq!(names, vec!["alpha", "mike", "zulu"]);
    }

    /// Sibling of the entrypoints determinism guarantee: views must
    /// also be emitted in lexicographic byte order of their names so
    /// the encoded bytes are canonical regardless of how the synthetic
    /// view enumeration is ordered at its source.
    #[test]
    fn test_encode_emits_views_in_lexicographic_byte_order() {
        let entries = HashMap::new();
        let views = vec![
            ("zulu", Type::Unit, Type::Unit),
            ("alpha", Type::Unit, Type::Unit),
            ("mike", Type::Unit, Type::Unit),
        ];

        let encoded = encode_entrypoints_result(Some(entries), views).expect("encode ok");

        let outer = rlp::Rlp::new(&encoded);
        let inner = outer.at(0).expect("inner list");
        let views_rlp = inner.at(1).expect("views");
        let names: Vec<String> = (0..views_rlp.item_count().expect("views count"))
            .map(|i| {
                let triple = views_rlp.at(i).expect("triple");
                let bytes: Vec<u8> =
                    triple.at(0).expect("name").as_val().expect("name val");
                String::from_utf8(bytes).expect("utf8 name")
            })
            .collect();

        assert_eq!(names, vec!["alpha", "mike", "zulu"]);
    }

    /// Round-trip a non-empty `views` list through the encoder.
    #[test]
    fn test_encode_views_roundtrip() {
        let entries = HashMap::new();
        let views = vec![(
            "staticcall_evm",
            Type::new_pair(Type::String, Type::Bytes),
            Type::Bytes,
        )];

        let encoded = encode_entrypoints_result(Some(entries), views).expect("encode ok");
        let (decoded_entries, decoded_views) =
            decode_result(&encoded).expect("Some result expected");
        assert!(decoded_entries.is_empty());
        let (param_ty, return_ty) = decoded_views
            .get("staticcall_evm")
            .expect("view must be present");
        assert_eq!(*param_ty, Type::new_pair(Type::String, Type::Bytes));
        assert_eq!(*return_ty, Type::Bytes);
    }

    fn run_entrypoints_query(addr_hash: &[u8]) -> Vec<u8> {
        // The node seeds the input and reads the result through the `/base`
        // keyspace, and `tezosx_michelson_entrypoints_fn` consumes/produces
        // them the same way.
        let mut host = MockKernelHost::default();
        let mut base = load_base(&mut host).unwrap();
        base.set(&TEZOSX_ENTRYPOINTS_INPUT_KEY, addr_hash)
            .expect("write input");
        let rk = RuntimeKeyspaces::init(&mut host).unwrap();
        tezosx_michelson_entrypoints_fn(rk.tez_accounts(), &mut base);
        base.get(&TEZOSX_ENTRYPOINTS_RESULT_KEY)
            .expect("entrypoints result should have been written")
    }

    // The upgrader, queried with stateful accounts enabled or not.
    fn query_upgrader(stateful_accounts_enabled: bool) -> Option<Vec<u8>> {
        let mut host = MockKernelHost::default();
        let mut base = load_base(&mut host).unwrap();
        base.set(
            &TEZOSX_ENTRYPOINTS_INPUT_KEY,
            EnshrinedContracts::Upgrader.address_hash_bytes(),
        )
        .expect("write input");
        if stateful_accounts_enabled {
            base.set(
                &crate::evm_node_entrypoint::Key::from_static(
                    b"/feature_flags/enable_stateful_accounts",
                ),
                [],
            )
            .expect("write flag");
        }
        let rk = RuntimeKeyspaces::init(&mut host).unwrap();
        tezosx_michelson_entrypoints_fn(rk.tez_accounts(), &mut base);
        base.get(&TEZOSX_ENTRYPOINTS_RESULT_KEY)
    }

    #[test]
    fn test_entrypoints_query_upgrader() {
        let result = query_upgrader(true).expect("the upgrader is described");
        let (entries, views) =
            decode_result(&result).expect("the upgrader has entrypoints");
        assert_eq!(entries.len(), 1);
        assert!(entries.contains_key("upgrade"));
        assert!(views.is_empty());
    }

    #[test]
    fn the_upgrader_is_not_described_without_stateful_accounts() {
        // RLP empty list: 0xc0, as for an unknown contract.
        assert_eq!(query_upgrader(false), Some(vec![0xc0]));
    }

    #[test]
    fn test_entrypoints_query_gateway() {
        let result = run_entrypoints_query(
            &EnshrinedContracts::TezosXGateway.address_hash_bytes(),
        );
        let (entries, views) = decode_result(&result).expect("gateway has entrypoints");
        assert_eq!(entries.len(), 4);
        assert!(!entries.contains_key("default"));
        assert!(entries.contains_key("call"));
        assert!(entries.contains_key("call_evm"));
        assert!(entries.contains_key("collect_result"));
        assert!(entries.contains_key("materialize_alias"));
        assert_eq!(views.len(), 3);

        // Synthetic view `staticcall_evm`: (pair string bytes) -> bytes.
        let (param_ty, return_ty) = views
            .get("staticcall_evm")
            .expect("staticcall_evm view must be exposed");
        assert_eq!(*param_ty, Type::new_pair(Type::String, Type::Bytes));
        assert_eq!(*return_ty, Type::Bytes);

        // Synthetic view `originOf`:
        //   (pair string nat) -> (or unit (or nat (pair nat string))).
        let (param_ty, return_ty) = views
            .get("originOf")
            .expect("originOf view must be exposed");
        assert_eq!(*param_ty, Type::new_pair(Type::String, Type::Nat));
        assert_eq!(
            *return_ty,
            Type::new_or(
                Type::Unit,
                Type::new_or(Type::Nat, Type::new_pair(Type::Nat, Type::String)),
            )
        );

        // Synthetic view `resolveAddress`:
        //   (pair string (pair nat nat)) -> (option (pair nat string)).
        let (param_ty, return_ty) = views
            .get("resolveAddress")
            .expect("resolveAddress view must be exposed");
        assert_eq!(
            *param_ty,
            Type::new_pair(Type::String, Type::new_pair(Type::Nat, Type::Nat))
        );
        assert_eq!(
            *return_ty,
            Type::new_option(Type::new_pair(Type::Nat, Type::String))
        );
    }

    #[test]
    fn test_entrypoints_query_unknown_contract_returns_none() {
        let unknown_kt1: [u8; 22] =
            hex::decode("01AABBCC000000000000000000000000000000000100")
                .unwrap()
                .try_into()
                .unwrap();
        let result = run_entrypoints_query(&unknown_kt1);
        // RLP empty list: 0xc0
        assert_eq!(result, vec![0xc0], "unknown contract should encode as None");
    }
}

#[cfg(test)]
mod compute_alias_tests {
    use super::{
        compute_alias_from_input, tezosx_compute_alias_fn, ComputeAliasInput,
        ComputeAliasResult, RuntimeId, TEZOSX_COMPUTE_ALIAS_INPUT_KEY,
        TEZOSX_COMPUTE_ALIAS_RESULT_KEY,
    };
    use crate::load_base;
    use crate::registry_impl::RegistryImpl;
    use primitive_types::U256;
    use tezos_crypto_rs::hash::ChainId;
    use tezos_data_encoding::enc::BinWriter;
    use tezos_data_encoding::nom::NomReader;
    use tezos_evm_runtime::runtime::MockKernelHost;
    use tezos_smart_rollup_keyspace::KeySpace;

    const TZ1: &str = "tz1aygVpocoeEMU89vXk92sMHqPYFNZVgvrh";
    /// Recoverable alias of [`TZ1`], from tz-alias-recovery's `frozen.json`.
    const TZ1_ALIAS: &str = "0x0ea7865238580e0d8f0d2ca196d3b672dea705ad";

    /// `target_runtime = Ethereum`, `native_address = TZ1`.
    const INPUT: &str =
        "0100000024747a3161796756706f636f65454d55383976586b3932734d48715059464e5a5667767268";
    /// `Success(TZ1_ALIAS)`.
    const SUCCESS_RESULT: &str =
        "000000002a307830656137383635323338353830653064386630643263613139366433623637326465613730356164";
    /// `Error("bad input")`.
    const ERROR_RESULT: &str = "010000000962616420696e707574";

    fn registry() -> RegistryImpl {
        RegistryImpl::new(U256::from(1337), ChainId::default())
    }

    fn compute(target_runtime: RuntimeId, native_address: &str) -> ComputeAliasResult {
        let input = ComputeAliasInput {
            target_runtime,
            native_address: native_address.to_string(),
        };
        compute_alias_from_input(&registry(), input)
    }

    #[test]
    fn input_wire_format_is_pinned() {
        let input = ComputeAliasInput {
            target_runtime: RuntimeId::Ethereum,
            native_address: TZ1.to_string(),
        };
        let mut bytes = Vec::new();
        input.bin_write(&mut bytes).expect("the input encodes");
        assert_eq!(hex::encode(&bytes), INPUT);
        let decoded =
            ComputeAliasInput::nom_read_exact(&hex::decode(INPUT).expect("valid hex"))
                .expect("the pinned input decodes");
        assert_eq!(decoded, input);
    }

    #[test]
    fn result_wire_format_is_pinned() {
        let encode = |result: ComputeAliasResult| {
            let mut bytes = Vec::new();
            result.bin_write(&mut bytes).expect("the result encodes");
            hex::encode(bytes)
        };
        assert_eq!(
            encode(ComputeAliasResult::Success(TZ1_ALIAS.to_string())),
            SUCCESS_RESULT
        );
        assert_eq!(
            encode(ComputeAliasResult::Error("bad input".to_string())),
            ERROR_RESULT
        );
    }

    #[test]
    fn evm_alias_of_an_implicit_account_is_recoverable() {
        assert_eq!(
            compute(RuntimeId::Ethereum, TZ1),
            ComputeAliasResult::Success(TZ1_ALIAS.to_string())
        );
    }

    #[test]
    fn michelson_alias_ignores_the_evm_address_case() {
        let lower = compute(
            RuntimeId::Tezos,
            "0x0ea7865238580e0d8f0d2ca196d3b672dea705ad",
        );
        let ComputeAliasResult::Success(alias) = &lower else {
            panic!("expected an alias, got {lower:?}")
        };
        assert!(alias.starts_with("KT1"), "unexpected alias {alias}");
        assert_eq!(
            compute(
                RuntimeId::Tezos,
                "0x0EA7865238580E0D8F0D2CA196D3B672DEA705AD"
            ),
            lower
        );
    }

    #[test]
    fn undecodable_input_is_an_error() {
        let mut host = MockKernelHost::default();
        let mut base = load_base(&mut host).unwrap();
        base.set(&TEZOSX_COMPUTE_ALIAS_INPUT_KEY, [0x07]).unwrap();
        drop(base);

        tezosx_compute_alias_fn(&mut host.host);

        let base = load_base(&mut host).unwrap();
        let result = base.get(&TEZOSX_COMPUTE_ALIAS_RESULT_KEY).unwrap();
        // The tag of `ComputeAliasResult::Error`, see `ERROR_RESULT`.
        assert_eq!(result.first(), Some(&0x01));
    }
}

#[cfg(test)]
mod simulation_tests {
    // Tests write account records whole to set up their state.
    #![allow(clippy::disallowed_methods)]

    use super::{
        tezosx_simulate_fn, TEZOSX_SIMULATION_INPUT_KEY, TEZOSX_SIMULATION_RESULT_KEY,
    };
    use crate::blueprint_storage::{
        store_current_block_header, BlockHeader, BlueprintHeader, ChainHeader,
        EVMBlockHeader,
    };
    use crate::configuration::EVM_CHAIN_ID;
    use crate::load_base;
    use crate::storage::tests::store_evm_chain_id;
    use primitive_types::U256;
    use rlp::RlpStream;
    use tezos_crypto_rs::hash::SecretKeyEd25519;
    use tezos_data_encoding::enc::BinWriter;
    use tezos_ethereum::rlp_helpers::append_bool;
    use tezos_evm_runtime::runtime::MockKernelHost;
    use tezos_evm_runtime::runtime_keyspaces::RuntimeKeyspaces;
    use tezos_execution::account_storage::{
        key_to_tezos_account, set_tezos_account_info_at, TezosAccountInfo,
    };
    use tezos_smart_rollup::types::{PublicKey, PublicKeyHash};
    use tezos_smart_rollup_encoding::timestamp::Timestamp;
    use tezos_smart_rollup_keyspace::KeySpace;
    use tezos_tezlink::block::TezBlock;
    use tezos_tezlink::operation::{
        sign_operation, ManagerOperation, ManagerOperationContentConv, Operation,
        OperationContent, RevealContent,
    };
    use tezosx_types::{Mutez, RuntimeId};

    /// The simulation reads the live header and writes its result.
    #[test]
    fn simulation_reads_the_current_block_header_in_common_world_state() {
        let pkh =
            PublicKeyHash::from_b58check("tz1KqTpEZ7Yob7QbPE4Hy4Wo8fHG8LhKxZSx").unwrap();
        let pk = PublicKey::from_b58check(
            "edpkuBknW28nW72KG6RoHtYW7p12T6GKc7nAbwYX5m8Wd9sDVC9yav",
        )
        .unwrap();
        let sk = SecretKeyEd25519::from_base58_check(
            "edsk3gUfUPyBSfrS9CCgmCiQsTCHGkviBDusMxDJstFtojtc1zcpsh",
        )
        .unwrap();
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        store_evm_chain_id(rk.evm_world_state_mut(), &U256::from(EVM_CHAIN_ID)).unwrap();
        store_current_block_header(
            rk.common_world_state_mut(),
            &BlockHeader {
                blueprint_header: BlueprintHeader {
                    number: 4.into(),
                    timestamp: Timestamp::from(10),
                },
                chain_header: ChainHeader::Eth(EVMBlockHeader::genesis_header()),
            },
        )
        .unwrap();
        set_tezos_account_info_at(
            rk.tez_accounts_mut(),
            &key_to_tezos_account(&pkh).unwrap(),
            TezosAccountInfo {
                balance: Mutez::try_from(10000_u64).unwrap(),
                nonce: 0,
                pub_key: None,
            },
        )
        .unwrap();
        drop(rk);
        let branch = TezBlock::genesis_block_hash();
        let content = vec![ManagerOperation {
            source: pkh,
            fee: 0u64.into(),
            counter: 1u64.into(),
            operation: OperationContent::Reveal(RevealContent { pk, proof: None }),
            gas_limit: 500u64.into(),
            storage_limit: 0u64.into(),
        }
        .into_manager_operation_content()];
        let signature = sign_operation(&sk, &branch, &content).unwrap();
        let operation = Operation {
            branch,
            content,
            signature,
        };
        let mut transaction = vec![RuntimeId::Tezos as u8];
        transaction.extend(operation.to_bytes().unwrap());
        let mut input = RlpStream::new_list(2);
        append_bool(&mut input, true);
        input.append(&transaction);
        let mut base = load_base(&mut host).unwrap();
        base.set(&TEZOSX_SIMULATION_INPUT_KEY, input.out()).unwrap();
        drop(base);

        tezosx_simulate_fn(&mut host.host);

        let base = load_base(&mut host).unwrap();
        assert!(base.get(&TEZOSX_SIMULATION_RESULT_KEY).is_some());
    }
}
