// SPDX-FileCopyrightText: 2025 Functori <contact@functori.com>
//
// SPDX-License-Identifier: MIT

use super::{
    error::InspectorError,
    rlp_helpers::{append_option_canonical, append_u16_le, append_u64_le},
};

use revm::{
    context::{result::ExecutionResult, ContextTr},
    inspector::inspectors::GasInspector,
    interpreter::{
        interpreter::ReturnDataImpl,
        interpreter_types::{Jumps, LoopControl, MemoryTr},
        CallInputs, CallOutcome, CreateInputs, CreateOutcome, InstructionResult,
        Interpreter, InterpreterTypes, Stack,
    },
    primitives::{Address, Bytes, Log, B256},
    state::AccountInfo,
    Database, Inspector,
};
use rlp::{Decodable, DecoderError, Encodable, Rlp, RlpStream};
use tezos_ethereum::rlp_helpers::{check_list, decode_field, decode_option, next};
use tezos_evm_logging::{log, tracing::instrument, Level::Debug};
use tezos_indexable_storage::KeyspaceIndexableStorage;
use tezos_smart_rollup_keyspace::{KeyError, KeySpace};

use super::{
    storage::{
        store_return_value, store_struct_log, store_trace_failed, store_trace_gas,
        struct_logs_storage,
    },
    HasCommonWorldState,
};

const STRUCT_LOGGER_CONFIG_SIZE: usize = 5;

#[derive(Debug, Clone, Copy)]
pub struct StructLoggerInput {
    pub config: StructLoggerConfig,
    pub transaction_hash: Option<B256>,
}

impl Decodable for StructLoggerInput {
    fn decode(decoder: &Rlp) -> Result<Self, DecoderError> {
        let mut it = decoder.iter();
        check_list(decoder, STRUCT_LOGGER_CONFIG_SIZE)?;

        let transaction_hash: Option<primitive_types::H256> =
            decode_option(&next(&mut it)?, "transaction_hash")?;
        let enable_memory = decode_field(&next(&mut it)?, "enable_memory")?;
        let enable_return_data = decode_field(&next(&mut it)?, "enable_return_data")?;
        let disable_stack = decode_field(&next(&mut it)?, "disable_stack")?;
        let disable_storage = decode_field(&next(&mut it)?, "disable_storage")?;

        Ok(StructLoggerInput {
            transaction_hash: transaction_hash.map(|h| B256::from_slice(&h.0)),
            config: StructLoggerConfig {
                enable_return_data,
                enable_memory,
                disable_stack,
                disable_storage,
            },
        })
    }
}

#[derive(Debug, Clone, Copy)]
pub struct StructLoggerConfig {
    pub enable_memory: bool,
    pub enable_return_data: bool,
    pub disable_stack: bool,
    pub disable_storage: bool,
}

#[derive(Debug)]
pub struct StorageMapItem {
    pub address: Address,
    pub index: B256,
    pub value: B256,
}

impl Encodable for StorageMapItem {
    fn rlp_append(&self, stream: &mut RlpStream) {
        stream.begin_list(3);
        stream.append(&primitive_types::H160(*self.address.0));
        stream.append(&primitive_types::H256(self.index.0));
        stream.append(&primitive_types::H256(self.value.0));
    }
}

#[derive(Debug)]
pub struct StructLog {
    pub pc: u64,
    pub opcode: u8,
    pub gas: u64,
    pub gas_cost: u64,
    pub depth: u16,
    pub error: Option<Vec<u8>>,
    pub stack: Option<Vec<B256>>,
    pub return_data: Option<Vec<u8>>,
    pub memory: Option<Vec<u8>>,
    pub storage: Option<Vec<StorageMapItem>>,
}

impl StructLog {
    #[allow(clippy::too_many_arguments)]
    pub fn minimal_structure(
        pc: u64,
        opcode: u8,
        gas: u64,
        depth: u16,
        stack: Option<Vec<B256>>,
        return_data: Option<Vec<u8>>,
        memory: Option<Vec<u8>>,
        storage: Option<Vec<StorageMapItem>>,
    ) -> Self {
        StructLog {
            pc,
            opcode,
            gas,
            gas_cost: 0,
            depth,
            error: None,
            stack,
            return_data,
            memory,
            storage,
        }
    }

    pub fn complete(self, depth: u16, gas_cost: u64, error: Option<Vec<u8>>) -> Self {
        StructLog {
            depth,
            gas_cost,
            error,
            ..self
        }
    }

    pub fn store<KS>(
        &self,
        common_world_state: &mut KS,
        struct_logs: &KeyspaceIndexableStorage,
    ) where
        KS: KeySpace,
    {
        store_struct_log(common_world_state, self, struct_logs)
            .inspect_err(|err| log!(Debug, "Storing call trace failed with: {err:?}"))
            .ok();
    }
}

impl Encodable for StructLog {
    fn rlp_append(&self, stream: &mut RlpStream) {
        stream.begin_list(10);
        append_u64_le(stream, &self.pc);
        stream.append(&self.opcode);
        append_u64_le(stream, &self.gas);
        append_u64_le(stream, &self.gas_cost);
        append_u16_le(stream, &self.depth);
        stream.append(&self.error);
        append_option_canonical(stream, &self.stack, |s, l| {
            let l: Vec<primitive_types::H256> = l
                .iter()
                .map(|stack_element| primitive_types::H256(stack_element.0))
                .collect();
            s.append_list(&l)
        });
        stream.append(&self.return_data);
        stream.append(&self.memory);
        append_option_canonical(stream, &self.storage, |s, l| s.append_list(l));
    }
}

pub struct StructLogger {
    config: StructLoggerConfig,
    pub transaction_hash: Option<B256>,
    /// Storage of the struct logs of `transaction_hash`.
    struct_logs: KeyspaceIndexableStorage,
    struct_log: Option<StructLog>,
    execution_address: Address,
    gas_inspector: GasInspector,
    /// Number of call frames open, entered by `call`/`create` and left by
    /// `call_end`/`create_end`.
    depth: u16,
}

impl StructLogger {
    /// Returns the struct logger of `transaction_hash`.
    ///
    /// Errors when the keys of its struct logs exceed the maximum key size.
    pub fn new(
        config: StructLoggerConfig,
        transaction_hash: Option<B256>,
    ) -> Result<Self, KeyError> {
        let struct_logs = struct_logs_storage(&transaction_hash)?;
        Ok(Self {
            config,
            transaction_hash,
            struct_logs,
            struct_log: None,
            execution_address: Address::ZERO,
            gas_inspector: GasInspector::new(),
            depth: 0,
        })
    }

    #[instrument(skip_all)]
    pub fn store_outcome<KS>(
        common_world_state: &mut KS,
        is_success: bool,
        output: Option<&Bytes>,
        gas_used: u64,
        transaction_hash: Option<B256>,
    ) -> Result<(), InspectorError>
    where
        KS: KeySpace,
    {
        store_trace_failed(common_world_state, is_success, &transaction_hash)?;
        store_trace_gas(common_world_state, gas_used, &transaction_hash)?;
        if let Some(return_value) = output {
            store_return_value(common_world_state, return_value, &transaction_hash)?;
        };
        Ok(())
    }

    pub fn finalize<KS>(
        &mut self,
        common_world_state: &mut KS,
        result: &ExecutionResult,
    ) -> Result<(), InspectorError>
    where
        KS: KeySpace,
    {
        Self::store_outcome(
            common_world_state,
            result.is_success(),
            result.output(),
            result.tx_gas_used(),
            self.transaction_hash,
        )
    }

    pub fn inject_log(&mut self, _log: Log) {}

    pub fn fake_top_level_call(&mut self, _caller: Address, _gas_limit: u64) {}

    pub fn fake_top_level_call_end(&mut self, _gas_spent: u64, _status: bool) {}

    pub fn discard_fake_top_level_call(&mut self) {}
}

fn to_structured_stack(st: &Stack) -> Vec<B256> {
    let stack: Vec<B256> = st
        .data()
        .iter()
        .map(|e| B256::from_slice(e.to_be_bytes::<32>().as_slice()))
        .collect();
    stack
}

impl<CTX, INTR> Inspector<CTX, INTR> for StructLogger
where
    CTX: ContextTr<Db: HasCommonWorldState>,
    INTR: InterpreterTypes<Stack = Stack, ReturnData = ReturnDataImpl, Memory: MemoryTr>,
{
    fn initialize_interp(&mut self, interp: &mut Interpreter<INTR>, _: &mut CTX) {
        self.gas_inspector.initialize_interp(&interp.gas);
    }

    fn step(&mut self, interp: &mut Interpreter<INTR>, _: &mut CTX) {
        self.gas_inspector.step(&interp.gas);
        let depth = self.depth;
        let opcode = interp.bytecode.opcode();
        let is_sstore = opcode == 0x55;

        let struct_log = StructLog::minimal_structure(
            interp.bytecode.pc() as u64,
            opcode,
            interp.gas.remaining(),
            depth,
            if !self.config.disable_stack {
                Some(to_structured_stack(&interp.stack))
            } else {
                None
            },
            if self.config.enable_return_data {
                Some(interp.return_data.0.to_vec())
            } else {
                None
            },
            if self.config.enable_memory {
                Some(interp.memory.slice(0..interp.memory.size()).to_vec())
            } else {
                None
            },
            if !self.config.disable_storage {
                let storage = if !is_sstore {
                    // Do not return [None], otherwise field will look like:
                    // "storage" : null, <-- this should happen if disable_storage = true
                    // instead of:
                    // "storage" : [],
                    vec![]
                } else {
                    let address = self.execution_address;
                    let mut stack = to_structured_stack(&interp.stack);
                    let index = stack.pop().unwrap_or_default();
                    let value = stack.pop().unwrap_or_default();
                    let storage_map_item = StorageMapItem {
                        address,
                        index,
                        value,
                    };
                    vec![storage_map_item]
                };
                Some(storage)
            } else {
                None
            },
        );

        self.struct_log = Some(struct_log);
    }

    fn step_end(&mut self, interp: &mut Interpreter<INTR>, context: &mut CTX) {
        let depth = self.depth;
        if let Some(struct_log) = std::mem::take(&mut self.struct_log) {
            self.gas_inspector.step_end(&interp.gas);
            let error = interp
                .bytecode
                .action()
                .as_ref()
                .and_then(|a| a.instruction_result())
                .filter(|ir| {
                    !matches!(
                        ir,
                        InstructionResult::Stop
                            | InstructionResult::Return
                            | InstructionResult::SelfDestruct
                    )
                })
                .map(|ir| format!("{ir:?}").as_bytes().to_vec());

            let struct_log =
                struct_log.complete(depth, self.gas_inspector.last_gas_cost(), error);
            struct_log
                .store(context.db_mut().common_world_state_mut(), &self.struct_logs);
        }
    }

    fn call(&mut self, _: &mut CTX, inputs: &mut CallInputs) -> Option<CallOutcome> {
        self.depth = self.depth.saturating_add(1);
        self.execution_address = inputs.bytecode_address;
        // NB: Always return [None] or else the result of the call will be overriden.
        None
    }

    fn create(
        &mut self,
        context: &mut CTX,
        inputs: &mut CreateInputs,
    ) -> Option<CreateOutcome> {
        self.depth = self.depth.saturating_add(1);
        if let Ok(Some(AccountInfo { nonce, .. })) =
            context.db_mut().basic(inputs.caller())
        {
            self.execution_address = inputs.created_address(nonce);
        }
        // NB: Always return [None] or else the result of the create will be overriden.
        None
    }

    fn call_end(&mut self, _: &mut CTX, _: &CallInputs, outcome: &mut CallOutcome) {
        self.depth = self.depth.saturating_sub(1);
        self.gas_inspector.call_end(outcome);
    }

    fn create_end(&mut self, _: &mut CTX, _: &CreateInputs, outcome: &mut CreateOutcome) {
        self.depth = self.depth.saturating_sub(1);
        self.gas_inspector.create_end(outcome);
    }
}
