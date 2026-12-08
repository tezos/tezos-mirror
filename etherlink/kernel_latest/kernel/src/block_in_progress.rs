// SPDX-FileCopyrightText: 2023 Marigold <contact@marigold.dev>
// SPDX-FileCopyrightText: 2023 Nomadic Labs <contact@nomadic-labs.com>
// SPDX-FileCopyrightText: 2023 Functori <contact@functori.com>
// SPDX-FileCopyrightText: 2024 Trilitech <contact@trili.tech>
//
// SPDX-License-Identifier: MIT

use crate::apply::{
    CrossRuntimeEffect, EthereumExecutionInfo, EvmCracEffect, RuntimeExecutionInfo,
    TezosExecutionInfo, TransactionReceiptInfo,
};
use crate::block_storage;
use crate::blueprint_storage::{
    read_current_tez_block_header, store_current_tez_block_header, TezBlockHeader,
};
use crate::chains::{TezosXBlockConstants, TezosXTransaction};
use crate::error::Error;
use crate::error::TransferError::CumulativeGasUsedOverflow;
use crate::gas_price::base_fee_per_gas;
use crate::l2block::L2Block;
use crate::tick_model;
use alloy_consensus::proofs::ordered_trie_root_with_encoder;
use alloy_consensus::EMPTY_ROOT_HASH;
use anyhow::Context;
use primitive_types::{H160, H256, U256};
use revm::primitives::hardfork::SpecId;
use revm_etherlink::helpers::legacy::alloy_to_log;
use rlp::{Decodable, DecoderError, Encodable};
use std::collections::VecDeque;
use tezos_ethereum::block::{BlockConstants, BlockFees, EthBlock};
use tezos_ethereum::rlp_helpers::*;
use tezos_ethereum::transaction::{
    IndexedLog, TransactionHash, TransactionObject, TransactionReceipt,
    TransactionStatus, TransactionType, TRANSACTION_HASH_SIZE,
};
use tezos_ethereum::Bloom;
use tezos_evm_logging::{log, tracing::instrument, Level::*};
use tezos_evm_runtime::extensions::WithGas;
use tezos_evm_runtime::runtime_keyspaces::{BigMapsTreeHost, RuntimeKeyspaces};
use tezos_smart_rollup_encoding::timestamp::Timestamp;
use tezos_smart_rollup_keyspace::KeySpaceLoader;
use tezos_tezlink::block::{OperationsWithReceipts, TezBlock};
use tezos_tezlink::protocol::TARGET_TEZOS_PROTOCOL;

#[derive(Debug, PartialEq)]
/// Container for all data needed during block computation
pub struct BlockInProgress {
    /// block number
    pub number: U256,
    /// queue containing the transactions to execute
    pub tx_queue: VecDeque<TezosXTransaction>,
    /// list of transactions executed without issue
    pub valid_txs: Vec<TransactionHash>,
    pub delayed_txs: Vec<TransactionHash>,
    /// Gas accumulator of the block, which is the gas used by the block.
    pub cumulative_gas: U256,
    /// index for next transaction
    pub index: u32,
    /// Per-runtime index for Michelson operations (used in CRAC-IDs)
    pub michelson_index: u32,
    /// hash of the parent ethereum block
    pub ethereum_parent_hash: H256,
    /// logs bloom filter
    pub logs_bloom: Bloom,
    /// offset for the first log of the next transaction
    pub logs_offset: u64,
    /// Timestamp
    pub timestamp: Timestamp,
    /// The base fee, is adjusted before and after the computation of
    /// the block
    pub base_fee_per_gas: U256,
    /// Unit of gas used to execute transactions
    pub cumulative_execution_gas: U256,
    /// Cumulative receipts
    pub cumulative_receipts: Vec<TransactionReceipt>,
    /// Cumulative transactions objects
    pub cumulative_tx_objects: Vec<TransactionObject>,
    /// Cumulative Tezos operation receipts
    pub cumulative_tezos_operation_receipts: OperationsWithReceipts,
    /// Hash of the previous Tezos block (used for TezBlock chaining in EVM mode)
    pub tezos_parent_hash: H256,
}

impl Encodable for BlockInProgress {
    fn rlp_append(&self, stream: &mut rlp::RlpStream) {
        let BlockInProgress {
            number,
            tx_queue,
            valid_txs,
            delayed_txs,
            cumulative_gas,
            index,
            michelson_index,
            ethereum_parent_hash,
            logs_bloom,
            logs_offset,
            timestamp,
            base_fee_per_gas,
            cumulative_execution_gas,
            cumulative_receipts,
            cumulative_tx_objects: cumulative_objects,
            cumulative_tezos_operation_receipts,
            tezos_parent_hash,
        } = self;
        stream.begin_list(17);
        stream.append(number);
        append_queue(stream, tx_queue);
        append_txs(stream, valid_txs);
        append_txs(stream, delayed_txs);
        stream.append(cumulative_gas);
        stream.append(index);
        stream.append(michelson_index);
        stream.append(ethereum_parent_hash);
        stream.append(logs_bloom);
        stream.append(logs_offset);
        append_timestamp(stream, *timestamp);
        stream.append(base_fee_per_gas);
        stream.append(cumulative_execution_gas);
        append_receipts(stream, cumulative_receipts);
        append_tx_objects(stream, cumulative_objects);
        stream.append(cumulative_tezos_operation_receipts);
        stream.append(tezos_parent_hash);
    }
}

fn append_queue<Tx: Encodable>(stream: &mut rlp::RlpStream, queue: &VecDeque<Tx>) {
    stream.begin_list(queue.len());
    for transaction in queue {
        stream.append(transaction);
    }
}

fn append_txs(stream: &mut rlp::RlpStream, valid_txs: &[[u8; TRANSACTION_HASH_SIZE]]) {
    stream.begin_list(valid_txs.len());
    valid_txs.iter().for_each(|tx| {
        stream.append_iter(*tx);
    })
}

fn append_receipts(stream: &mut rlp::RlpStream, receipts: &[TransactionReceipt]) {
    stream.begin_list(receipts.len());
    receipts.iter().for_each(|receipt| {
        stream.append(receipt);
    })
}

fn append_tx_objects(stream: &mut rlp::RlpStream, objects: &[TransactionObject]) {
    stream.begin_list(objects.len());
    objects.iter().for_each(|object| {
        stream.append(object);
    })
}

impl Decodable for BlockInProgress {
    fn decode(decoder: &rlp::Rlp<'_>) -> Result<Self, rlp::DecoderError> {
        if !decoder.is_list() {
            return Err(DecoderError::RlpExpectedToBeList);
        }
        if decoder.item_count()? != 17 {
            return Err(DecoderError::RlpIncorrectListLen);
        }

        let mut it = decoder.iter();
        let number: U256 = decode_field(&next(&mut it)?, "number")?;
        let tx_queue: VecDeque<TezosXTransaction> = decode_queue(&next(&mut it)?)?;
        let valid_txs: Vec<TransactionHash> = decode_valid_txs(&next(&mut it)?)?;
        let delayed_txs: Vec<TransactionHash> = decode_valid_txs(&next(&mut it)?)?;
        let cumulative_gas: U256 = decode_field(&next(&mut it)?, "cumulative_gas")?;
        let index: u32 = decode_field(&next(&mut it)?, "index")?;
        let michelson_index: u32 = decode_field(&next(&mut it)?, "michelson_index")?;
        let ethereum_parent_hash: H256 =
            decode_field(&next(&mut it)?, "ethereum_parent_hash")?;
        let logs_bloom: Bloom = decode_field(&next(&mut it)?, "logs_bloom")?;
        let logs_offset: u64 = decode_field(&next(&mut it)?, "logs_offset")?;
        let timestamp = decode_timestamp(&next(&mut it)?)?;
        let base_fee_per_gas = decode_field(&next(&mut it)?, "base_fee_per_gas")?;
        let cumulative_execution_gas: U256 =
            decode_field(&next(&mut it)?, "cumulative_execution_gas")?;
        let cumulative_receipts: Vec<TransactionReceipt> =
            decode_receipts(&next(&mut it)?)?;
        let cumulative_tx_objects: Vec<TransactionObject> =
            decode_tx_objects(&next(&mut it)?)?;
        let cumulative_tezos_operation_receipts: OperationsWithReceipts =
            decode_field(&next(&mut it)?, "cumulative_tezos_operation_receipts")?;
        let tezos_parent_hash: H256 = decode_field(&next(&mut it)?, "tezos_parent_hash")?;

        let bip = Self {
            number,
            tx_queue,
            valid_txs,
            delayed_txs,
            cumulative_gas,
            index,
            michelson_index,
            ethereum_parent_hash,
            logs_bloom,
            logs_offset,
            timestamp,
            base_fee_per_gas,
            cumulative_execution_gas,
            cumulative_receipts,
            cumulative_tx_objects,
            cumulative_tezos_operation_receipts,
            tezos_parent_hash,
        };
        Ok(bip)
    }
}

fn decode_valid_txs(
    decoder: &rlp::Rlp<'_>,
) -> Result<Vec<[u8; TRANSACTION_HASH_SIZE]>, DecoderError> {
    if !decoder.is_list() {
        return Err(DecoderError::RlpExpectedToBeList);
    }
    let mut valid_txs = Vec::with_capacity(decoder.item_count()?);
    for item in decoder.iter() {
        let tx = decode_tx_hash(item)?;
        valid_txs.push(tx);
    }
    Ok(valid_txs)
}

fn decode_queue<Tx: Decodable>(
    decoder: &rlp::Rlp<'_>,
) -> Result<VecDeque<Tx>, DecoderError> {
    if !decoder.is_list() {
        return Err(DecoderError::RlpExpectedToBeList);
    }
    let mut queue = VecDeque::with_capacity(decoder.item_count()?);
    for item in decoder.iter() {
        let tx: Tx = item.as_val()?;
        queue.push_back(tx);
    }
    Ok(queue)
}

fn decode_receipts<Receipt: Decodable>(
    decoder: &rlp::Rlp<'_>,
) -> Result<Vec<Receipt>, DecoderError> {
    if !decoder.is_list() {
        return Err(DecoderError::RlpExpectedToBeList);
    }
    let mut receipts = Vec::with_capacity(decoder.item_count()?);
    for item in decoder.iter() {
        let receipt: Receipt = item.as_val()?;
        receipts.push(receipt);
    }
    Ok(receipts)
}

fn decode_tx_objects(
    decoder: &rlp::Rlp<'_>,
) -> Result<Vec<TransactionObject>, DecoderError> {
    if !decoder.is_list() {
        return Err(DecoderError::RlpExpectedToBeList);
    }
    let mut objects = Vec::with_capacity(decoder.item_count()?);
    for item in decoder.iter() {
        let object: TransactionObject = item.as_val()?;
        objects.push(object);
    }
    Ok(objects)
}

impl BlockInProgress {
    pub fn queue_length(&self) -> usize {
        self.tx_queue.len()
    }

    #[allow(clippy::too_many_arguments)]
    pub fn new_with_ticks(
        number: U256,
        ethereum_parent_hash: H256,
        tezos_parent_hash: H256,
        transactions: VecDeque<TezosXTransaction>,
        timestamp: Timestamp,
        base_fee_per_gas: U256,
    ) -> Self {
        Self {
            number,
            tx_queue: transactions,
            valid_txs: Vec::new(),
            delayed_txs: Vec::new(),
            cumulative_gas: U256::zero(),
            index: 0,
            michelson_index: 0,
            ethereum_parent_hash,
            logs_bloom: Bloom::default(),
            logs_offset: 0,
            timestamp,
            base_fee_per_gas,
            cumulative_execution_gas: U256::zero(),
            cumulative_receipts: Vec::new(),
            cumulative_tx_objects: Vec::new(),
            cumulative_tezos_operation_receipts: OperationsWithReceipts::default(),
            tezos_parent_hash,
        }
    }

    // constructor of raw structure, used in tests
    #[cfg(test)]
    pub fn new(
        number: U256,
        transactions: VecDeque<TezosXTransaction>,
        base_fee_per_gas: U256,
    ) -> Self {
        Self::new_with_ticks(
            number,
            H256::zero(),
            H256::zero(),
            transactions,
            Timestamp::from(0i64),
            base_fee_per_gas,
        )
    }

    /// Derive `BlockConstants` based on current block in progress.
    /// Number and timestamp are taken from `self`.
    #[allow(clippy::too_many_arguments)]
    pub fn constants(
        &self,
        chain_id: U256,
        minimum_base_fee_per_gas: U256,
        da_fee_per_byte: U256,
        gas_limit: u64,
        coinbase: H160,
        tezos_experimental_features: bool,
        spec_id: SpecId,
    ) -> BlockConstants {
        let timestamp = U256::from(self.timestamp.as_u64());
        let block_fees = BlockFees::new(
            minimum_base_fee_per_gas,
            self.base_fee_per_gas,
            da_fee_per_byte,
        );
        BlockConstants {
            number: self.number,
            coinbase,
            timestamp,
            gas_limit,
            block_fees,
            chain_id,
            tezos_experimental_features,
            prevrandao: None,
            spec_id,
        }
    }

    pub fn from_blueprint(
        blueprint: crate::blueprint::Blueprint,
        number: U256,
        ethereum_parent_hash: H256,
        tezos_parent_hash: H256,
        base_fee_per_gas: U256,
    ) -> Self {
        // filter transactions, dropping any transaction from other runtimes
        let transactions: Vec<TezosXTransaction> = blueprint.transactions;
        // blueprint is turn into a ring to allow popping from the front
        let ring = transactions.into();
        Self::new_with_ticks(
            number,
            ethereum_parent_hash,
            tezos_parent_hash,
            ring,
            blueprint.timestamp,
            base_fee_per_gas,
        )
    }

    /// Sum of the gas used by the receipts registered so far.
    fn cumulative_receipt_gas(&self) -> U256 {
        self.cumulative_receipts
            .last()
            .map_or_else(U256::zero, |receipt| receipt.cumulative_gas_used)
    }

    /// Adds the gas of a transaction to the gas used by the block, and returns
    /// the cumulative gas used of its receipt, which is not registered yet.
    fn add_gas(&mut self, block_gas: U256, receipt_gas: U256) -> Result<U256, Error> {
        self.cumulative_gas = self
            .cumulative_gas
            .checked_add(block_gas)
            .ok_or(Error::Transfer(CumulativeGasUsedOverflow))?;
        self.cumulative_receipt_gas()
            .checked_add(receipt_gas)
            .ok_or(Error::Transfer(CumulativeGasUsedOverflow))
    }

    pub fn register_delayed_transaction(&mut self, hash: TransactionHash) {
        self.delayed_txs.push(hash);
    }

    pub fn pop_tx(&mut self) -> Option<TezosXTransaction> {
        self.tx_queue.pop_front()
    }

    pub fn has_tx(&self) -> bool {
        !self.tx_queue.is_empty()
    }

    pub fn repush_tx(&mut self, tx: TezosXTransaction) {
        self.tx_queue.push_front(tx)
    }

    #[instrument(skip_all)]
    pub fn register_valid_transaction<Host>(
        &mut self,
        execution_info: RuntimeExecutionInfo,
        rk: &mut RuntimeKeyspaces<'_, Host>,
        michelson_to_evm_gas_multiplier: u64,
    ) -> Result<(), anyhow::Error>
    where
        Host: WithGas + KeySpaceLoader,
    {
        match execution_info {
            RuntimeExecutionInfo::Ethereum(EthereumExecutionInfo {
                receipt_info,
                tx_object,
                pending_crac_receipts,
            }) => {
                // account for the execution gas, which feeds both the host
                // budget and the base fee backlog
                let execution_gas_used = receipt_info.block_execution_gas_used;
                rk.host_mut().add_execution_gas(execution_gas_used);
                let cumulative_receipt_gas = self.add_gas(
                    receipt_info.block_gas_used,
                    receipt_info.overall_gas_used,
                )?;
                // keep track of execution gas used
                self.cumulative_execution_gas += execution_gas_used.into();

                // register transaction as done
                self.valid_txs.push(receipt_info.tx_hash);
                self.index += 1;

                // make receipt
                let receipt = self.make_receipt(receipt_info, cumulative_receipt_gas);
                let receipt_bloom_size: u64 =
                    tick_model::bloom_size(&receipt.logs).try_into()?;
                log!(Benchmarking, "bloom size: {}", receipt_bloom_size);
                // extend BIP's logs bloom
                self.logs_bloom.accrue_bloom(&receipt.logs_bloom);

                self.cumulative_receipts.push(receipt);
                self.cumulative_tx_objects.push(tx_object);

                // Append CRAC receipts (EVM→Michelson) to the Michelson runtime block.
                self.cumulative_tezos_operation_receipts
                    .list
                    .extend(pending_crac_receipts);
            }
            RuntimeExecutionInfo::Tezos(info) => {
                let status = if info.is_success() {
                    TransactionStatus::Success
                } else {
                    TransactionStatus::Failure
                };
                let TezosExecutionInfo {
                    op: operation_and_receipt,
                    cross_runtime_effects,
                    consumed_milligas,
                } = info;
                let cumulative_execution_gas =
                    crate::chains::michelson_milligas_to_evm_gas(
                        consumed_milligas,
                        michelson_to_evm_gas_multiplier,
                    );
                rk.host_mut().add_execution_gas(cumulative_execution_gas);
                self.cumulative_execution_gas += U256::from(cumulative_execution_gas);
                self.cumulative_tezos_operation_receipts
                    .list
                    .push(operation_and_receipt);
                self.michelson_index += 1;

                for effect in cross_runtime_effects {
                    match effect {
                        CrossRuntimeEffect::Evm(evm_effect) => {
                            self.register_crac_evm_transaction(evm_effect, status)?;
                        }
                    }
                }
            }
        };
        Ok(())
    }

    fn receipts_root(&self) -> Vec<u8> {
        if self.valid_txs.is_empty() {
            EMPTY_ROOT_HASH.to_vec()
        } else {
            // Can't use `calculate_receipt_root` because it use `Encodable2718` which we can't use
            // also because of `bytes::BufMut` which use floats
            ordered_trie_root_with_encoder(&self.cumulative_receipts, |obj, buf| {
                obj.encode_2718(buf)
            })
            .to_vec()
        }
    }

    fn transactions_root(&self) -> Vec<u8> {
        if self.valid_txs.is_empty() {
            EMPTY_ROOT_HASH.to_vec()
        } else {
            // Can't use `calculate_transactions_root` because it use `Encodable2718` which we can't use
            // also because of `bytes::BufMut` which use floats
            ordered_trie_root_with_encoder(&self.cumulative_tx_objects, |obj, buf| {
                obj.encode_2718(buf)
            })
            .to_vec()
        }
    }

    #[cfg_attr(feature = "benchmark", inline(never))]
    pub fn finalize_and_store<Host>(
        self,
        rk: &mut RuntimeKeyspaces<'_, Host>,
        block_constants: &TezosXBlockConstants,
        enable_tezos_runtime: bool,
    ) -> Result<L2Block, anyhow::Error>
    where
        Host: BigMapsTreeHost,
    {
        let michelson_commitment = crate::state_hash::michelson_ops_commitment(
            &self.cumulative_tezos_operation_receipts.list,
        );
        let blueprint_hash = crate::state_hash::blueprint_hash(
            &self.valid_txs,
            &self.delayed_txs,
            &michelson_commitment,
            self.timestamp,
        );
        let state_root =
            crate::state_hash::evm_state_hash(rk.eth_accounts(), &blueprint_hash);
        let receipts_root = self.receipts_root();
        block_storage::store_current_transactions_receipts(
            rk.evm_world_state_mut(),
            &self.cumulative_receipts,
        )?;
        let transactions_root = self.transactions_root();
        block_storage::store_current_transactions_objects(
            rk.evm_world_state_mut(),
            &self.cumulative_tx_objects,
        )?;
        let base_fee_per_gas = base_fee_per_gas(
            rk.common_world_state(),
            self.timestamp,
            block_constants
                .evm_runtime_block_constants
                .block_fees
                .minimum_base_fee_per_gas(),
        );

        if enable_tezos_runtime {
            let protocol = match read_current_tez_block_header(rk.tez_world_state())
                .context("Failed to read the current TezBlockHeader")?
            {
                Some(previous_header) => previous_header.next_protocol,
                None => TARGET_TEZOS_PROTOCOL,
            };
            let mut tezos_ops = self.cumulative_tezos_operation_receipts.list;
            crate::apply::renumber_nonces(&mut tezos_ops).map_err(|e| {
                anyhow::anyhow!(
                    "failed to assign block-wide internal-operation nonces: {e}"
                )
            })?;
            let tez_state_root =
                crate::state_hash::tez_accounts_state_hash(rk, &blueprint_hash)
                    .context("Failed to hash the Michelson runtime storage")?
                    .try_into()
                    .expect("tez_accounts_state_hash must be 32 bytes");
            let tez_block = TezBlock::new(
                protocol,
                TARGET_TEZOS_PROTOCOL,
                block_constants.michelson_runtime_block_constants.level,
                self.timestamp,
                self.tezos_parent_hash,
                tezos_ops,
                tez_state_root,
            )?;
            let new_header = TezBlockHeader {
                hash: H256(*tez_block.hash),
                next_protocol: tez_block.next_protocol,
            };
            let tez_block = L2Block::Tezlink(tez_block);
            // Maintain the live_blocks set for the Michelson runtime (branch validation).
            block_storage::store_current(
                rk.tez_world_state_mut(),
                &tez_block,
                true, // maintain_live_blocks
            )
            .context("Failed to store the Tezos block")?;
            store_current_tez_block_header(rk.tez_world_state_mut(), &new_header)
                .context("Failed to store the current TezBlockHeader")?;
        }

        let new_block = EthBlock::new(
            self.number,
            self.valid_txs,
            self.timestamp,
            self.ethereum_parent_hash,
            self.logs_bloom,
            transactions_root,
            state_root,
            receipts_root,
            self.cumulative_gas,
            &block_constants.evm_runtime_block_constants,
            base_fee_per_gas,
        );
        let new_block = L2Block::Etherlink(Box::new(new_block));
        block_storage::store_current(
            rk.evm_world_state_mut(),
            &new_block,
            false, // maintain_live_blocks
        )
        .context("Failed to store the current block")?;

        Ok(new_block)
    }

    pub fn make_receipt(
        &mut self,
        receipt_info: TransactionReceiptInfo,
        cumulative_receipt_gas: U256,
    ) -> TransactionReceipt {
        let TransactionReceiptInfo {
            tx_hash: hash,
            index,
            caller: from,
            to,
            execution_outcome,
            effective_gas_price,
            type_,
            ..
        } = receipt_info;

        let &mut Self {
            number: block_number,
            logs_offset,
            ..
        } = self;

        let is_success = execution_outcome.result.is_success();
        let contract_address = execution_outcome
            .result
            .created_address()
            .map(|x| H160(*x.0));
        let log_iter = execution_outcome.result.logs().iter().map(alloy_to_log);
        let logs: Vec<IndexedLog> = log_iter
            .enumerate()
            .map(|(i, log)| IndexedLog {
                log,
                index: i as u64 + logs_offset,
            })
            .collect();
        self.logs_offset += logs.len() as u64;
        TransactionReceipt {
            hash,
            index,
            block_number,
            from,
            to,
            cumulative_gas_used: cumulative_receipt_gas,
            effective_gas_price,
            gas_used: receipt_info.overall_gas_used,
            contract_address,
            logs_bloom: TransactionReceipt::logs_to_bloom(&logs),
            logs,
            type_,
            status: if is_success {
                TransactionStatus::Success
            } else {
                TransactionStatus::Failure
            },
        }
    }

    /// Build and register a fake EVM transaction from accumulated CRAC
    /// execution data. This transaction appears in the EVM block as if
    /// it were a regular transaction, carrying all logs emitted during
    /// cross-runtime calls from a foreign runtime.
    fn register_crac_evm_transaction(
        &mut self,
        effect: EvmCracEffect,
        status: TransactionStatus,
    ) -> Result<(), anyhow::Error> {
        let hash_bytes = effect.tx_hash;

        // Neutral envelope: `from == to == originator alias`, carrying no
        // value. The originator (`X-Tezos-Source`) is the only invariant,
        // top-level-meaningful identity across the op's crossings. The
        // per-crossing sender/target/amount — which vary and are held by
        // the senders, not the originator — are NOT collapsed into these
        // fields; they live in the `CrossRuntimeCallReceived` logs. A self-addressed,
        // zero-value tx asserts no spurious transfer edge (L2-1408).
        let from = effect.source;
        let to = Some(effect.source);
        let index = self.index;
        let block_number = self.number;
        let gas_used = effect.gas_used;

        // Build indexed logs from the accumulated CRAC logs.
        let logs: Vec<IndexedLog> = effect
            .logs
            .iter()
            .enumerate()
            .map(|(i, log)| IndexedLog {
                log: alloy_to_log(log),
                index: i as u64 + self.logs_offset,
            })
            .collect();
        self.logs_offset += logs.len() as u64;

        let logs_bloom = TransactionReceipt::logs_to_bloom(&logs);
        self.logs_bloom.accrue_bloom(&logs_bloom);

        // Account for the CRAC's gas *before* building the receipt so that
        // `cumulative_gas_used` is the running sum of the receipt gas up to
        // and including this transaction. This matches the ordering in
        // `register_valid_transaction`.
        let cumulative_receipt_gas = self.add_gas(gas_used, gas_used)?;

        let receipt = TransactionReceipt {
            hash: hash_bytes,
            index,
            block_number,
            from,
            to,
            cumulative_gas_used: cumulative_receipt_gas,
            effective_gas_price: U256::zero(),
            gas_used,
            contract_address: None,
            logs_bloom,
            logs,
            type_: TransactionType::Legacy,
            status,
        };

        let tx_object = TransactionObject {
            block_number,
            from,
            gas: gas_used,
            gas_price: U256::zero(),
            hash: hash_bytes,
            input: Vec::new(),
            nonce: 0,
            to,
            index,
            // Neutral envelope: see `from`/`to` above. Per-crossing
            // values are in the `CrossRuntimeCallReceived` logs, not here (L2-1408).
            value: U256::zero(),
            signature: None,
        };

        self.valid_txs.push(hash_bytes);
        self.index += 1;
        self.cumulative_receipts.push(receipt);
        self.cumulative_tx_objects.push(tx_object);

        Ok(())
    }

    #[cfg(test)]
    pub fn valid_txs(&self) -> Vec<[u8; TRANSACTION_HASH_SIZE]> {
        self.valid_txs.clone()
    }
}

#[cfg(test)]
mod tests {

    use super::BlockInProgress;
    use crate::bridge::Deposit;
    use crate::chains::TezosXTransaction;
    use crate::transaction::{Transaction, TransactionContent};
    use primitive_types::{H160, H256, U256};
    use rlp::{Decodable, Encodable, Rlp};
    use tezos_ethereum::{
        transaction::{TransactionType, TRANSACTION_HASH_SIZE},
        tx_common::EthereumTransactionCommon,
        tx_signature::TxSignature,
        Bloom,
    };
    use tezos_smart_rollup_encoding::timestamp::Timestamp;
    use tezos_tezlink::block::OperationsWithReceipts;
    use tezosx_types::Wei;

    fn new_sig_unsafe(v: u64, r: H256, s: H256) -> TxSignature {
        TxSignature::new(U256::from(v), r, s).unwrap()
    }

    fn dummy_etc(i: u8) -> EthereumTransactionCommon {
        EthereumTransactionCommon::new(
            TransactionType::Legacy,
            Some(U256::from(i)),
            u64::from(i),
            U256::from(i),
            U256::from(i),
            i.into(),
            None,
            U256::from(i),
            Vec::new(),
            vec![],
            None,
            Some(new_sig_unsafe(
                (36 + i * 2).into(), // need to be consistent with chain_id
                H256::from([i; 32]),
                H256::from([i; 32]),
            )),
        )
    }

    fn dummy_tx_eth(i: u8) -> TezosXTransaction {
        Transaction {
            tx_hash: [i; TRANSACTION_HASH_SIZE],
            content: TransactionContent::Ethereum(dummy_etc(i)),
        }
        .into()
    }

    fn dummy_tx_deposit(i: u8) -> TezosXTransaction {
        let deposit = Deposit {
            amount: Wei::from_u256(i.into()),
            receiver: crate::bridge::DepositReceiver::Ethereum(H160([i; 20])),
            inbox_level: 1,
            inbox_msg_id: 0,
        };
        Transaction {
            tx_hash: [i; TRANSACTION_HASH_SIZE],
            content: TransactionContent::Deposit(deposit),
        }
        .into()
    }

    #[test]
    fn test_encode_bip_ethereum() {
        let bip = BlockInProgress {
            number: U256::from(42),
            tx_queue: vec![dummy_tx_eth(1), dummy_tx_eth(8)].into(),
            valid_txs: vec![[2; TRANSACTION_HASH_SIZE], [9; TRANSACTION_HASH_SIZE]],
            delayed_txs: vec![],
            cumulative_gas: U256::from(3),
            index: 4,
            michelson_index: 0,
            ethereum_parent_hash: H256::from([5; 32]),
            logs_bloom: Bloom::default(),
            logs_offset: 33,
            timestamp: Timestamp::from(0i64),
            base_fee_per_gas: U256::from(21000u64),
            cumulative_execution_gas: U256::from(1),
            cumulative_receipts: vec![],
            cumulative_tx_objects: vec![],
            cumulative_tezos_operation_receipts: OperationsWithReceipts::default(),
            tezos_parent_hash: H256::zero(),
        };

        let encoded = bip.rlp_bytes();
        let expected = "f9028d2af8ecf87401f871a00101010101010101010101010101010101010101010101010101010101010101f84e01b84bf84901010180018026a00101010101010101010101010101010101010101010101010101010101010101a00101010101010101010101010101010101010101010101010101010101010101f87401f871a00808080808080808080808080808080808080808080808080808080808080808f84e01b84bf84908080880088034a00808080808080808080808080808080808080808080808080808080808080808a00808080808080808080808080808080808080808080808080808080808080808f842a00202020202020202020202020202020202020202020202020202020202020202a00909090909090909090909090909090909090909090909090909090909090909c0030480a00505050505050505050505050505050505050505050505050505050505050505b90100000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000002188000000000000000082520801c0c080a00000000000000000000000000000000000000000000000000000000000000000";

        pretty_assertions::assert_str_eq!(hex::encode(&encoded), expected);

        let bytes = hex::decode(expected).expect("Should be valid hex string");
        let decoder = Rlp::new(&bytes);
        let decoded =
            BlockInProgress::decode(&decoder).expect("Should have decoded data");
        assert_eq!(decoded, bip);
    }

    #[test]
    fn test_encode_bip_deposit() {
        let bip = BlockInProgress {
            number: U256::from(42),
            tx_queue: vec![dummy_tx_deposit(1), dummy_tx_deposit(8)].into(),
            valid_txs: vec![[2; TRANSACTION_HASH_SIZE], [9; TRANSACTION_HASH_SIZE]],
            delayed_txs: vec![[2; TRANSACTION_HASH_SIZE]],
            cumulative_gas: U256::from(3),
            index: 4,
            michelson_index: 0,
            ethereum_parent_hash: H256::from([5; 32]),
            logs_bloom: Bloom::default(),
            logs_offset: 0,
            timestamp: Timestamp::from(0i64),
            base_fee_per_gas: U256::from(21000u64),
            cumulative_execution_gas: U256::from(1),
            cumulative_receipts: vec![],
            cumulative_tx_objects: vec![],
            cumulative_tezos_operation_receipts: OperationsWithReceipts::default(),
            tezos_parent_hash: H256::zero(),
        };

        let encoded = bip.rlp_bytes();
        let expected = "f902442af882f83f01f83ca00101010101010101010101010101010101010101010101010101010101010101da02d8019401010101010101010101010101010101010101010180f83f01f83ca00808080808080808080808080808080808080808080808080808080808080808da02d8089408080808080808080808080808080808080808080180f842a00202020202020202020202020202020202020202020202020202020202020202a00909090909090909090909090909090909090909090909090909090909090909e1a00202020202020202020202020202020202020202020202020202020202020202030480a00505050505050505050505050505050505050505050505050505050505050505b90100000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000008088000000000000000082520801c0c080a00000000000000000000000000000000000000000000000000000000000000000";

        pretty_assertions::assert_str_eq!(hex::encode(&encoded), expected);

        let bytes = hex::decode(expected).expect("Should be valid hex string");
        let decoder = Rlp::new(&bytes);
        let decoded =
            BlockInProgress::decode(&decoder).expect("Should have decoded data");
        assert_eq!(decoded, bip);
    }

    #[test]
    fn test_encode_bip_mixed() {
        let bip = BlockInProgress {
            number: U256::from(42),
            tx_queue: vec![dummy_tx_eth(1), dummy_tx_deposit(8)].into(),
            valid_txs: vec![[2; TRANSACTION_HASH_SIZE], [9; TRANSACTION_HASH_SIZE]],
            delayed_txs: vec![],
            cumulative_gas: U256::from(3),
            index: 4,
            michelson_index: 0,
            ethereum_parent_hash: H256::from([5; 32]),
            logs_bloom: Bloom::default(),
            logs_offset: 4,
            timestamp: Timestamp::from(0i64),
            base_fee_per_gas: U256::from(21000u64),
            cumulative_execution_gas: U256::from(1),
            cumulative_receipts: vec![],
            cumulative_tx_objects: vec![],
            cumulative_tezos_operation_receipts: OperationsWithReceipts::default(),
            tezos_parent_hash: H256::zero(),
        };

        let encoded = bip.rlp_bytes();
        let expected =
            "f902582af8b7f87401f871a00101010101010101010101010101010101010101010101010101010101010101f84e01b84bf84901010180018026a00101010101010101010101010101010101010101010101010101010101010101a00101010101010101010101010101010101010101010101010101010101010101f83f01f83ca00808080808080808080808080808080808080808080808080808080808080808da02d8089408080808080808080808080808080808080808080180f842a00202020202020202020202020202020202020202020202020202020202020202a00909090909090909090909090909090909090909090909090909090909090909c0030480a00505050505050505050505050505050505050505050505050505050505050505b90100000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000488000000000000000082520801c0c080a00000000000000000000000000000000000000000000000000000000000000000";

        pretty_assertions::assert_str_eq!(hex::encode(&encoded), expected);

        let bytes = hex::decode(expected).expect("Should be valid hex string");
        let decoder = Rlp::new(&bytes);
        let decoded =
            BlockInProgress::decode(&decoder).expect("Should have decoded data");
        assert_eq!(decoded, bip);
    }

    fn amsterdam_receipt_info(
        i: u8,
        total: u64,
        refunded: u64,
        overall_gas_used: u64,
        block_gas_used: u64,
    ) -> (
        crate::apply::TransactionReceiptInfo,
        tezos_ethereum::transaction::TransactionObject,
    ) {
        use revm::context::result::{ExecutionResult, Output, ResultGas, SuccessReason};
        let result = ExecutionResult::Success {
            reason: SuccessReason::Stop,
            gas: ResultGas::default()
                .with_total_gas_spent(total)
                .with_refunded(refunded),
            logs: vec![],
            output: Output::Call(revm::primitives::Bytes::new()),
        };
        let hash = [i; TRANSACTION_HASH_SIZE];
        let info = crate::apply::TransactionReceiptInfo {
            tx_hash: hash,
            index: u32::from(i),
            execution_outcome: revm_etherlink::ExecutionOutcome {
                result,
                withdrawals: vec![],
            },
            caller: H160::zero(),
            to: None,
            effective_gas_price: U256::one(),
            type_: TransactionType::Legacy,
            overall_gas_used: U256::from(overall_gas_used),
            block_gas_used: U256::from(block_gas_used),
            block_execution_gas_used: total,
        };
        let object = tezos_ethereum::transaction::TransactionObject {
            block_number: U256::one(),
            from: H160::zero(),
            gas: U256::zero(),
            gas_price: U256::one(),
            hash,
            input: Vec::new(),
            nonce: 0,
            to: None,
            index: u32::from(i),
            value: U256::zero(),
            signature: None,
        };
        (info, object)
    }

    /// Below Amsterdam, the execution gas is the gas after refunds, so the host
    /// budget and the backlog input are unchanged by the refunds accounting.
    #[test]
    fn test_register_valid_transaction_execution_gas_without_amsterdam() {
        use tezos_evm_runtime::extensions::WithGas;
        use tezos_evm_runtime::runtime::MockKernelHost;
        use tezos_evm_runtime::runtime_keyspaces::RuntimeKeyspaces;

        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let mut bip =
            BlockInProgress::new(U256::from(1), Default::default(), U256::one());

        let (mut info, object) =
            amsterdam_receipt_info(1, 100_000, 40_000, 60_000, 60_000);
        info.block_execution_gas_used = 60_000;
        let execution = crate::apply::RuntimeExecutionInfo::Ethereum(
            crate::apply::EthereumExecutionInfo {
                receipt_info: info,
                tx_object: object,
                pending_crac_receipts: vec![],
            },
        );
        bip.register_valid_transaction(execution, &mut rk, 1)
            .unwrap();

        assert_eq!(bip.cumulative_execution_gas, U256::from(60_000u64));
        assert_eq!(rk.host_mut().executed_gas(), 60_000);
    }

    /// With refunds, the block, the host budget and the base fee backlog count
    /// the execution gas before refunds while the receipts count the gas the
    /// user is charged for.
    #[test]
    fn test_register_valid_transaction_gas_accumulators() {
        use tezos_evm_runtime::extensions::WithGas;
        use tezos_evm_runtime::runtime::MockKernelHost;
        use tezos_evm_runtime::runtime_keyspaces::RuntimeKeyspaces;

        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let mut bip =
            BlockInProgress::new(U256::from(1), Default::default(), U256::one());

        // 100_000 gas spent, 40_000 refunded: 60_000 charged, plus a DA fee
        // of 10_000 in the receipt and the block.
        let (info, object) = amsterdam_receipt_info(1, 100_000, 40_000, 70_000, 110_000);
        let execution = crate::apply::RuntimeExecutionInfo::Ethereum(
            crate::apply::EthereumExecutionInfo {
                receipt_info: info,
                tx_object: object,
                pending_crac_receipts: vec![],
            },
        );
        bip.register_valid_transaction(execution, &mut rk, 1)
            .unwrap();

        assert_eq!(bip.cumulative_gas, U256::from(110_000u64));
        assert_eq!(bip.cumulative_execution_gas, U256::from(100_000u64));
        assert_eq!(rk.host_mut().executed_gas(), 100_000);
        let r0 = bip.cumulative_receipts[0].clone();
        assert_eq!(r0.gas_used, U256::from(70_000u64));
        assert_eq!(r0.cumulative_gas_used, U256::from(70_000u64));

        // 50_000 spent, 10_000 refunded: 40_000 charged, DA fee of 5_000.
        let (info, object) = amsterdam_receipt_info(2, 50_000, 10_000, 45_000, 55_000);
        let execution = crate::apply::RuntimeExecutionInfo::Ethereum(
            crate::apply::EthereumExecutionInfo {
                receipt_info: info,
                tx_object: object,
                pending_crac_receipts: vec![],
            },
        );
        bip.register_valid_transaction(execution, &mut rk, 1)
            .unwrap();

        assert_eq!(bip.cumulative_gas, U256::from(165_000u64));
        assert_eq!(bip.cumulative_execution_gas, U256::from(150_000u64));
        assert_eq!(rk.host_mut().executed_gas(), 150_000);
        let r1 = &bip.cumulative_receipts[1];
        assert_eq!(r1.gas_used, U256::from(45_000u64));
        assert_eq!(r1.cumulative_gas_used, U256::from(115_000u64));
        // The receipts' cumulative gas is the sum of their gas used.
        assert_eq!(r1.cumulative_gas_used - r0.cumulative_gas_used, r1.gas_used);
    }

    fn dummy_crac_effect(gas_used: u64) -> crate::apply::EvmCracEffect {
        crate::apply::EvmCracEffect {
            tx_hash: [0u8; TRANSACTION_HASH_SIZE],
            logs: Vec::new(),
            source: H160::zero(),
            gas_used: U256::from(gas_used),
        }
    }

    /// A CRAC synthetic receipt must report the *post-transaction* receipt gas
    /// accumulator in `cumulative_gas_used`: the running sum of the receipt
    /// gas, its own included. This is a regression test for the bug where the
    /// accumulator was stamped into the receipt *before* the CRAC's own gas
    /// was added (L2-1478).
    #[test]
    fn test_crac_fake_receipt_cumulative_gas_includes_own_gas() {
        let mut bip =
            BlockInProgress::new(U256::from(1), Default::default(), U256::one());

        // Pre-existing block gas, apart from the receipts' gas.
        bip.cumulative_gas = U256::from(20u64);
        // Pre-existing execution gas, including the gas of the Michelson
        // operation these CRACs belong to: the Michelson arm of
        // `register_valid_transaction` accounts for it before dispatching the
        // effects.
        bip.cumulative_execution_gas = U256::from(50u64);

        // A prior receipt, as if a prior transaction had run.
        bip.register_crac_evm_transaction(
            dummy_crac_effect(80),
            super::TransactionStatus::Success,
        )
        .expect("CRAC registration should succeed");
        assert_eq!(bip.cumulative_gas, U256::from(100u64));

        bip.register_crac_evm_transaction(
            dummy_crac_effect(7),
            super::TransactionStatus::Success,
        )
        .expect("CRAC registration should succeed");

        assert_eq!(
            bip.cumulative_receipts[1].cumulative_gas_used,
            U256::from(87u64),
            "CRAC receipt must include its own gas in cumulative_gas_used"
        );

        // A second CRAC must keep the staircase monotonic.
        bip.register_crac_evm_transaction(
            dummy_crac_effect(13),
            super::TransactionStatus::Success,
        )
        .expect("CRAC registration should succeed");

        assert_eq!(
            bip.cumulative_receipts[2].cumulative_gas_used,
            U256::from(100u64),
            "consecutive CRAC receipts must accumulate gas monotonically"
        );

        assert_eq!(bip.cumulative_gas, U256::from(120u64));

        // The base-fee accumulator must be left untouched: the CRAC's gas is
        // the Michelson operation's own gas, already accounted for by the
        // caller. Re-adding it here would double-count it and inflate the
        // chain-wide base fee (L2-1873).
        assert_eq!(
            bip.cumulative_execution_gas,
            U256::from(50u64),
            "CRAC registration must not add to cumulative_execution_gas"
        );
    }

    /// A BiP holding a `None`-signature transaction object must round-trip, or
    /// a mid-block reboot in a block carrying a deposit or a cross-runtime call
    /// can never be resumed: the BiP is deleted only on the `Finished` path, so
    /// a decode failure on reload repeats on every run and wedges the rollup.
    ///
    /// The object is produced through the real CRAC path rather than built by
    /// hand, so the test stays honest if that path changes. Note that the
    /// existing `test_encode_bip_*` cases all leave `cumulative_tx_objects`
    /// empty, which is why they never caught this.
    #[test]
    fn bip_with_none_signature_object_should_reload() {
        let mut bip =
            BlockInProgress::new(U256::from(1), Default::default(), U256::one());

        bip.register_crac_evm_transaction(
            dummy_crac_effect(7),
            super::TransactionStatus::Success,
        )
        .expect("CRAC registration should succeed");

        assert!(
            bip.cumulative_tx_objects
                .iter()
                .any(|obj| obj.signature.is_none()),
            "the CRAC envelope should have produced a None-signature object"
        );

        let encoded = bip.rlp_bytes();
        let decoded = BlockInProgress::decode(&Rlp::new(&encoded))
            .expect("BiP with a None-signature tx object should be decodable");
        assert_eq!(decoded, bip);
    }
}
