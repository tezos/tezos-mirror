// SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>
// SPDX-FileCopyrightText: 2026 Functori <contact@functori.com>
//
// SPDX-License-Identifier: MIT

use alloy_primitives::{Address, U256};
use revm_interpreter::Gas;
use tezos_crypto_rs::{hash::ContractKt1Hash, public_key::PublicKey};
use tezos_evm_logging::Level;
use tezos_smart_rollup_host::path::PathError;
use tezos_smart_rollup_keyspace::{KeyError, KeySpaceError};
use tezosx_types::StorageReadErrorKind;
use thiserror::Error;

use crate::{
    CustomPrecompileError, FaDepositWithProxy, IntoWithRemainder, PrecompileStateChanges,
};

/// Failure of a precompile read of the EVM accounts. Every failure reverts the
/// precompile call.
#[derive(Debug, Error)]
pub enum PrecompileStateError {
    #[error(transparent)]
    Path(#[from] PathError),
    /// A key of the read is not valid.
    #[error(transparent)]
    Key(#[from] KeyError),
    /// The value does not decode, or it is absent where the read requires one.
    #[error(transparent)]
    KeySpace(#[from] KeySpaceError<StorageReadErrorKind>),
}

impl From<KeySpaceError> for PrecompileStateError {
    fn from(e: KeySpaceError) -> Self {
        Self::KeySpace(e.into())
    }
}

impl IntoWithRemainder for PrecompileStateError {
    fn into_with_remainder(self, gas: Gas) -> CustomPrecompileError {
        CustomPrecompileError::Revert(self.to_string(), gas)
    }
}

pub trait DatabasePrecompileStateChanges {
    fn log_node_message(&mut self, level: Level, message: &str);
    fn global_counter(&self) -> Result<U256, PrecompileStateError>;
    fn ticket_balance(
        &self,
        ticket_hash: &U256,
        owner: &Address,
    ) -> Result<U256, PrecompileStateError>;
    fn sequencer(&self) -> Result<PublicKey, KeySpaceError<StorageReadErrorKind>>;
    fn governance_sequencer_upgrade_exists(&self) -> bool;
    /// Counter the next sequencer key change must be signed against, used to
    /// make a captured change calldata non-replayable once the key rotates again.
    fn sequencer_change_counter(&self) -> U256;
    fn deposit_in_queue(
        &self,
        deposit_id: &U256,
    ) -> Result<FaDepositWithProxy, PrecompileStateError>;
    fn ticketer(&self) -> Result<ContractKt1Hash, KeySpaceError<StorageReadErrorKind>>;
}

pub trait DatabaseCommitPrecompileStateChanges {
    fn commit(&mut self, etherlink_data: PrecompileStateChanges);
}
