// SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>
// SPDX-FileCopyrightText: 2026 Functori <contact@functori.com>
//
// SPDX-License-Identifier: MIT

use revm_interpreter::Gas;
use tezos_data_encoding::enc::BinError;
use tezos_smart_rollup_host::runtime::RuntimeError;
use tezos_smart_rollup_keyspace::KeySpaceError;
use tezosx_types::StorageReadErrorKind;
use thiserror::Error;

/// Actual errors that propagate up past the precompile boundary,
/// never caught by the provider.
#[derive(Debug, Error)]
pub enum CustomPrecompileAbort {
    #[error("Runtime error: {0}")]
    Runtime(RuntimeError),
    /// Bytecode in a legacy account failed validation during migration.
    #[error("Bytecode at {hash} failed validation: {source}")]
    InvalidBytecode {
        hash: alloy_primitives::B256,
        source: revm_interpreter::bytecode::BytecodeDecodeError,
    },
    /// A keyspace read failed.
    #[error(transparent)]
    KeySpaceRead(#[from] KeySpaceError<StorageReadErrorKind>),
    /// An account origin cannot encode.
    #[error("account origin cannot encode: {0}")]
    InvalidOrigin(#[from] BinError),
    #[error("cross-runtime call block abort: {0}")]
    Crac(String),
}

/// Outcome of a custom precompile call
#[derive(Debug)]
pub enum CustomPrecompileError {
    Revert(String, Gas),
    /// Revert with an ABI-encoded payload (e.g. a Solidity custom error
    /// from a sol! declaration).
    RevertWithData(Vec<u8>, Gas),
    OutOfGas,
    Abort(CustomPrecompileAbort),
}

impl From<CustomPrecompileAbort> for CustomPrecompileError {
    fn from(abort: CustomPrecompileAbort) -> Self {
        CustomPrecompileError::Abort(abort)
    }
}

/// Classify a source error into [`CustomPrecompileError`],
/// attaching the remaining `gas` to revert outcomes.
pub trait IntoWithRemainder {
    fn into_with_remainder(self, gas: Gas) -> CustomPrecompileError;
}

impl IntoWithRemainder for RuntimeError {
    fn into_with_remainder(self, _gas: Gas) -> CustomPrecompileError {
        CustomPrecompileError::Abort(CustomPrecompileAbort::Runtime(self))
    }
}
