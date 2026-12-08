// SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>
// SPDX-FileCopyrightText: 2026 Functori <contact@functori.com>
//
// SPDX-License-Identifier: MIT

use evm_inspectors::error::InspectorError;
use evm_types::{CustomPrecompileAbort, CustomPrecompileError, IntoWithRemainder};
use revm::{
    bytecode::BytecodeDecodeError,
    context::{
        result::{EVMError, InvalidTransaction},
        tx::TxEnvBuildError,
    },
    database_interface::DBErrorMarker,
    interpreter::Gas,
    primitives::B256,
};
use tezos_data_encoding::enc::BinError;
use tezos_evm_runtime::runtime_keyspaces::BigMapError;
use tezos_evm_runtime::snapshot::SnapshotError;
use tezos_indexable_storage::IndexableStorageError;
use tezos_smart_rollup_host::runtime::RuntimeError;
use tezos_smart_rollup_keyspace::{ErrorKind, KeyError, KeySpaceError, ReadKind};
use tezosx_interfaces::{KernelStorageError, TezosXRuntimeError};
use tezosx_token::TokenError;
use tezosx_types::{GasConversionError, StorageReadErrorKind, Wei};
use thiserror::Error;

/// Failures from the EVM database when reading or writing storage
#[derive(Error, Debug, PartialEq, Eq)]
pub enum EvmDbError {
    #[error("Runtime error: {0}")]
    Runtime(#[from] RuntimeError),
    #[error(transparent)]
    Key(#[from] KeyError),
    #[error(transparent)]
    KeySpace(#[from] KeySpaceError<StorageReadErrorKind>),
    #[error("Bytecode at {hash} failed validation: {source}")]
    InvalidBytecode {
        hash: B256,
        source: BytecodeDecodeError,
    },
    /// The code of a legacy account does not validate during the migration of
    /// the account.
    #[error("Legacy bytecode at {hash} failed validation: {source}")]
    InvalidLegacyBytecode {
        /// The code hash of the account.
        hash: B256,
        /// Why the code does not validate.
        source: BytecodeDecodeError,
    },
    #[error("Bytes from storage had length {actual}, expected {expected}")]
    UnexpectedBytesLength { expected: usize, actual: usize },
    /// The origin of an account info record does not encode.
    #[error("Account origin does not encode: {0}")]
    OriginEncoding(BinError),
    #[error("Account balance overflow: balance={current}, amount={amount}")]
    BalanceOverflow { current: Wei, amount: Wei },
    #[error("Account balance underflow: balance={current}, amount={amount}")]
    BalanceUnderflow { current: Wei, amount: Wei },
    #[error("Commit ended in an inconsistent state")]
    CommitMismatch,
}

impl From<KeySpaceError> for EvmDbError {
    fn from(e: KeySpaceError) -> Self {
        Self::KeySpace(e.into())
    }
}

impl DBErrorMarker for EvmDbError {}

impl IntoWithRemainder for EvmDbError {
    fn into_with_remainder(self, gas: Gas) -> CustomPrecompileError {
        match self {
            EvmDbError::Runtime(e) => e.into_with_remainder(gas),
            // A stored value that does not decode is a fault of the state,
            // not of the call.
            EvmDbError::KeySpace(e)
                if matches!(
                    e.kind(),
                    ErrorKind::Read(ReadKind::Rlp(_) | ReadKind::Nom(_))
                ) =>
            {
                CustomPrecompileAbort::KeySpaceRead(e).into()
            }
            EvmDbError::InvalidLegacyBytecode { hash, source } => {
                CustomPrecompileAbort::InvalidBytecode { hash, source }.into()
            }
            // An origin that cannot encode is a fault of the stored state,
            // not a fault of the precompile call.
            EvmDbError::OriginEncoding(source) => {
                CustomPrecompileAbort::InvalidOrigin(source).into()
            }
            other => CustomPrecompileError::Revert(other.to_string(), gas),
        }
    }
}

/// Failures raised by the kernel around an EVM call:
/// - env construction
/// - fees
/// - parsing
/// - encoding
/// - validation
#[derive(Error, Debug, PartialEq, Eq)]
pub enum EvmKernelError {
    #[error(transparent)]
    Key(#[from] KeyError),
    #[error(transparent)]
    KeySpace(#[from] KeySpaceError),
    #[error("Base fee per gas does not fit in u64")]
    BaseFeePerGasOverflow,
    #[error("Block number does not fit in u64")]
    SlotNumOverflow,
    #[error("Cannot bill the fees in gas: {0}")]
    GasForFees(#[from] GasConversionError),
    #[error("Insufficient gas to cover the non-execution fees (gas_limit={gas_limit}, gas_for_fees={gas_for_fees})")]
    GasToFeesUnderflow { gas_limit: u64, gas_for_fees: u64 },
    #[error("FA ticket creator encoding failed")]
    TicketCreatorEncoding,
    #[error("FA ticket contents encoding failed")]
    TicketContentsEncoding,
    #[error("FA ticket amount does not fit in U256")]
    TicketAmountOverflow,
    #[error("FA deposit routing info has an unsupported length ({actual})")]
    InvalidRoutingInfoLength { actual: usize },
    #[error("Deposit receiver address conversion failed")]
    DepositReceiverConversion,
    #[error("Authorization list cannot be empty per EIP-7702")]
    EmptyAuthorizationList,
    #[error("Access list has already been set for this context")]
    AccessListAlreadySet,
    #[error("Failed to build the transaction environment: {0}")]
    TxEnvBuild(#[from] TxEnvBuildError),
    #[error("Indexable storage push failed: {0}")]
    IndexableStorage(#[from] IndexableStorageError),
    /// A frame commit or revert failed on a snapshot of the
    /// Michelson accounts.
    #[error("Snapshot error: {0}")]
    Snapshot(#[from] SnapshotError),
    #[error("Failed to clear temporary big maps: {0}")]
    TemporaryBigMapCleanup(BigMapError),
    #[error("Michelson journal closed with {open_frames} frame(s) still open")]
    UnbalancedMichelsonJournal { open_frames: usize },
    #[error("Native-token move failed: {0}")]
    Token(#[from] TokenError<Wei>),
}

/// Failures collected while closing a transaction journal.
#[derive(Error, Debug, PartialEq, Eq)]
#[error("Journal close failed: {errors:?}")]
pub struct JournalCloseError {
    pub errors: Vec<EvmRunError>,
}

impl From<Vec<EvmRunError>> for JournalCloseError {
    fn from(errors: Vec<EvmRunError>) -> Self {
        Self { errors }
    }
}

/// Reasons for which REVM refuses a user transaction before executing
/// it. Such a transaction is invalid: it must be dropped, not abort the
/// block.
#[derive(Error, Debug, PartialEq, Eq)]
pub enum RevmTxRefusal {
    #[error("Invalid transaction: {0}")]
    Transaction(#[from] InvalidTransaction),
    #[error("Failed to build the transaction environment: {0}")]
    TxEnvBuild(#[from] TxEnvBuildError),
    #[error("Authorization list cannot be empty per EIP-7702")]
    EmptyAuthorizationList,
}

/// Outcome of `validate_user_transaction` for a transaction REVM can
/// judge: accepted, or refused at the transaction level.
#[derive(Debug, PartialEq, Eq)]
pub enum TxValidation {
    Accepted,
    Refused(RevmTxRefusal),
}

/// Top-level error from an EVM transaction run
#[derive(Error, Debug, PartialEq, Eq)]
pub enum EvmRunError {
    #[error(transparent)]
    JournalClose(#[from] JournalCloseError),
    #[error(transparent)]
    Kernel(#[from] EvmKernelError),
    /// Error originated by a DB call made from revm during execution
    #[error(transparent)]
    RevmDB(#[from] EVMError<EvmDbError>),
    /// Failure from a DB call made outside the VM
    #[error(transparent)]
    DB(#[from] EvmDbError),
}

impl From<RevmTxRefusal> for EvmRunError {
    fn from(refusal: RevmTxRefusal) -> Self {
        match refusal {
            RevmTxRefusal::Transaction(err) => EVMError::Transaction(err).into(),
            RevmTxRefusal::TxEnvBuild(err) => EvmKernelError::TxEnvBuild(err).into(),
            RevmTxRefusal::EmptyAuthorizationList => {
                EvmKernelError::EmptyAuthorizationList.into()
            }
        }
    }
}

impl From<EvmDbError> for KernelStorageError {
    fn from(e: EvmDbError) -> Self {
        KernelStorageError(e.to_string())
    }
}

impl From<EvmDbError> for TezosXRuntimeError {
    fn from(value: EvmDbError) -> Self {
        match value {
            EvmDbError::Runtime(err) => TezosXRuntimeError::Runtime(err),
            EvmDbError::Key(err) => TezosXRuntimeError::Key(err),
            EvmDbError::KeySpace(err) => TezosXRuntimeError::KeySpace(err),
            other => TezosXRuntimeError::Storage(other.into()),
        }
    }
}

impl From<EvmKernelError> for TezosXRuntimeError {
    fn from(value: EvmKernelError) -> Self {
        match value {
            EvmKernelError::Key(err) => TezosXRuntimeError::Key(err),
            EvmKernelError::KeySpace(err) => err.into(),
            EvmKernelError::Snapshot(err) => {
                TezosXRuntimeError::Snapshot(err.to_string())
            }
            other => TezosXRuntimeError::Custom(other.to_string()),
        }
    }
}

impl From<InspectorError> for EvmKernelError {
    fn from(value: InspectorError) -> Self {
        match value {
            InspectorError::KeySpace(err) => EvmKernelError::KeySpace(err),
            InspectorError::Key(err) => EvmKernelError::Key(err),
            InspectorError::IndexableStorage(err) => {
                EvmKernelError::IndexableStorage(err)
            }
        }
    }
}

impl From<InspectorError> for EvmRunError {
    fn from(value: InspectorError) -> Self {
        EvmRunError::Kernel(value.into())
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use tezos_crypto_rs::public_key::PublicKey;
    use tezos_data_encoding::nom::NomReader;
    use tezos_smart_rollup_keyspace::Key;

    fn keyspace_read_error(kind: ReadKind<StorageReadErrorKind>) -> EvmDbError {
        EvmDbError::KeySpace(KeySpaceError::read(
            &"/eth_accounts".parse().unwrap(),
            &Key::from_static(b"/info"),
            kind,
        ))
    }

    #[test]
    fn invalid_bytecode_outside_migration_reverts() {
        use revm::{bytecode::Bytecode, primitives::Bytes};

        let source =
            Bytecode::new_raw_checked(Bytes::from_static(&[0xef, 1, 0])).unwrap_err();
        let error = EvmDbError::InvalidBytecode {
            hash: B256::ZERO,
            source,
        };
        let gas = Gas::new(73);
        assert!(matches!(
            error.into_with_remainder(gas),
            CustomPrecompileError::Revert(_, remaining) if remaining == gas
        ));
    }

    /// Makes sure that a stored value that does not decode aborts the
    /// precompile call.
    #[test]
    fn keyspace_decoding_error_aborts() {
        let rlp = ReadKind::Rlp(rlp::DecoderError::RlpIsTooShort);
        let nom = ReadKind::Nom(PublicKey::nom_read_exact(&[]).unwrap_err());
        for kind in [rlp, nom] {
            assert!(matches!(
                keyspace_read_error(kind).into_with_remainder(Gas::new(0)),
                CustomPrecompileError::Abort(CustomPrecompileAbort::KeySpaceRead(_))
            ));
        }
    }

    /// Makes sure that a keyspace read error other than a decoding error
    /// reverts the precompile call.
    #[test]
    fn keyspace_not_found_reverts() {
        let error = keyspace_read_error(ReadKind::Ext(StorageReadErrorKind::NotFound));
        assert!(matches!(
            error.into_with_remainder(Gas::new(0)),
            CustomPrecompileError::Revert(_, _)
        ));
    }

    /// Makes sure that an origin encoding error aborts the precompile call.
    #[test]
    fn origin_encoding_error_aborts() {
        let origin =
            EvmDbError::OriginEncoding(BinError::custom("invalid origin".to_string()));
        assert!(matches!(
            origin.into_with_remainder(Gas::new(0)),
            CustomPrecompileError::Abort(CustomPrecompileAbort::InvalidOrigin(_))
        ));
    }
}
