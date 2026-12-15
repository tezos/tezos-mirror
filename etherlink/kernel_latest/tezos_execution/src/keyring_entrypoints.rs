// SPDX-FileCopyrightText: 2026 Trilitech <contact@trili.tech>
// SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>
//
// SPDX-License-Identifier: MIT

//! The entrypoints of the keyring of a stateful account, as on L1.

use mir::ast::{Micheline, Type, TypedValue};
use mir::context::TypecheckingCtx;
use mir::typechecker::{typecheck_value, AllowForgedLazyStorageId};
use tezos_crypto_rs::hash::ChainId;
use tezos_crypto_rs::public_key::PublicKey;
use tezos_crypto_rs::public_key_hash::PublicKeyHash;
use tezos_crypto_rs::signature::Signature;
use tezos_tezlink::key_name::KeyName;
use tezos_tezlink::operation_result::{StatefulAccountError, TransferError};

use crate::gas::TezlinkOperationGas;
use crate::proof_of_possession::{check_proof_of_possession, ProofOfPossessionError};
use crate::stateful_account::{Keyring, MAX_KEYS};

/// An entrypoint of a keyring.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum KeyringEntrypoint {
    AddKey,
    RemoveKey,
}

impl KeyringEntrypoint {
    /// The entrypoint of a keyring named `name`, if any.
    pub fn from_name(name: &str) -> Option<Self> {
        match name {
            "add_key" => Some(Self::AddKey),
            "remove_key" => Some(Self::RemoveKey),
            _ => None,
        }
    }

    fn name(self) -> &'static str {
        match self {
            Self::AddKey => "add_key",
            Self::RemoveKey => "remove_key",
        }
    }

    fn parameter_type(self) -> Type {
        match self {
            Self::AddKey => NamedKey::michelson_type(),
            Self::RemoveKey => Type::String,
        }
    }
}

/// A key given to a keyring: its name, the key, and its proof of possession.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct NamedKey {
    pub name: String,
    pub key: PublicKey,
    pub proof_of_possession: Signature,
}

impl NamedKey {
    /// `pair string key signature`: a key with its proof of possession, as on L1.
    fn michelson_type() -> Type {
        Type::new_pair(Type::String, Type::new_pair(Type::Key, Type::Signature))
    }

    /// `None` when `value` does not have the type [`Self::michelson_type`].
    fn from_typed(value: &TypedValue) -> Option<Self> {
        let TypedValue::Pair(name, key_and_proof) = value else {
            return None;
        };
        let (TypedValue::String(name), TypedValue::Pair(key, proof)) =
            (&**name, &**key_and_proof)
        else {
            return None;
        };
        let (TypedValue::Key(key), TypedValue::Signature(proof)) = (&**key, &**proof)
        else {
            return None;
        };
        Some(NamedKey {
            name: name.clone(),
            key: key.clone(),
            proof_of_possession: proof.clone(),
        })
    }
}

/// A call to an entrypoint of a keyring, with its parameter.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum KeyringCall {
    AddKey(NamedKey),
    RemoveKey(String),
}

impl KeyringCall {
    /// The call that `param` makes to `entrypoint`, typed under the gas of
    /// `ctx`.
    ///
    /// Fails with [`TransferError::OutOfGas`] when the typing runs out of
    /// gas, and with [`TransferError::MirTypecheckingError`] when `param`
    /// does not have the type of the entrypoint.
    pub fn typecheck<'a>(
        entrypoint: KeyringEntrypoint,
        param: &Micheline<'a>,
        ctx: &mut impl TypecheckingCtx<'a>,
    ) -> Result<Self, TransferError> {
        let typed = typecheck_value(
            param,
            ctx,
            &entrypoint.parameter_type(),
            AllowForgedLazyStorageId::No,
        )?;
        // Not reached: the value has the type of the entrypoint.
        let unexpected = || {
            TransferError::MichelineSerializationError(format!(
                "unexpected value of the parameter of %{}",
                entrypoint.name()
            ))
        };
        match (entrypoint, &typed) {
            (KeyringEntrypoint::AddKey, value) => NamedKey::from_typed(value)
                .map(KeyringCall::AddKey)
                .ok_or_else(unexpected),
            (KeyringEntrypoint::RemoveKey, TypedValue::String(name)) => {
                Ok(KeyringCall::RemoveKey(name.clone()))
            }
            (KeyringEntrypoint::RemoveKey, _) => Err(unexpected()),
        }
    }

    /// The keyring that the call of `account` on `chain_id` makes of
    /// `keyring`, checked in the order of L1. The proofs of possession are
    /// charged to `operation_gas`.
    pub fn apply(
        self,
        mut keyring: Keyring,
        operation_gas: &mut TezlinkOperationGas,
        chain_id: &ChainId,
        account: &PublicKeyHash,
    ) -> Result<Keyring, TransferError> {
        match self {
            KeyringCall::AddKey(key) => {
                // Room for the key, its name, its proof, then the rules on
                // the set.
                if keyring.keys().len() >= MAX_KEYS {
                    return Err(StatefulAccountError::TooManyKeys.into());
                }
                KeyName::try_from(key.name.as_str()).map_err(TransferError::from)?;
                check_proof(operation_gas, &key, chain_id, account)?;
                keyring
                    .add_key(&key.name, key.key)
                    .map_err(TransferError::from)?;
                Ok(keyring)
            }
            KeyringCall::RemoveKey(name) => {
                keyring.remove_key(&name).map_err(TransferError::from)?;
                Ok(keyring)
            }
        }
    }
}

/// Checks the proof of possession of `key` for `account` on `chain_id`.
fn check_proof(
    operation_gas: &mut TezlinkOperationGas,
    key: &NamedKey,
    chain_id: &ChainId,
    account: &PublicKeyHash,
) -> Result<(), TransferError> {
    let result = check_proof_of_possession(
        operation_gas,
        &key.key,
        &key.proof_of_possession,
        chain_id,
        account,
    );
    // TODO: https://linear.app/tezos/issue/ENG-809
    // Check the proofs of BLS keys instead of refusing them.
    if let Err(ProofOfPossessionError::UnsupportedKeyScheme) = result {
        return Err(StatefulAccountError::UnsupportedBlsKey(key.name.clone()).into());
    }
    Ok(result?)
}
