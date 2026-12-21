// SPDX-FileCopyrightText: 2026 Trilitech <contact@trili.tech>
// SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>
//
// SPDX-License-Identifier: MIT

//! The entrypoints of the keyring of a stateful account, as on L1.

use mir::ast::{Micheline, Type, TypedValue};
use mir::context::TypecheckingCtx;
use mir::typechecker::{typecheck_value, AllowForgedLazyStorageId};
use tezos_tezlink::operation_result::{StatefulAccountError, TransferError};

use crate::stateful_account::Keyring;

/// An entrypoint of a keyring.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum KeyringEntrypoint {
    RemoveKey,
}

impl KeyringEntrypoint {
    /// The entrypoint of a keyring named `name`, if any.
    pub fn from_name(name: &str) -> Option<Self> {
        match name {
            "remove_key" => Some(Self::RemoveKey),
            _ => None,
        }
    }

    fn name(self) -> &'static str {
        match self {
            Self::RemoveKey => "remove_key",
        }
    }

    fn parameter_type(self) -> Type {
        match self {
            Self::RemoveKey => Type::String,
        }
    }
}

/// A call to an entrypoint of a keyring, with its parameter.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum KeyringCall {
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
        match (entrypoint, &typed) {
            (KeyringEntrypoint::RemoveKey, TypedValue::String(name)) => {
                Ok(KeyringCall::RemoveKey(name.clone()))
            }
            // Not reached: the value has the type of the entrypoint.
            (KeyringEntrypoint::RemoveKey, _) => {
                Err(TransferError::MichelineSerializationError(format!(
                    "unexpected value of the parameter of %{}",
                    entrypoint.name()
                )))
            }
        }
    }

    /// The keyring that the call makes of `keyring`, checked in the order
    /// of L1.
    pub fn apply(self, mut keyring: Keyring) -> Result<Keyring, StatefulAccountError> {
        match self {
            KeyringCall::RemoveKey(name) => {
                keyring.remove_key(&name)?;
                Ok(keyring)
            }
        }
    }
}
