// SPDX-FileCopyrightText: 2026 Trilitech <contact@trili.tech>
// SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>
//
// SPDX-License-Identifier: MIT

//! The upgrade of implicit accounts to stateful accounts.
//!
//! The account keeps its revealed key as its `default` key, and gets a rescue
//! key. Its revealed key signs an acknowledgment of the upgrade, and the
//! rescue key its proof of possession. A refused upgrade writes nothing.

use mir::ast::{AddressHash, TypedValue};
use mir::context::CtxTrait;
use tezos_crypto_rs::public_key::PublicKey;
use tezos_crypto_rs::signature::Signature;
use tezos_data_encoding::enc::{BinError, BinWriter};
use tezos_smart_rollup_keyspace::KeySpaceLoader;
use tezos_tezlink::key_name::{DEFAULT_KEY_NAME, RESCUE_KEY_NAME};
use tezos_tezlink::operation_result::{
    keyring_failwith, StatefulAccountError, TransferError, UpgraderError,
};

use crate::account_storage::{Manager, TezosImplicitAccount};
use crate::context::implicit_from_public_key_hash;
use crate::mir_ctx::{HasCrossRuntime, HasEnshrinedPaidStorage, HasOperationGas};
use crate::proof_of_possession::{check_proof_of_possession, ProofOfPossessionError};
use crate::rescue_key::check_consent;
use crate::stateful_account::Keyring;

/// The parameter of `%upgrade`.
struct UpgradeParameter {
    rescue_key: PublicKey,
    proof_of_possession: Signature,
    acknowledgment: Signature,
}

impl UpgradeParameter {
    /// `None` when `value` does not have the type of `%upgrade`.
    fn from_typed(value: &TypedValue) -> Option<Self> {
        let TypedValue::Pair(key, signatures) = value else {
            return None;
        };
        let TypedValue::Pair(proof, acknowledgment) = &**signatures else {
            return None;
        };
        match (&**key, &**proof, &**acknowledgment) {
            (
                TypedValue::Key(key),
                TypedValue::Signature(proof),
                TypedValue::Signature(acknowledgment),
            ) => Some(Self {
                rescue_key: key.clone(),
                proof_of_possession: proof.clone(),
                acknowledgment: acknowledgment.clone(),
            }),
            _ => None,
        }
    }
}

/// Checks that the source of the operation calls the upgrader itself, without
/// tez.
fn check_call<'a>(ctx: &impl CtxTrait<'a>) -> Result<(), UpgraderError> {
    let amount = ctx.amount();
    if amount != 0 {
        return Err(UpgraderError::NonZeroAmount { amount });
    }
    let source = ctx.source();
    let sender = ctx.sender();
    // This refuses every NAC too: its source is the null account, never its
    // sender.
    if sender != AddressHash::Implicit(source.clone()) {
        return Err(UpgraderError::NotDirectCall { sender, source });
    }
    Ok(())
}

fn encoding_error(error: BinError) -> TransferError {
    TransferError::MichelineSerializationError(error.to_string())
}

/// Returns the revealed key of `account`, which has no keyring.
fn upgradable_key<'host, Host: KeySpaceLoader + 'host>(
    ctx: &mut impl HasCrossRuntime<'host, Host>,
    account: &TezosImplicitAccount,
) -> Result<PublicKey, TransferError> {
    let source = || account.pkh().clone();
    let (rk, operation_gas) = ctx.keyspaces_and_gas();
    if account.has_keyring(rk.tez_accounts(), operation_gas)? {
        return Err(UpgraderError::AlreadyStateful { source: source() }.into());
    }
    let key = match account.manager_metered(rk.tez_accounts(), operation_gas)? {
        Manager::Revealed(key) => key,
        Manager::NotRevealed(_) => {
            return Err(UpgraderError::UnrevealedKey { source: source() }.into())
        }
    };
    match key {
        PublicKey::Ed25519(_) | PublicKey::Secp256k1(_) | PublicKey::P256(_) => Ok(key),
        // TODO: https://linear.app/tezos/issue/ENG-809
        // Upgrade the accounts with a BLS key.
        _ => Err(UpgraderError::UnsupportedKeyScheme { source: source() }.into()),
    }
}

/// Upgrades the source of the operation to a stateful account, for a call to
/// `%upgrade` with the parameter `value`.
pub(crate) fn upgrade<'a, 'host, Host: KeySpaceLoader + 'host>(
    ctx: &mut (impl CtxTrait<'a>
              + HasOperationGas
              + HasCrossRuntime<'host, Host>
              + HasEnshrinedPaidStorage),
    value: TypedValue<'a>,
) -> Result<(), TransferError> {
    check_call(ctx)?;
    let UpgradeParameter {
        rescue_key,
        proof_of_possession,
        acknowledgment,
    } = UpgradeParameter::from_typed(&value).ok_or_else(|| {
        // Not reached: the parameter is typechecked.
        TransferError::MichelineSerializationError(
            "unexpected value of the parameter of %upgrade".into(),
        )
    })?;
    // Free, and before the checks of the signatures.
    if !matches!(rescue_key, PublicKey::SlhDsa(_)) {
        return Err(StatefulAccountError::RescueKeyNotSlhDsa.into());
    }
    let source = ctx.source();
    let chain_id = ctx.chain_id();
    let account = implicit_from_public_key_hash(&source)?;
    let key = upgradable_key(ctx, &account)?;

    let rescue_key_bytes = rescue_key.to_bytes().map_err(encoding_error)?;
    let operation_gas = ctx.operation_gas();
    if !check_consent(
        operation_gas,
        &key,
        &acknowledgment,
        &source,
        &chain_id,
        &rescue_key_bytes,
    )? {
        return Err(UpgraderError::InvalidAcknowledgmentSignature { source }.into());
    }
    check_proof_of_possession(
        ctx.operation_gas(),
        &rescue_key,
        &proof_of_possession,
        &chain_id,
        &source,
    )
    .map_err(|e| match e {
        ProofOfPossessionError::OutOfGas(e) => TransferError::OutOfGas(e),
        // As L1, the error of a keyring given an invalid proof.
        ProofOfPossessionError::UnsupportedKeyScheme
        | ProofOfPossessionError::InvalidProof => {
            TransferError::MichelsonContractInterpretError(
                keyring_failwith("invalid_keyring_proof").into(),
            )
        }
    })?;

    let keyring = Keyring::new(vec![
        (DEFAULT_KEY_NAME.to_string(), key),
        (RESCUE_KEY_NAME.to_string(), rescue_key),
    ])?;
    // TODO: https://linear.app/tezos/issue/ENG-795
    // Authenticate the operations of the account with its keyring. Until then
    // its manager key stays, and signs them even if `default` changes.
    let (rk, operation_gas) = ctx.keyspaces_and_gas();
    let space =
        account.install_keyring(rk.tez_accounts_mut(), operation_gas, &keyring)?;
    ctx.add_enshrined_paid_storage(space.allocated_bytes);
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::mir_ctx::mock::MockCtx;
    use crate::test_utils::MockRegistry;
    use tezos_crypto_rs::PublicKeyWithHash;
    use tezos_evm_runtime::runtime::MockKernelHost;
    use tezos_evm_runtime::runtime_keyspaces::RuntimeKeyspaces;
    use tezosx_interfaces::RuntimeId;
    use tezosx_journal::TezosXJournal;

    #[cfg(feature = "bls")]
    const BLS_KEY: &str =
        "BLpk1yoPpFtFF3jGUSn2GrGzgHVcj1cm5o6HTMwiqSjiTNFSJskXFady9nrdhoZzrG6ybXiTSK5G";

    /// The error of [`upgradable_key`] for the account of `key`, `revealed` or
    /// not, if it is one of the upgrader.
    fn refused(key: &PublicKey, revealed: bool) -> Option<UpgraderError> {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let account = implicit_from_public_key_hash(&key.pk_hash()).unwrap();
        if revealed {
            account
                .set_manager_public_key(rk.tez_accounts_mut(), key)
                .unwrap();
        }
        let mut journal = TezosXJournal::mock(RuntimeId::Ethereum);
        let registry = MockRegistry::new(String::new());
        let source = AddressHash::Implicit(key.pk_hash());
        let mut ctx = MockCtx::new(&mut rk, &mut journal, &registry, source, 0);
        match upgradable_key(&mut ctx, &account) {
            Err(TransferError::Upgrader(error)) => Some(error),
            _ => None,
        }
    }

    // The validation of operations already refuses an unrevealed source.
    #[test]
    fn an_unrevealed_account_does_not_upgrade() {
        let key = PublicKey::from_b58check(
            "edpkuBknW28nW72KG6RoHtYW7p12T6GKc7nAbwYX5m8Wd9sDVC9yav",
        )
        .unwrap();
        assert_eq!(
            refused(&key, false),
            Some(UpgraderError::UnrevealedKey {
                source: key.pk_hash()
            })
        );
        assert_eq!(refused(&key, true), None);
    }

    #[cfg(feature = "bls")]
    #[test]
    fn an_account_with_a_bls_key_does_not_upgrade() {
        let key = PublicKey::from_b58check(BLS_KEY).unwrap();
        assert_eq!(
            refused(&key, true),
            Some(UpgraderError::UnsupportedKeyScheme {
                source: key.pk_hash()
            })
        );
    }
}
