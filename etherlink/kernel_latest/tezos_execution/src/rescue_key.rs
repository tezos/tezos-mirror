// SPDX-FileCopyrightText: 2026 Trilitech <contact@trili.tech>
// SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>
//
// SPDX-License-Identifier: MIT

//! Rescue keys of the accounts of the Michelson runtime.
//!
//! The upgrade of an implicit account to a stateful account attaches a
//! rescue key to it. The key of the account consents to it by signing a
//! readable statement, which names the account, the chain and the rescue
//! key, and which wallets show when they sign it.

use mir::ast::Micheline;
use mir::gas::{interpret_cost, tc_cost, OutOfGas};
use tezos_crypto_rs::hash::ChainId;
use tezos_crypto_rs::public_key::PublicKey;
use tezos_crypto_rs::public_key_hash::PublicKeyHash;
use tezos_crypto_rs::signature::Signature;
use tezos_crypto_rs::PublicKeySignatureVerifier;
use tezosx_interfaces::Milligas;

use crate::gas::{Cost, TezlinkOperationGas};

/// Returns the statement that the key of `account` signs to consent to its
/// upgrade on `chain_id`, with the rescue key of binary encoding `rescue_key`.
///
/// Clients build the same text to sign it, so its format is fixed.
pub fn consent_statement(
    account: &PublicKeyHash,
    chain_id: &ChainId,
    rescue_key: &[u8],
) -> String {
    format!(
        "Tezos: upgrade account {} on chain {} to a stateful account with rescue key {}. \
         The rescue key cannot recover a lost key. It can be used to recover the \
         funds of this account if the network deprecates an insecure signature scheme.",
        account.to_b58check(),
        chain_id.to_base58_check(),
        hex::encode(rescue_key)
    )
}

/// The bytes the consent signs: the Michelson `PACK` of `statement`.
pub fn consent_bytes(statement: &str) -> Option<Vec<u8>> {
    Micheline::String(statement.to_owned())
        .encode_for_pack()
        .ok()?
        .ok()
}

/// Returns whether `consent` is the signature by `account_key` of the
/// statement of the upgrade of `account` on `chain_id` with the rescue key
/// `rescue_key`.
///
/// It does not check that `account_key` is the key of `account`. It returns
/// `false` for a BLS key when the `bls` feature is off. The encoding of the
/// statement and the check of the signature are charged first.
pub fn check_consent(
    operation_gas: &mut TezlinkOperationGas,
    account_key: &PublicKey,
    consent: &Signature,
    account: &PublicKeyHash,
    chain_id: &ChainId,
    rescue_key: &[u8],
) -> Result<bool, OutOfGas> {
    // The Base58 forms in the statement.
    operation_gas.cast_and_consume_milligas(Milligas::new(u64::from(
        tc_cost::KEY_HASH_READABLE + tc_cost::CHAIN_ID_READABLE,
    )))?;
    let statement = consent_statement(account, chain_id, rescue_key);
    let encoding_cost =
        interpret_cost::micheline_encoding(&Micheline::String(statement.clone()))
            .map_err(|_| OutOfGas)?;
    operation_gas.cast_and_consume_milligas(Milligas::new(encoding_cost.into()))?;
    let Some(signed) = consent_bytes(&statement) else {
        return Ok(false);
    };
    operation_gas
        .consume(Cost::check_signature(account_key, &signed).map_err(|_| OutOfGas)?)?;
    Ok(account_key
        .verify_signature(consent, &signed)
        .unwrap_or(false))
}

#[cfg(test)]
mod tests {
    use super::*;
    use tezos_crypto_rs::hash::SecretKeyEd25519;

    const RESCUE_KEY: [u8; 56] = [7; 56];

    fn chain_id() -> ChainId {
        ChainId::from_base58_check("NetXZSsxBpMQeAT").unwrap()
    }

    fn bootstrap1() -> (PublicKeyHash, PublicKey, SecretKeyEd25519) {
        (
            PublicKeyHash::from_b58check("tz1KqTpEZ7Yob7QbPE4Hy4Wo8fHG8LhKxZSx").unwrap(),
            PublicKey::from_b58check(
                "edpkuBknW28nW72KG6RoHtYW7p12T6GKc7nAbwYX5m8Wd9sDVC9yav",
            )
            .unwrap(),
            SecretKeyEd25519::from_base58_check(
                "edsk3gUfUPyBSfrS9CCgmCiQsTCHGkviBDusMxDJstFtojtc1zcpsh",
            )
            .unwrap(),
        )
    }

    fn check_consent(
        account_key: &PublicKey,
        consent: &Signature,
        account: &PublicKeyHash,
        chain_id: &ChainId,
        rescue_key: &[u8],
    ) -> bool {
        super::check_consent(
            &mut TezlinkOperationGas::default(),
            account_key,
            consent,
            account,
            chain_id,
            rescue_key,
        )
        .unwrap()
    }

    fn sign(sk: &SecretKeyEd25519, statement: &str) -> Signature {
        Signature::from(sk.sign(consent_bytes(statement).unwrap()).unwrap())
    }

    #[test]
    fn the_statement_names_the_account_the_chain_and_the_rescue_key() {
        let (pkh, _, _) = bootstrap1();
        assert_eq!(
            consent_statement(&pkh, &chain_id(), &RESCUE_KEY),
            format!(
                "Tezos: upgrade account tz1KqTpEZ7Yob7QbPE4Hy4Wo8fHG8LhKxZSx on chain \
                 NetXZSsxBpMQeAT to a stateful account with rescue key {}. The rescue \
                 key cannot recover a lost key. It can be used to recover the funds of \
                 this account if the network deprecates an insecure signature scheme.",
                "07".repeat(56)
            )
        );
    }

    // The tag of packed data, the tag of a string, its length on 4 bytes
    // and its bytes.
    #[test]
    fn the_consent_signs_the_packed_statement() {
        let (pkh, _, _) = bootstrap1();
        let statement = consent_statement(&pkh, &chain_id(), &RESCUE_KEY);
        let length = u32::try_from(statement.len()).unwrap().to_be_bytes();
        assert_eq!(
            consent_bytes(&statement).unwrap(),
            [[0x05, 0x01].as_slice(), &length, statement.as_bytes()].concat()
        );
    }

    #[test]
    fn a_consent_is_valid_only_for_its_key_account_chain_and_rescue_key() {
        let (pkh, pk, sk) = bootstrap1();
        let consent = sign(&sk, &consent_statement(&pkh, &chain_id(), &RESCUE_KEY));
        assert!(check_consent(&pk, &consent, &pkh, &chain_id(), &RESCUE_KEY));
        // Another key.
        let other_key = PublicKey::from_b58check(
            "edpktzNbDAUjUk697W7gYg2CRuBQjyPxbEg8dLccYYwKSKvkPvjtV9",
        )
        .unwrap();
        assert!(!check_consent(
            &other_key,
            &consent,
            &pkh,
            &chain_id(),
            &RESCUE_KEY
        ));
        // Another account.
        let other_account =
            PublicKeyHash::from_b58check("tz1gjaF81ZRRvdzjobyfVNsAeSC6PScjfQwN").unwrap();
        assert!(!check_consent(
            &pk,
            &consent,
            &other_account,
            &chain_id(),
            &RESCUE_KEY
        ));
        // Another chain.
        let other_chain = ChainId::from_base58_check("NetXdQprcVkpaWU").unwrap();
        assert!(!check_consent(
            &pk,
            &consent,
            &pkh,
            &other_chain,
            &RESCUE_KEY
        ));
        // Another rescue key.
        assert!(!check_consent(&pk, &consent, &pkh, &chain_id(), &[8; 56]));
        // A signature of the statement itself, not of its `PACK`.
        let unpacked = Signature::from(
            sk.sign(consent_statement(&pkh, &chain_id(), &RESCUE_KEY))
                .unwrap(),
        );
        assert!(!check_consent(
            &pk,
            &unpacked,
            &pkh,
            &chain_id(),
            &RESCUE_KEY
        ));
    }
}
