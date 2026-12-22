// SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>
//
// SPDX-License-Identifier: MIT

//! The check of the proofs of possession of the keys that enter a keyring.

use tezos_crypto_rs::hash::ChainId;
use tezos_crypto_rs::public_key::PublicKey;
use tezos_crypto_rs::public_key_hash::PublicKeyHash;
use tezos_crypto_rs::signature::Signature;
use tezos_crypto_rs::PublicKeySignatureVerifier;
use tezos_tezlink::operation_result::{keyring_failwith, TransferError};
use tezos_tezlink::proof_of_possession::proof_of_possession_bytes;
use tezosx_interfaces::Milligas;
use thiserror::Error;

use crate::gas::{Cost, TezlinkOperationGas};

/// Why a proof of possession is refused.
#[derive(Error, Debug, PartialEq, Eq)]
pub enum ProofOfPossessionError {
    /// The key has a scheme without proof of possession here: BLS for now.
    #[error("no proof of possession of this scheme")]
    UnsupportedKeyScheme,
    /// The proof is not the signature of the key.
    #[error("invalid proof of possession")]
    InvalidProof,
    /// The gas ran out before the check of the signature.
    #[error(transparent)]
    OutOfGas(#[from] mir::gas::OutOfGas),
}

impl From<ProofOfPossessionError> for TransferError {
    /// As L1, a refused proof is the error of a keyring given an invalid proof.
    fn from(error: ProofOfPossessionError) -> Self {
        match error {
            ProofOfPossessionError::OutOfGas(e) => TransferError::OutOfGas(e),
            ProofOfPossessionError::InvalidProof => {
                TransferError::MichelsonContractInterpretError(
                    keyring_failwith("invalid_keyring_proof").into(),
                )
            }
            ProofOfPossessionError::UnsupportedKeyScheme => {
                TransferError::MichelsonContractInterpretError(
                    keyring_failwith("invalid_keyring_proof").into(),
                )
            }
        }
    }
}

/// Checks that `proof` is the proof of possession of `key` for `account` on
/// `chain_id`.
///
/// Fails first, before any check of the signature, with
/// `ProofOfPossessionError::UnsupportedKeyScheme` when `key` is a BLS key,
/// then with [`ProofOfPossessionError::InvalidProof`]. The serialization of
/// what is signed and the check of the signature are charged first.
pub fn check_proof_of_possession(
    operation_gas: &mut TezlinkOperationGas,
    key: &PublicKey,
    proof: &Signature,
    chain_id: &ChainId,
    account: &PublicKeyHash,
) -> Result<(), ProofOfPossessionError> {
    match key {
        PublicKey::Ed25519(_)
        | PublicKey::Secp256k1(_)
        | PublicKey::P256(_)
        | PublicKey::SlhDsa(_) => (),
        // TODO: https://linear.app/tezos/issue/ENG-809
        // Check the proofs of BLS keys.
        #[cfg(feature = "bls")]
        PublicKey::Bls(_) => return Err(ProofOfPossessionError::UnsupportedKeyScheme),
    }
    let signed = proof_of_possession_bytes(chain_id, account, key)
        .map_err(|_| ProofOfPossessionError::InvalidProof)?;
    // As L1, 32 milligas per byte to serialize what is signed.
    operation_gas.cast_and_consume_milligas(Milligas::new(
        (signed.len() as u64).saturating_mul(32),
    ))?;
    operation_gas
        .consume(Cost::check_signature(key, &signed).map_err(|_| mir::gas::OutOfGas)?)?;
    match key.verify_signature(proof, &signed) {
        Ok(true) => Ok(()),
        Ok(false) | Err(_) => Err(ProofOfPossessionError::InvalidProof),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use tezos_crypto_rs::hash::SecretKeyEd25519;
    use tezos_tezlink::proof_of_possession::PROOF_OF_POSSESSION_DOMAIN;
    use ProofOfPossessionError::*;

    fn chain_id() -> ChainId {
        ChainId::from_base58_check("NetXZSsxBpMQeAT").unwrap()
    }

    fn account() -> PublicKeyHash {
        PublicKeyHash::from_b58check("tz1KqTpEZ7Yob7QbPE4Hy4Wo8fHG8LhKxZSx").unwrap()
    }

    fn account_key() -> (PublicKey, SecretKeyEd25519) {
        (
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

    // A key other than the key of the account.
    fn key() -> (PublicKey, SecretKeyEd25519) {
        (
            PublicKey::from_b58check(
                "edpktzNbDAUjUk697W7gYg2CRuBQjyPxbEg8dLccYYwKSKvkPvjtV9",
            )
            .unwrap(),
            SecretKeyEd25519::from_base58_check(
                "edsk39qAm1fiMjgmPkw1EgQYkMzkJezLNewd7PLNHTkr6w9XA2zdfo",
            )
            .unwrap(),
        )
    }

    fn signed(key: &PublicKey) -> Vec<u8> {
        proof_of_possession_bytes(&chain_id(), &account(), key).unwrap()
    }

    #[test]
    fn a_proof_is_valid_only_for_its_key_account_and_chain() {
        let (key, sk) = key();
        let proof = Signature::from(sk.sign(signed(&key)).unwrap());
        let (chain_id, account) = (chain_id(), account());
        assert_eq!(
            check_proof_of_possession(
                &mut TezlinkOperationGas::default(),
                &key,
                &proof,
                &chain_id,
                &account
            ),
            Ok(())
        );
        // Another key: the key of the account does not prove the possession
        // of the key, nor the key for the key of the account.
        let (pk, account_sk) = account_key();
        assert_eq!(
            check_proof_of_possession(
                &mut TezlinkOperationGas::default(),
                &pk,
                &proof,
                &chain_id,
                &account
            ),
            Err(InvalidProof)
        );
        let by_account = Signature::from(account_sk.sign(signed(&key)).unwrap());
        assert_eq!(
            check_proof_of_possession(
                &mut TezlinkOperationGas::default(),
                &key,
                &by_account,
                &chain_id,
                &account
            ),
            Err(InvalidProof)
        );
        // Another account.
        let other_account =
            PublicKeyHash::from_b58check("tz1gjaF81ZRRvdzjobyfVNsAeSC6PScjfQwN").unwrap();
        assert_eq!(
            check_proof_of_possession(
                &mut TezlinkOperationGas::default(),
                &key,
                &proof,
                &chain_id,
                &other_account
            ),
            Err(InvalidProof)
        );
        // Another chain.
        let other_chain = ChainId::from_base58_check("NetXdQprcVkpaWU").unwrap();
        assert_eq!(
            check_proof_of_possession(
                &mut TezlinkOperationGas::default(),
                &key,
                &proof,
                &other_chain,
                &account
            ),
            Err(InvalidProof)
        );
        // A signature of the bytes without the domain.
        let without_domain = Signature::from(
            sk.sign(&signed(&key)[PROOF_OF_POSSESSION_DOMAIN.len()..])
                .unwrap(),
        );
        assert_eq!(
            check_proof_of_possession(
                &mut TezlinkOperationGas::default(),
                &key,
                &without_domain,
                &chain_id,
                &account
            ),
            Err(InvalidProof)
        );
    }

    // Proofs by a Secp256k1 and a P-256 key of secret key 1, made outside
    // the kernel.
    #[test]
    fn a_proof_of_each_accepted_scheme_is_valid() {
        for (key, proof) in [
            (
                "sppk7aEFdrScsCDxdaQ7Ev1JxpWZESrEK6UsWRhr79JfGKkPYGTsudN",
                "spsig16gZVYfAHVoZjVzTXobNXznCQvJmb1Rr1YQBQyRBczamGPBZN9x9qPZ4KSGxZGkqXx15pcrhrNK1SKdNNuSJhtZGitfVb2",
            ),
            (
                "p2pk67L57Q7vcgLkMrKXctFRKs5JSLR6qjiw1riJaFyakWpTv9QSkRf",
                "p2sigiWjKf93aa8ehc6Bw6rd3wMhccFEGv3powDynjFvFpCX4fveQ6ipH5zCtwmvATT8wzz4rA9XZd4xkLuBecpQVEBEE8PaZd",
            ),
        ] {
            let key = PublicKey::from_b58check(key).unwrap();
            let proof = Signature::from_base58_check(proof).unwrap();
            assert_eq!(
                check_proof_of_possession(&mut TezlinkOperationGas::default(), &key, &proof, &chain_id(), &account()),
                Ok(())
            );
        }
    }

    // A BLS signature of the bytes, valid as a signature, is not a proof.
    #[cfg(feature = "bls")]
    #[test]
    fn a_bls_key_has_no_proof_of_possession_here() {
        let (sk, pk) = tezos_crypto_rs::bls::keypair_from_ikm([7; 32]).unwrap();
        let key = PublicKey::Bls(pk);
        let proof = Signature::from(sk.sign(signed(&key)).unwrap());
        assert_eq!(key.verify_signature(&proof, &signed(&key)), Ok(true));
        assert_eq!(
            check_proof_of_possession(
                &mut TezlinkOperationGas::default(),
                &key,
                &proof,
                &chain_id(),
                &account()
            ),
            Err(UnsupportedKeyScheme)
        );
    }
}
