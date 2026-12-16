// SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>
//
// SPDX-License-Identifier: MIT

//! The bytes that the proof of possession of a key signs.
//!
//! The proof of possession of a key, for an account on a chain, is its
//! signature of `"Tezos proof of possession" ‖ chain_id ‖ account ‖ key`.

use tezos_crypto_rs::hash::ChainId;
use tezos_crypto_rs::public_key::PublicKey;
use tezos_crypto_rs::public_key_hash::PublicKeyHash;
use tezos_data_encoding::enc::{BinError, BinWriter};

/// The prefix of the bytes that a proof of possession signs.
pub const PROOF_OF_POSSESSION_DOMAIN: &[u8] = b"Tezos proof of possession";

/// The bytes that the proof of possession of `key` for `account` on
/// `chain_id` signs: the account and the key in their binary encodings.
pub fn proof_of_possession_bytes(
    chain_id: &ChainId,
    account: &PublicKeyHash,
    key: &PublicKey,
) -> Result<Vec<u8>, BinError> {
    let mut bytes = PROOF_OF_POSSESSION_DOMAIN.to_vec();
    bytes.extend_from_slice(chain_id.as_ref());
    account.bin_write(&mut bytes)?;
    key.bin_write(&mut bytes)?;
    Ok(bytes)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn bytes_of(key: &str) -> Vec<u8> {
        let chain_id = ChainId::from_base58_check("NetXZSsxBpMQeAT").unwrap();
        let account =
            PublicKeyHash::from_b58check("tz1KqTpEZ7Yob7QbPE4Hy4Wo8fHG8LhKxZSx").unwrap();
        let key = PublicKey::from_b58check(key).unwrap();
        proof_of_possession_bytes(&chain_id, &account, &key).unwrap()
    }

    // The domain, the 4 bytes of the chain, the tag and hash of the account,
    // the tag and bytes of the key.
    fn expected(key: &str) -> Vec<u8> {
        [
            b"Tezos proof of possession".to_vec(),
            hex::decode("6252be4f").unwrap(),
            hex::decode("00").unwrap(),
            hex::decode("02298c03ed7d454a101eb7022bc95f7e5f41ac78").unwrap(),
            hex::decode(key).unwrap(),
        ]
        .concat()
    }

    #[test]
    fn the_proof_signs_the_domain_the_chain_the_account_and_the_key() {
        assert_eq!(
            bytes_of("edpktzNbDAUjUk697W7gYg2CRuBQjyPxbEg8dLccYYwKSKvkPvjtV9"),
            expected(
                "002dc050925cf3a80c0d0fd4589e1d86e2a4e07118e29458a537ed6382cb697d97"
            )
        );
        assert_eq!(
            bytes_of("sppk7aEFdrScsCDxdaQ7Ev1JxpWZESrEK6UsWRhr79JfGKkPYGTsudN"),
            expected(
                "010279be667ef9dcbbac55a06295ce870b07029bfcdb2dce28d959f2815b16f81798"
            )
        );
        assert_eq!(
            bytes_of("p2pk67L57Q7vcgLkMrKXctFRKs5JSLR6qjiw1riJaFyakWpTv9QSkRf"),
            expected(
                "02036b17d1f2e12c4247f8bce6e563a440f277037d812deb33a0f4a13945d898c296"
            )
        );
    }
}
