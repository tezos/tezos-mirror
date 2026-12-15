// SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>
//
// SPDX-License-Identifier: MIT

//! SLH-DSA-SHA2-128s keys and signatures made by Octez, read and checked as
//! Octez does.

#![cfg(feature = "slh-dsa")]

use std::num::NonZeroUsize;
use tezos_crypto_rs::base58::{to_multipart_base58check, FromBase58CheckError};
use tezos_crypto_rs::blake2b;
use tezos_crypto_rs::public_key::PublicKey;
use tezos_crypto_rs::public_key_hash::PublicKeyHash;
use tezos_crypto_rs::signature::Signature;
use tezos_crypto_rs::slh_dsa::SlhDsaSignature;
use tezos_crypto_rs::{PublicKeySignatureVerifier, PublicKeyWithHash};
use tezos_data_encoding::enc::BinWriter;
use tezos_data_encoding::nom::NomReader;

struct Vectors {
    public_key: String,
    public_key_bytes: Vec<u8>,
    message: Vec<u8>,
    watermark: Vec<u8>,
    signed_digest: Vec<u8>,
    signature: String,
    signature_bytes: Vec<u8>,
}

fn vectors() -> Vectors {
    let json: serde_json::Value =
        serde_json::from_str(include_str!("data/slh_dsa_l1_vectors.json")).unwrap();
    let text = |field: &str| json[field].as_str().unwrap().to_string();
    let bytes = |field: &str| hex::decode(text(field)).unwrap();
    Vectors {
        public_key: text("public_key"),
        public_key_bytes: bytes("public_key_bytes"),
        message: bytes("message"),
        watermark: bytes("watermark"),
        signed_digest: bytes("signed_digest"),
        signature: text("signature"),
        signature_bytes: bytes("signature_bytes"),
    }
}

/// The payload that Octez signs: the watermark, then the message.
fn payload(v: &Vectors) -> Vec<u8> {
    [v.watermark.as_slice(), v.message.as_slice()].concat()
}

#[test]
fn public_keys_are_those_of_octez() {
    let v = vectors();
    let pk = PublicKey::from_b58check(&v.public_key).unwrap();
    assert!(matches!(pk, PublicKey::SlhDsa(_)));
    assert_eq!(pk.to_b58check(), v.public_key);
    // Tag 5, then the 32 bytes of the key.
    assert_eq!(pk.to_bytes().unwrap(), v.public_key_bytes);
    let (rest, read) = PublicKey::nom_read(&v.public_key_bytes).unwrap();
    assert!(rest.is_empty());
    assert_eq!(read, pk);
}

#[test]
fn signatures_are_those_of_octez() {
    let v = vectors();
    let signature = Signature::from_b58check(&v.signature).unwrap();
    assert!(matches!(signature, Signature::SlhDsa(_)));
    assert_eq!(signature.as_ref(), v.signature_bytes.as_slice());
    assert_eq!(signature.to_b58check(), v.signature);
    assert_eq!(
        Signature::try_from(v.signature_bytes.clone()).unwrap(),
        signature
    );
    let encoded = signature.to_bytes().unwrap();
    let (rest, read) = Signature::nom_read(&encoded).unwrap();
    assert!(rest.is_empty());
    assert_eq!(read, signature);
}

#[test]
fn signatures_of_octez_verify() {
    let v = vectors();
    let pk = PublicKey::from_b58check(&v.public_key).unwrap();
    let signature = Signature::from_b58check(&v.signature).unwrap();
    assert_eq!(blake2b::digest_256(&payload(&v)).to_vec(), v.signed_digest);
    assert!(pk.verify_signature(&signature, &payload(&v)).unwrap());
    // Another payload, or the payload without its watermark.
    assert!(!pk.verify_signature(&signature, &v.message).unwrap());
    let mut altered = payload(&v);
    altered[1] ^= 1;
    assert!(!pk.verify_signature(&signature, &altered).unwrap());
}

#[test]
fn another_key_does_not_verify() {
    let v = vectors();
    let mut bytes = v.public_key_bytes.clone();
    bytes[1] ^= 1;
    let (_, other) = PublicKey::nom_read(&bytes).unwrap();
    let signature = Signature::from_b58check(&v.signature).unwrap();
    assert!(!other.verify_signature(&signature, &payload(&v)).unwrap());
}

#[test]
fn malformed_signatures_are_refused() {
    let v = vectors();
    let parts: Vec<&str> = v.signature.split('.').collect();
    // A missing part.
    let missing = parts[..parts.len() - 1].join(".");
    assert_eq!(
        Signature::from_b58check(&missing),
        Err(FromBase58CheckError::MismatchedPartCount {
            expected: 8,
            actual: 7
        })
    );
    // Two parts swapped: each part is valid, but not the whole value.
    let mut swapped = parts.clone();
    swapped.swap(1, 2);
    assert_eq!(
        Signature::from_b58check(&swapped.join(".")),
        Err(FromBase58CheckError::InvalidChecksum)
    );
    // A truncated part.
    let truncated = &v.signature[..v.signature.len() - 1];
    assert_eq!(
        Signature::from_b58check(truncated),
        Err(FromBase58CheckError::InvalidChecksum)
    );
}

#[test]
fn signatures_of_another_prefix_are_refused() {
    let v = vectors();
    let raw = [&[0u8; 5][..], &v.signature_bytes].concat();
    let text = to_multipart_base58check(&raw, NonZeroUsize::new(1024).unwrap());
    assert_eq!(
        SlhDsaSignature::from_b58check(&text),
        Err(FromBase58CheckError::IncorrectBase58Prefix)
    );
}

#[test]
fn key_hashes_are_tz6() {
    let v = vectors();
    let pk = PublicKey::from_b58check(&v.public_key).unwrap();
    let pkh = pk.pk_hash();
    let text = pkh.to_b58check();
    assert!(text.starts_with("tz6") && text.len() == 36, "{text}");
    assert_eq!(PublicKeyHash::from_b58check(&text).unwrap(), pkh);
    let encoded = pkh.to_bytes().unwrap();
    assert_eq!(encoded[0], 5);
    assert_eq!(
        encoded[1..],
        blake2b::digest_160(&v.public_key_bytes[1..])[..]
    );
}
