// SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>
//
// SPDX-License-Identifier: MIT

//! The SLH-DSA-SHA2-128s test vector of L1, shared with the SDK.

use std::collections::HashMap;

use tezos_crypto_rs::public_key::PublicKey;
use tezos_crypto_rs::signature::Signature;

const VECTORS: &str =
    include_str!("../../../../sdk/rust/crypto/tests/data/slh_dsa_l1_vectors.json");

/// The string field `name` of the vector.
pub fn field(name: &str) -> &'static str {
    let vectors: HashMap<&str, &'static str> =
        serde_json::from_str(VECTORS).expect("the vector is a JSON object of strings");
    vectors[name]
}

pub fn key() -> PublicKey {
    PublicKey::from_b58check(field("public_key")).unwrap()
}

pub fn signature() -> Signature {
    Signature::from_base58_check(field("signature")).unwrap()
}

/// The bytes signed: the watermark and the message.
pub fn signed_bytes() -> Vec<u8> {
    hex::decode([field("watermark"), field("message")].concat()).unwrap()
}
