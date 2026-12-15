// SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>
//
// SPDX-License-Identifier: MIT

//! SLH-DSA-SHA2-128s (FIPS 205) signatures, as Octez checks them.
//!
//! The signed message is the Blake2b-256 digest of the payload, verified
//! with the pure FIPS 205 interface and an empty context.

use crate::base58::{from_multipart_base58check, to_multipart_base58check, FromBase58CheckError};
use crate::hash::{FromBytesError, HashType, PublicKeySlhDsa};
use crate::{blake2b, CryptoError, PublicKeySignatureVerifier};
use serde::{Deserialize, Serialize};
use slh_dsa::signature::Verifier;
use std::num::NonZeroUsize;

/// Octez encodes signatures in parts of this many bytes.
const CHUNK_LENGTH: NonZeroUsize = match NonZeroUsize::new(1024) {
    Some(length) => length,
    // Evaluated at compile time: 1024 is not 0.
    None => unreachable!(),
};

/// An SLH-DSA-SHA2-128s signature.
#[derive(Clone, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct SlhDsaSignature(Box<[u8; SlhDsaSignature::SIZE]>);

impl SlhDsaSignature {
    /// Size of a signature, in bytes.
    pub const SIZE: usize = HashType::SlhDsaSignature.size();

    /// Conversion from its multipart base58check string (`SLsig…`).
    pub fn from_b58check(data: &str) -> Result<Self, FromBase58CheckError> {
        let prefix = HashType::SlhDsaSignature.base58check_prefix();
        let raw =
            from_multipart_base58check(data, prefix, prefix.len() + Self::SIZE, CHUNK_LENGTH)?;
        Self::try_from(&raw[prefix.len()..]).map_err(|_| FromBase58CheckError::MismatchedLength {
            expected: Self::SIZE,
            actual: raw.len() - prefix.len(),
        })
    }

    /// Conversion to its multipart base58check string (`SLsig…`).
    pub fn to_b58check(&self) -> String {
        let prefix = HashType::SlhDsaSignature.base58check_prefix();
        let mut raw = Vec::with_capacity(prefix.len() + Self::SIZE);
        raw.extend(prefix);
        raw.extend(self.0.iter());
        to_multipart_base58check(&raw, CHUNK_LENGTH)
    }
}

impl AsRef<[u8]> for SlhDsaSignature {
    fn as_ref(&self) -> &[u8] {
        &self.0[..]
    }
}

impl TryFrom<&[u8]> for SlhDsaSignature {
    type Error = FromBytesError;

    fn try_from(bytes: &[u8]) -> Result<Self, Self::Error> {
        let bytes: [u8; Self::SIZE] = bytes.try_into().map_err(|_| FromBytesError::InvalidSize)?;
        Ok(Self(Box::new(bytes)))
    }
}

impl TryFrom<Vec<u8>> for SlhDsaSignature {
    type Error = FromBytesError;

    fn try_from(bytes: Vec<u8>) -> Result<Self, Self::Error> {
        Self::try_from(bytes.as_slice())
    }
}

impl From<SlhDsaSignature> for Vec<u8> {
    fn from(signature: SlhDsaSignature) -> Self {
        signature.0.to_vec()
    }
}

impl std::fmt::Display for SlhDsaSignature {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{}", self.to_b58check())
    }
}

impl std::fmt::Debug for SlhDsaSignature {
    // The whole signature would take thousands of characters.
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "SlhDsaSignature({}…)", hex::encode(&self.0[..16]))
    }
}

impl Serialize for SlhDsaSignature {
    fn serialize<S: serde::Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        if serializer.is_human_readable() {
            serializer.serialize_str(&self.to_b58check())
        } else {
            self.0.to_vec().serialize(serializer)
        }
    }
}

impl<'de> Deserialize<'de> for SlhDsaSignature {
    fn deserialize<D: serde::Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
        if deserializer.is_human_readable() {
            let s = <&str>::deserialize(deserializer)?;
            Self::from_b58check(s).map_err(serde::de::Error::custom)
        } else {
            let bytes = Vec::<u8>::deserialize(deserializer)?;
            Self::try_from(bytes).map_err(serde::de::Error::custom)
        }
    }
}

impl PublicKeySignatureVerifier for PublicKeySlhDsa {
    type Signature = SlhDsaSignature;
    type Error = CryptoError;

    /// Verifies that `signature` signs `bytes` under `self`, as Octez does.
    fn verify_signature(
        &self,
        signature: &Self::Signature,
        bytes: &[u8],
    ) -> Result<bool, Self::Error> {
        let key = slh_dsa::VerifyingKey::<slh_dsa::Sha2_128s>::try_from(self.as_ref())
            .map_err(|_| CryptoError::InvalidPublicKey)?;
        let signature = slh_dsa::Signature::<slh_dsa::Sha2_128s>::try_from(signature.as_ref())
            .map_err(|_| CryptoError::InvalidSignature)?;
        Ok(key.verify(&blake2b::digest_256(bytes), &signature).is_ok())
    }
}
