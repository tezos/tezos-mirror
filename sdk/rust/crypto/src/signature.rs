// SPDX-FileCopyrightText: 2023-2024 Trilitech <contact@trili.tech>
// Copyright (c) SimpleStaking, Viable Systems and Tezedge Contributors
//
// Ported from octez: lib_crypto/signature_v1.ml
//
// Copyright (c) 2018 Dynamic Ledger Solutions, Inc. <contact@tezos.com>
// Copyright (c) 2020 Metastate AG <hello@metastate.dev>
// Copyright (c) 2022 Nomadic Labs <contact@nomadic-labs.com>
//
// SPDX-License-Identifier: MIT

use crate::base58::FromBase58CheckError;
#[cfg(feature = "bls")]
use crate::hash::BlsSignature;
use crate::hash::{
    Ed25519Signature, FromBytesError, HashTrait, HashType, P256Signature, Secp256k1Signature,
    UnknownSignature,
};
#[cfg(feature = "slh-dsa")]
use crate::slh_dsa::SlhDsaSignature;
use nom::Err;
use serde::{Deserialize, Serialize};
use tezos_data_encoding::enc::{BinResult, BinWriter};
use tezos_data_encoding::encoding::{Encoding, HasEncoding};
use tezos_data_encoding::nom::error::BoundedEncodingKind;
use tezos_data_encoding::nom::error::DecodeError;
use tezos_data_encoding::nom::{NomReader, NomResult};
use thiserror::Error;

#[derive(Debug, Clone, Eq, Serialize, Deserialize)]
#[serde(untagged)]
pub enum Signature {
    Ed25519(Ed25519Signature),
    Secp256k1(Secp256k1Signature),
    P256(P256Signature),
    #[cfg(feature = "bls")]
    Bls(BlsSignature),
    #[cfg(feature = "slh-dsa")]
    SlhDsa(SlhDsaSignature),
    Unknown(UnknownSignature),
}

impl PartialEq for Signature {
    fn eq(&self, other: &Self) -> bool {
        self.cmp(other) == std::cmp::Ordering::Equal
    }
}

impl Ord for Signature {
    fn cmp(&self, other: &Self) -> std::cmp::Ordering {
        self.as_ref().cmp(other.as_ref())
    }
}

impl PartialOrd for Signature {
    fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
        Some(self.cmp(other))
    }
}

impl std::hash::Hash for Signature {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        self.as_ref().hash(state);
    }
}

impl Signature {
    pub fn from_base58_check(data: &str) -> Result<Self, FromBase58CheckError> {
        #[cfg(feature = "bls")]
        if data.starts_with("BLsig") {
            return Ok(Signature::Bls(BlsSignature::from_b58check(data)?));
        }
        #[cfg(feature = "slh-dsa")]
        if data.starts_with("SLsig") {
            return Ok(Signature::SlhDsa(SlhDsaSignature::from_b58check(data)?));
        }
        if data.starts_with("edsig") {
            Ok(Signature::Ed25519(Ed25519Signature::from_b58check(data)?))
        } else if data.starts_with("spsig1") {
            Ok(Signature::Secp256k1(Secp256k1Signature::from_b58check(
                data,
            )?))
        } else if data.starts_with("p2sig") {
            Ok(Signature::P256(P256Signature::from_b58check(data)?))
        } else {
            Ok(Signature::Unknown(UnknownSignature::from_b58check(data)?))
        }
    }

    pub fn to_base58_check(&self) -> String {
        match self {
            Self::Ed25519(s) => s.to_b58check(),
            Self::Secp256k1(s) => s.to_b58check(),
            Self::P256(s) => s.to_b58check(),
            #[cfg(feature = "bls")]
            Self::Bls(s) => s.to_b58check(),
            #[cfg(feature = "slh-dsa")]
            Self::SlhDsa(s) => s.to_b58check(),
            Self::Unknown(s) => s.to_b58check(),
        }
    }

    pub fn from_b58check(data: &str) -> Result<Self, FromBase58CheckError> {
        Self::from_base58_check(data)
    }

    pub fn to_b58check(&self) -> String {
        self.to_base58_check()
    }

    pub fn hash_type(&self) -> HashType {
        match self {
            Self::Ed25519(_) => HashType::Ed25519Signature,
            Self::Secp256k1(_) => HashType::Secp256k1Signature,
            Self::P256(_) => HashType::P256Signature,
            #[cfg(feature = "bls")]
            Self::Bls(_) => HashType::BlsSignature,
            #[cfg(feature = "slh-dsa")]
            Self::SlhDsa(_) => HashType::SlhDsaSignature,
            Self::Unknown(_) => HashType::UnknownSignature,
        }
    }

    pub fn check_validity(&self) -> Result<(), crate::CryptoError> {
        match self {
            Self::Secp256k1(s) => libsecp256k1::Signature::parse_standard_slice(s.as_ref())
                .map(|_| ())
                .map_err(|_| crate::CryptoError::InvalidSignature),
            #[cfg(feature = "bls")]
            Self::Bls(s) => blst::min_pk::Signature::try_from(s).map(|_| ()),
            #[cfg(feature = "slh-dsa")]
            Self::SlhDsa(_) => Ok(()),
            Self::Ed25519(_) | Self::P256(_) | Self::Unknown(_) => Ok(()),
        }
    }
}

impl AsRef<[u8]> for Signature {
    fn as_ref(&self) -> &[u8] {
        match self {
            Self::Ed25519(s) => s.as_ref(),
            Self::Secp256k1(s) => s.as_ref(),
            Self::P256(s) => s.as_ref(),
            #[cfg(feature = "bls")]
            Self::Bls(s) => s.as_ref(),
            #[cfg(feature = "slh-dsa")]
            Self::SlhDsa(s) => s.as_ref(),
            Self::Unknown(s) => s.as_ref(),
        }
    }
}

impl From<Signature> for Vec<u8> {
    fn from(s: Signature) -> Self {
        match s {
            Signature::Ed25519(s) => s.into(),
            Signature::Secp256k1(s) => s.into(),
            Signature::P256(s) => s.into(),
            #[cfg(feature = "bls")]
            Signature::Bls(s) => s.into(),
            #[cfg(feature = "slh-dsa")]
            Signature::SlhDsa(s) => s.into(),
            Signature::Unknown(s) => s.into(),
        }
    }
}

impl TryFrom<Vec<u8>> for Signature {
    type Error = FromBytesError;

    fn try_from(hash: Vec<u8>) -> Result<Self, Self::Error> {
        #[cfg(feature = "bls")]
        if hash.len() == BlsSignature::SIZE {
            return Ok(Signature::Bls(BlsSignature::try_from(hash)?));
        }
        #[cfg(feature = "slh-dsa")]
        if hash.len() == SlhDsaSignature::SIZE {
            return Ok(Signature::SlhDsa(SlhDsaSignature::try_from(hash)?));
        }
        Ok(Signature::Unknown(UnknownSignature::try_from(hash)?))
    }
}

impl TryFrom<&[u8]> for Signature {
    type Error = FromBytesError;

    fn try_from(hash: &[u8]) -> Result<Self, Self::Error> {
        #[cfg(feature = "bls")]
        if let Ok(s) = BlsSignature::try_from(hash) {
            return Ok(Signature::Bls(s));
        }
        #[cfg(feature = "slh-dsa")]
        if let Ok(s) = SlhDsaSignature::try_from(hash) {
            return Ok(Signature::SlhDsa(s));
        }
        Ok(Signature::Unknown(UnknownSignature::try_from(hash)?))
    }
}

impl TryFrom<&str> for Signature {
    type Error = FromBase58CheckError;

    fn try_from(s: &str) -> Result<Self, Self::Error> {
        Signature::from_base58_check(s)
    }
}

impl ::core::str::FromStr for Signature {
    type Err = FromBase58CheckError;

    fn from_str(s: &str) -> Result<Self, Self::Err> {
        Signature::from_base58_check(s)
    }
}

impl ::std::fmt::Display for Signature {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        // TODO - this could be done without the need to perform a heap allocation.
        write!(f, "{}", self.to_base58_check())
    }
}

macro_rules! from_s_for_sig {
    ($sig:ident, $name:ident) => {
        impl From<$sig> for Signature {
            fn from(s: $sig) -> Self {
                Self::$name(s)
            }
        }
    };
}
from_s_for_sig!(Ed25519Signature, Ed25519);
from_s_for_sig!(Secp256k1Signature, Secp256k1);
from_s_for_sig!(P256Signature, P256);
#[cfg(feature = "bls")]
from_s_for_sig!(BlsSignature, Bls);
#[cfg(feature = "slh-dsa")]
from_s_for_sig!(SlhDsaSignature, SlhDsa);
from_s_for_sig!(UnknownSignature, Unknown);

#[derive(Debug, Error, PartialEq, Eq, Clone)]
pub enum TryFromSignatureError {
    #[error("Incorrect signature kind {0:?}.")]
    InvalidKind(HashType),
}

macro_rules! from_sig_for_s {
    ($sig:ident, $name:ident) => {
        impl TryFrom<Signature> for $sig {
            type Error = TryFromSignatureError;

            fn try_from(s: Signature) -> Result<Self, Self::Error> {
                match s {
                    Signature::$name(s) => Ok(s),
                    Signature::Unknown(s) => Ok(s.into()),
                    s => Err(Self::Error::InvalidKind(s.hash_type())),
                }
            }
        }
    };
}
from_sig_for_s!(Ed25519Signature, Ed25519);
from_sig_for_s!(Secp256k1Signature, Secp256k1);
from_sig_for_s!(P256Signature, P256);

#[cfg(feature = "bls")]
impl TryFrom<Signature> for BlsSignature {
    type Error = TryFromSignatureError;

    fn try_from(s: Signature) -> Result<Self, Self::Error> {
        match s {
            Signature::Bls(s) => Ok(s),
            s => Err(Self::Error::InvalidKind(s.hash_type())),
        }
    }
}

#[cfg(feature = "slh-dsa")]
impl TryFrom<Signature> for SlhDsaSignature {
    type Error = TryFromSignatureError;

    fn try_from(s: Signature) -> Result<Self, Self::Error> {
        match s {
            Signature::SlhDsa(s) => Ok(s),
            s => Err(Self::Error::InvalidKind(s.hash_type())),
        }
    }
}

impl TryFrom<Signature> for UnknownSignature {
    type Error = TryFromSignatureError;

    fn try_from(s: Signature) -> Result<Self, Self::Error> {
        match s {
            Signature::Ed25519(s) => Ok(s.into()),
            Signature::Secp256k1(s) => Ok(s.into()),
            Signature::P256(s) => Ok(s.into()),
            Signature::Unknown(s) => Ok(s),
            #[cfg(feature = "bls")]
            Signature::Bls(_) => Err(Self::Error::InvalidKind(BlsSignature::hash_type())),
            #[cfg(feature = "slh-dsa")]
            Signature::SlhDsa(_) => Err(Self::Error::InvalidKind(HashType::SlhDsaSignature)),
        }
    }
}

impl BinWriter for Signature {
    fn bin_write(&self, out: &mut Vec<u8>) -> BinResult {
        use tezos_data_encoding::enc::*;

        dynamic(bytes)(self, out)
    }
}
impl HasEncoding for Signature {
    fn encoding() -> Encoding {
        Encoding::Custom
    }
}

impl<'a> NomReader<'a> for Signature {
    fn nom_read(input: &'a [u8]) -> NomResult<'a, Self> {
        use tezos_data_encoding::nom::*;

        let (rest, v) = dynamic(bytes)(input)?;
        if let Ok(v) = Self::try_from(v) {
            Ok((rest, v))
        } else {
            Err(Err::Error(DecodeError::limit(
                input,
                BoundedEncodingKind::Signature,
            )))
        }
    }
}

#[cfg(test)]
mod test {
    use super::*;

    #[test]
    fn test() {
        assert_eq!(
            &Signature::try_from([0; 64].to_vec()).unwrap().to_base58_check(),
            "sigMzJ4GVAvXEd2RjsKGfG2H9QvqTSKCZsuB2KiHbZRGFz72XgF6KaKADznh674fQgBatxw3xdHqTtMHUZAGRprxy64wg1aq"
        );
    }

    #[test]
    fn test_eq() {
        assert_eq!(
            "edsigtj8LhbJ2B3qhZvqzA49raG65dydFcWZW9b9L7ntF3bb29zxaBFFL8SM1jeBUY66hG122znyVA4wpzLdwxcNZwSK3Szu7iD".parse::<Signature>().unwrap(),
            "sigZJsaY57u7efWjrh22JfcxoZs9YKdsgumuPbPStG3Fa4rB1ygMLF3P76h3ZgScvLpTYR5HC8KSz4FYbkJU2bkPEwZERYJo".parse::<Signature>().unwrap()
        );
    }

    #[test]
    fn test_hash_eq_consistency() {
        use std::collections::HashSet;
        let ed = "edsigtj8LhbJ2B3qhZvqzA49raG65dydFcWZW9b9L7ntF3bb29zxaBFFL8SM1jeBUY66hG122znyVA4wpzLdwxcNZwSK3Szu7iD"
            .parse::<Signature>()
            .unwrap();
        let unknown = "sigZJsaY57u7efWjrh22JfcxoZs9YKdsgumuPbPStG3Fa4rB1ygMLF3P76h3ZgScvLpTYR5HC8KSz4FYbkJU2bkPEwZERYJo"
            .parse::<Signature>()
            .unwrap();
        assert_eq!(ed, unknown);
        let mut set = HashSet::new();
        set.insert(ed);
        set.insert(unknown);
        assert_eq!(set.len(), 1);
    }

    #[cfg(not(feature = "bls"))]
    #[test]
    fn bls_signature_not_decoded_without_bls() {
        use tezos_data_encoding::nom::error::{BoundedEncodingKind, DecodeError};

        let bls = "BLsigAmLKnuw12tethjMmotFPaQ6u4XCKrVk6c15dkRXKkjDDjHywbhS3nd4rBT31yrCvvQrS2HntWhDRu7sX8Vvek53zBUwQHqfcHRiVKVj1ehq8CBYs1Z7XW2rkL2XkVNHua4cnvxY7F";
        assert_eq!(
            Signature::from_base58_check(bls),
            Err(FromBase58CheckError::IncorrectBase58Prefix)
        );

        let bytes = HashType::BlsSignature.b58check_to_hash(bls).unwrap();
        let bin = [&(bytes.len() as u32).to_be_bytes()[..], &bytes].concat();
        assert_eq!(
            Signature::nom_read(&bin),
            Err(nom::Err::Error(DecodeError::limit(
                &bin,
                BoundedEncodingKind::Signature
            )))
        );
    }
}
