// SPDX-FileCopyrightText: [2023] Serokell <hi@serokell.io>
//
// SPDX-License-Identifier: MIT

//! Structures for [Tezos
//! address](https://docs.tezos.com/smart-contracts/data-types/primitive-data-types#addresses)
//! hash part, i.e. the part without the entrypoint.

use super::{ByteReprError, ByteReprTrait};
use tezos_crypto_rs::{
    hash::{
        ContractKt1Hash, ContractTz1Hash, ContractTz2Hash, ContractTz3Hash,
        ContractTz4Hash, HashTrait, SmartRollupHash,
    },
    public_key_hash::PublicKeyHash,
};
use tezos_data_encoding::{enc::BinWriter, nom::NomReader};

macro_rules! address_hash_type_and_impls {
    ($($(#[$meta:meta])* $con:ident($ty:ident)),* $(,)*) => {
        /// A enum representing address hashes, like
        /// `tz1Nw5nr152qddEjKT2dKBH8XcBMDAg72iLw` or
        /// `KT1BRd2ka5q2cPRdXALtXD1QZ38CPam2j1ye`.
        #[derive(Debug, Clone, Eq, PartialOrd, Ord, PartialEq, Hash)]
        pub enum AddressHash {
            $($(#[$meta])* $con($ty)),*
        }

        $(impl From<$ty> for AddressHash {
            fn from(value: $ty) -> Self {
                AddressHash::$con(value)
            }
        })*

        impl From<AddressHash> for Vec<u8> {
            fn from(value: AddressHash) -> Self {
                match value {
                    $(AddressHash::$con(h) => h.into(),)*
                }
            }
        }
    };
}

address_hash_type_and_impls! {
    /// Variant for implicit addresses, `tz1...`, `tz2...`, etc.
    Implicit(PublicKeyHash),
    /// Variant for smart contract addresses, `KT1...`.
    Kt1(ContractKt1Hash),
    /// Variant for smart rollup addresses, `sr1...`.
    Sr1(SmartRollupHash),
}

impl From<ContractTz1Hash> for AddressHash {
    fn from(x: ContractTz1Hash) -> Self {
        Self::Implicit(PublicKeyHash::Ed25519(x))
    }
}

/// A cheap placeholder address hash (a zero `tz1`), used when moving an
/// `AddressHash` (e.g. a ticket's `ticketer`) out of a `&mut` field without
/// cloning. `ContractTz1Hash` already has a (zero) `Default`.
impl Default for AddressHash {
    fn default() -> Self {
        AddressHash::Implicit(PublicKeyHash::Ed25519(ContractTz1Hash::default()))
    }
}

impl From<ContractTz2Hash> for AddressHash {
    fn from(x: ContractTz2Hash) -> Self {
        Self::Implicit(PublicKeyHash::Secp256k1(x))
    }
}

impl From<ContractTz3Hash> for AddressHash {
    fn from(x: ContractTz3Hash) -> Self {
        Self::Implicit(PublicKeyHash::P256(x))
    }
}

impl From<ContractTz4Hash> for AddressHash {
    fn from(x: ContractTz4Hash) -> Self {
        Self::Implicit(PublicKeyHash::Bls(x))
    }
}

/// Whether `pkh` can be the address of an implicit account. SLH-DSA keys are
/// only rescue keys of keyrings: as on L1, there is no tz6 account.
pub fn implicit_account_allowed(pkh: &PublicKeyHash) -> bool {
    match pkh {
        PublicKeyHash::Ed25519(_)
        | PublicKeyHash::Secp256k1(_)
        | PublicKeyHash::P256(_)
        | PublicKeyHash::Bls(_) => true,
        PublicKeyHash::SlhDsa(_) => false,
    }
}

/// The implicit address `pkh`, refused when no account can have it.
fn implicit(pkh: PublicKeyHash) -> Result<AddressHash, ByteReprError> {
    if implicit_account_allowed(&pkh) {
        Ok(AddressHash::Implicit(pkh))
    } else {
        Err(ByteReprError::WrongFormat(format!(
            "{pkh} cannot be the address of an account"
        )))
    }
}

impl TryFrom<&[u8]> for AddressHash {
    type Error = ByteReprError;
    fn try_from(value: &[u8]) -> Result<Self, Self::Error> {
        Self::from_bytes(value)
    }
}

impl TryFrom<&str> for AddressHash {
    type Error = ByteReprError;
    fn try_from(value: &str) -> Result<Self, Self::Error> {
        Self::from_base58_check(value)
    }
}

pub(super) fn check_size(
    data: &[u8],
    min_size: usize,
    name: &str,
) -> Result<(), ByteReprError> {
    let size = data.len();
    if size < min_size {
        Err(ByteReprError::WrongFormat(format!(
            "address must be at least {min_size} {name} long, but it is {size} {name} long"
        )))
    } else {
        Ok(())
    }
}

const TAG_IMPLICIT: u8 = 0;
pub(crate) const TAG_KT1: u8 = 1;
const TAG_SR1: u8 = 3;
const PADDING_ORIGINATED: &[u8] = &[0];

impl AddressHash {
    /// Byte size of a raw address hash.
    /// All address hashes are 20 bytes in length.
    pub const HASH_SIZE: usize = 20;
    /// Byte size for the Tezos representation of an address hash.
    /// [Self::HASH_SIZE] + 2 for tags: implicit addresses use 2-byte tag, and
    /// KT1/sr1 add zero-byte padding to the end
    pub const BYTE_SIZE: usize = Self::HASH_SIZE + 2;
    /// Byte length of Base58 representation of address hashes.
    pub const BASE58_SIZE: usize = 36;
}

impl ByteReprTrait for AddressHash {
    fn from_base58_check(data: &str) -> Result<Self, ByteReprError> {
        use AddressHash::*;

        check_size(data.as_bytes(), Self::BASE58_SIZE, "characters")?;

        Ok(match &data[0..3] {
            "KT1" => Kt1(HashTrait::from_b58check(data)?),
            "sr1" => Sr1(HashTrait::from_b58check(data)?),
            // tz1..tz4 are delegated to KeyHash
            _ => implicit(PublicKeyHash::from_b58check(data)?)?,
        })
    }

    fn to_base58_check(&self) -> String {
        use AddressHash::*;
        match self {
            Kt1(hash) => hash.to_base58_check(),
            Sr1(hash) => hash.to_base58_check(),
            Implicit(hash) => hash.to_b58check(),
        }
    }

    fn from_bytes(bytes: &[u8]) -> Result<Self, ByteReprError> {
        use AddressHash::*;

        check_size(bytes, Self::BYTE_SIZE, "bytes")?;
        let validate_padding_byte = || match bytes.last() {
            Some(0) => Ok(()),
            Some(b) => Err(ByteReprError::WrongFormat(format!(
                "address must be padded with byte 0x00, but it was padded with 0x{}",
                hex::encode([*b])
            ))),
            None => Err(ByteReprError::WrongFormat(
                "address bytes unexpectedly empty".to_owned(),
            )),
        };
        Ok(match bytes[0] {
            // implicit addresses
            TAG_IMPLICIT => {
                implicit(PublicKeyHash::nom_read_exact(&bytes[1..]).map_err(|err| {
                    ByteReprError::WrongFormat(format!("public key hash : {err}"))
                })?)?
            }
            TAG_KT1 => {
                validate_padding_byte()?;
                Kt1(HashTrait::try_from_bytes(&bytes[1..bytes.len() - 1])?)
            }
            // 2 is txr1 addresses, which are deprecated
            TAG_SR1 => {
                validate_padding_byte()?;
                Sr1(HashTrait::try_from_bytes(&bytes[1..bytes.len() - 1])?)
            }
            _ => {
                return Err(ByteReprError::UnknownPrefix(format!(
                    "0x{}",
                    hex::encode(&bytes[..1])
                )))
            }
        })
    }

    fn to_bytes(&self, out: &mut Vec<u8>) {
        use AddressHash::*;
        fn originated_account(out: &mut Vec<u8>, tag: u8, hash: impl AsRef<[u8]>) {
            out.push(tag);
            out.extend_from_slice(hash.as_ref());
            out.extend_from_slice(PADDING_ORIGINATED);
        }
        match self {
            Implicit(hash) => {
                out.push(TAG_IMPLICIT);
                // bin_write to Vec<u8> is infallible (no I/O errors).
                hash.bin_write(out).unwrap();
            }
            Kt1(hash) => originated_account(out, TAG_KT1, hash),
            Sr1(hash) => originated_account(out, TAG_SR1, hash),
        }
    }
}
