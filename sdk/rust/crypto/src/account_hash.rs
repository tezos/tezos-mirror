// SPDX-FileCopyrightText: 2026 Trilitech <contact@trili.tech>
//
// SPDX-License-Identifier: MIT

//! Identifiers of implicit accounts, as `Account_hash` in Octez
//! (`src/lib_crypto/account_hash.ml`): the public key hash of an account
//! whose address is the hash of its key (`tz1`..`tz4`, `tz6`), or the hash of a
//! `tza` account, a stateful account created counterfactually, whose address
//! commits to its initial keyring.
//!
//! [`PublicKeyHash`] is unchanged: a `tza` hash is not a key hash.

use std::fmt::Display;
use tezos_data_encoding::enc::{BinResult, BinWriter};
use tezos_data_encoding::encoding::{Encoding, HasEncoding};
use tezos_data_encoding::nom::{NomReader, NomResult};

use crate::base58::{FromBase58Check, FromBase58CheckError};
use crate::blake2b;
use crate::hash::{ContractTzaHash, HashTrait, HashType};
use crate::public_key_hash::PublicKeyHash;

/// The binary tag of `tza` hashes: one that no signature scheme will use, as
/// in Octez. The other tags are those of [`PublicKeyHash`], so that the
/// binary form of a key-backed account is that of its key hash.
pub const TZA_TAG: u8 = 255;

/// The identifier of an implicit account.
#[derive(Clone, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum AccountHash {
    /// An account whose address is the hash of its key (`tz1`..`tz4`).
    Pkh(PublicKeyHash),
    /// A `tza` account.
    Tza(ContractTzaHash),
}

impl AccountHash {
    /// Conversion from base58-encoding string (with prefix).
    pub fn from_b58check(data: &str) -> Result<Self, FromBase58CheckError> {
        let bytes = data.from_base58check()?;
        if bytes.starts_with(HashType::ContractTzaHash.base58check_prefix()) {
            Ok(Self::Tza(ContractTzaHash::from_b58check(data)?))
        } else {
            Ok(Self::Pkh(PublicKeyHash::from_b58check(data)?))
        }
    }

    /// Conversion to base58-encoding string (with prefix).
    pub fn to_b58check(&self) -> String {
        match self {
            Self::Pkh(pkh) => pkh.to_b58check(),
            Self::Tza(tza) => tza.to_b58check(),
        }
    }

    /// Whether the account is a `tza` account.
    pub fn is_tza(&self) -> bool {
        matches!(self, Self::Tza(_))
    }

    /// The key hash of the account, `None` for a `tza` account.
    pub fn to_pkh_opt(&self) -> Option<&PublicKeyHash> {
        match self {
            Self::Pkh(pkh) => Some(pkh),
            Self::Tza(_) => None,
        }
    }

    /// Returns the `tza` account whose hash is the Blake2b-160 hash of the
    /// concatenation of `parts` (`Account_hash.hash_tza`).
    ///
    /// The parts are joined with no length and no separator, so
    /// `[b"ab", b"c"]` and `[b"a", b"bc"]` give the same account. A caller
    /// which builds an address from several parts makes their split unique:
    /// parts of fixed size, or parts which carry their own length. The
    /// address of a `tza` account is the hash of its authenticator code hash
    /// (32 bytes), of its initial storage and of its salt: the storage is
    /// canonical binary Micheline, which is self-delimiting, so the salt is
    /// what follows it, and the split is unique.
    pub fn hash_tza(parts: &[&[u8]]) -> Self {
        let input: Vec<u8> = parts.concat();
        Self::Tza(ContractTzaHash::from(blake2b::digest_160(&input)))
    }
}

/// The `Debug` of a key-backed account is that of its key hash, so that the
/// debug output of values which held a [`PublicKeyHash`] before is unchanged.
impl std::fmt::Debug for AccountHash {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Pkh(pkh) => std::fmt::Debug::fmt(pkh, f),
            Self::Tza(tza) => f.debug_tuple("Tza").field(tza).finish(),
        }
    }
}

impl Display for AccountHash {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Pkh(pkh) => write!(f, "{pkh}"),
            Self::Tza(tza) => write!(f, "{tza}"),
        }
    }
}

impl From<PublicKeyHash> for AccountHash {
    fn from(pkh: PublicKeyHash) -> Self {
        Self::Pkh(pkh)
    }
}

impl AccountHash {
    /// Size of the underlying byte array.
    pub const SIZE: usize = PublicKeyHash::SIZE;
}

impl From<AccountHash> for [u8; AccountHash::SIZE] {
    fn from(account: AccountHash) -> Self {
        match account {
            AccountHash::Pkh(pkh) => pkh.into(),
            AccountHash::Tza(tza) => tza.into(),
        }
    }
}

impl From<AccountHash> for Vec<u8> {
    fn from(account: AccountHash) -> Self {
        match account {
            AccountHash::Pkh(pkh) => pkh.into(),
            AccountHash::Tza(tza) => tza.into(),
        }
    }
}

impl TryFrom<&str> for AccountHash {
    type Error = FromBase58CheckError;

    fn try_from(value: &str) -> Result<Self, Self::Error> {
        Self::from_b58check(value)
    }
}

impl AccountHash {
    /// Size of the binary form of an account: a tag and the hash.
    pub const BINARY_SIZE: usize = 1 + Self::SIZE;

    /// The binary form of the account, as [`BinWriter`] writes it, which
    /// cannot fail: the tag of its scheme (that of its key hash, or
    /// [`TZA_TAG`]) and its hash.
    pub fn to_binary(&self) -> [u8; Self::BINARY_SIZE] {
        let (tag, hash): (u8, &[u8]) = match self {
            Self::Pkh(PublicKeyHash::Ed25519(h)) => (0, h.as_ref()),
            Self::Pkh(PublicKeyHash::Secp256k1(h)) => (1, h.as_ref()),
            Self::Pkh(PublicKeyHash::P256(h)) => (2, h.as_ref()),
            Self::Pkh(PublicKeyHash::Bls(h)) => (3, h.as_ref()),
            #[cfg(feature = "slh-dsa")]
            Self::Pkh(PublicKeyHash::SlhDsa(h)) => (5, h.as_ref()),
            Self::Tza(h) => (TZA_TAG, h.as_ref()),
        };
        let mut bytes = [0u8; Self::BINARY_SIZE];
        bytes[0] = tag;
        bytes[1..].copy_from_slice(hash);
        bytes
    }
}

impl BinWriter for AccountHash {
    fn bin_write(&self, output: &mut Vec<u8>) -> BinResult {
        output.extend_from_slice(&self.to_binary());
        Ok(())
    }
}

impl NomReader<'_> for AccountHash {
    fn nom_read(input: &[u8]) -> NomResult<'_, Self> {
        match input.split_first() {
            Some((&TZA_TAG, rest)) => {
                let (rest, tza) = ContractTzaHash::nom_read(rest)?;
                Ok((rest, Self::Tza(tza)))
            }
            _ => {
                let (rest, pkh) = PublicKeyHash::nom_read(input)?;
                Ok((rest, Self::Pkh(pkh)))
            }
        }
    }
}

impl HasEncoding for AccountHash {
    fn encoding() -> Encoding {
        Encoding::Custom
    }
}

#[cfg(test)]
mod test {
    use super::*;

    #[test]
    fn tz1_is_its_key_hash() {
        let tz1 = "tz1KqTpEZ7Yob7QbPE4Hy4Wo8fHG8LhKxZSx";
        let pkh = PublicKeyHash::from_b58check(tz1).unwrap();
        let account = AccountHash::from_b58check(tz1).unwrap();
        assert_eq!(account, AccountHash::Pkh(pkh.clone()));
        assert_eq!(account.to_b58check(), tz1);
        let (mut a, mut b) = (vec![], vec![]);
        account.bin_write(&mut a).unwrap();
        pkh.bin_write(&mut b).unwrap();
        assert_eq!(a, b);
        assert_eq!(AccountHash::nom_read_exact(&a).unwrap(), account);
        assert_eq!(account.to_pkh_opt(), Some(&pkh));
    }

    // The binary forms of key-backed accounts are those of their key
    // hashes before account hashes existed (tag, then the 20-byte hash).
    #[test]
    fn key_backed_accounts_keep_their_bytes() {
        for (b58, hex_bytes) in [
            (
                "tz1KqTpEZ7Yob7QbPE4Hy4Wo8fHG8LhKxZSx",
                "0002298c03ed7d454a101eb7022bc95f7e5f41ac78",
            ),
            (
                "tz2VGBaXuS6rnaa5hpC92qkgadRJKdEbeGwc",
                "01e5c6d1f726796e98b2bad2a819a36f742b2fe25b",
            ),
            (
                "tz3WEJYwJ6pPwVbSL8FrSoAXRmFHHZTuEnMA",
                "026c9b3ad59e0f8bdc2bd2011675825f9f547131da",
            ),
            (
                "tz4DWZXsrP3bdPaZ5B3M3iLVoRMAyxw9oKLH",
                "03316b8c686849348b7e684118de4274992773b7a8",
            ),
        ] {
            let account = AccountHash::from_b58check(b58).unwrap();
            let mut bin = vec![];
            account.bin_write(&mut bin).unwrap();
            assert_eq!(hex::encode(&bin), hex_bytes, "{b58}");
            assert_eq!(AccountHash::nom_read_exact(&bin).unwrap(), account);
            assert_eq!(account.to_b58check(), b58);
        }
    }

    #[test]
    fn tza_encodings() {
        let account = AccountHash::hash_tza(&[b"code_hash", b"storage", b"salt"]);
        assert!(account.is_tza());
        assert_eq!(account.to_pkh_opt(), None);
        // The Blake2b-160 hash of "code_hashstoragesalt", after the Base58
        // prefix tza(36), and after the binary tag 255 (values computed
        // outside the crate).
        let b58 = account.to_b58check();
        assert_eq!(b58, "tzab6G9UpVWAYY6tvpyzmurQg4SHFwPTAAkH");
        assert_eq!(AccountHash::from_b58check(&b58).unwrap(), account);
        let mut bin = vec![];
        account.bin_write(&mut bin).unwrap();
        assert_eq!(
            hex::encode(&bin),
            "ffaca0aee41d93936ecad9d57a71cbfe1ef95a5b22"
        );
        assert_eq!(bin, account.to_binary());
        assert_eq!(AccountHash::nom_read_exact(&bin).unwrap(), account);
        // A tza address is not a key hash.
        assert!(PublicKeyHash::from_b58check(&b58).is_err());
        // The parts are joined with no length.
        assert_eq!(AccountHash::hash_tza(&[b"code_hashstoragesalt"]), account);
    }

    // `ContractTzaHash` has the binary encoding of the other hashes: its 20
    // bytes, untagged.
    #[test]
    fn tza_hash_binary_encoding() {
        let AccountHash::Tza(tza) =
            AccountHash::from_b58check("tzab6G9UpVWAYY6tvpyzmurQg4SHFwPTAAkH").unwrap()
        else {
            panic!("not a tza account")
        };
        let mut bin = vec![];
        tza.bin_write(&mut bin).unwrap();
        assert_eq!(
            hex::encode(&bin),
            "aca0aee41d93936ecad9d57a71cbfe1ef95a5b22"
        );
        assert_eq!(ContractTzaHash::nom_read_exact(&bin).unwrap(), tza);
        assert!(ContractTzaHash::nom_read_exact(&bin[1..]).is_err());
        assert!(matches!(ContractTzaHash::encoding(), Encoding::Hash(_)));
    }

    // The binary form of every account is that of `BinWriter`, and a tza
    // hash cut short does not decode.
    #[test]
    fn binary_forms() {
        for b58 in [
            "tz1KqTpEZ7Yob7QbPE4Hy4Wo8fHG8LhKxZSx",
            "tz2VGBaXuS6rnaa5hpC92qkgadRJKdEbeGwc",
            "tz3WEJYwJ6pPwVbSL8FrSoAXRmFHHZTuEnMA",
            "tz4DWZXsrP3bdPaZ5B3M3iLVoRMAyxw9oKLH",
            "tzab6G9UpVWAYY6tvpyzmurQg4SHFwPTAAkH",
        ] {
            let account = AccountHash::from_b58check(b58).unwrap();
            let mut bin = vec![];
            account.bin_write(&mut bin).unwrap();
            assert_eq!(bin, account.to_binary(), "{b58}");
            assert!(AccountHash::nom_read_exact(&bin[..20]).is_err(), "{b58}");
        }
    }
}
