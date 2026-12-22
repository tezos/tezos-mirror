// SPDX-FileCopyrightText: 2022-2023 TriliTech <contact@trili.tech>
// SPDX-FileCopyrightText: 2023 Functori <contact@functori.com>
// SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>
//
// SPDX-License-Identifier: MIT

//! Tezos account state and storage

use crate::context::{code, contracts};
use crate::enshrined_contracts::{self, EnshrinedContracts};
use crate::gas::TezlinkOperationGas;
use crate::stateful_account::Keyring;
use crate::{consume_storage_read_milligas, consume_storage_write_milligas};
use num_bigint::BigInt;
use primitive_types::U256;
use rlp::{Decodable, Encodable, Rlp};
use tezos_crypto_rs::hash::ContractKt1Hash;
use tezos_data_encoding::{
    enc::{BinError, BinWriter},
    nom::{NomReader, NomResult},
    types::{Narith, Zarith},
};
use tezos_ethereum::rlp_helpers::{
    append_u256_le, append_u64_le, decode_field_u256_le, decode_field_u64_le,
};
use tezos_protocol::contract::Contract;
use tezos_smart_rollup::types::{PublicKey, PublicKeyHash};
use tezos_smart_rollup_keyspace::extensions::{KeySpaceExtBin, KeySpaceExtRlp};
use tezos_smart_rollup_keyspace::{
    Key, KeyError, KeySpace, KeySpaceError, ReadKind, WriteKind,
};
use tezos_storage::keyspace::KeySpaceExtBounded;
use tezosx_interfaces::Origin;
use tezosx_types::{Mutez, MutezError, StorageReadErrorKind};

// Key of the RLP info record, under `key_to_implicit_account_prefix`. The
// record holds the balance, the counter and, after a reveal, the public key.
const INFO_KEY: Key = Key::from_static(b"/info");

// Key of the keyring of a stateful account, under
// `key_to_implicit_account_prefix`, next to the info record.
const KEYRING_KEY: Key = Key::from_static(b"/keyring");

/// Size of what is stored before the binary Micheline of a keyring: its
/// paid bytes.
const KEYRING_RECORD_PREFIX_SIZE: usize = 4;

/// The keyring of an account as stored: its paid bytes as a little-endian
/// `u32`, then its binary Micheline, written at once.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct KeyringRecord {
    pub keyring: Keyring,
    /// The bytes of keyring storage the account paid for: the most bytes its
    /// keyring ever used.
    paid_bytes: u32,
}

impl NomReader<'_> for KeyringRecord {
    fn nom_read(input: &[u8]) -> NomResult<'_, Self> {
        let (rest, paid_bytes) = nom::number::complete::le_u32(input)?;
        let (rest, keyring) = Keyring::nom_read(rest)?;
        Ok((
            rest,
            Self {
                keyring,
                paid_bytes,
            },
        ))
    }
}

/// Upper bound, in bytes, on a `Narith`-encoded balance or counter.
/// Both hold values that fit in a `u64` in practice — balance is bounded
/// by total supply, counters by the operation count — and a `Narith` of
/// a `u64` is at most 10 bytes. 32 leaves generous headroom and matches
/// the gas upper-bound convention (see `COUNTER_SIZE` in `lib.rs`).
///
/// Used to read each field in a single `store_read` host call instead of
/// the `store_value_size` + `store_read` pair that
/// [`KeySpaceExtBin::read_nom`] performs. See
/// [`KeySpaceExtBounded::read_nom_bounded`].
const NARITH_FIELD_MAX_BYTES: usize = 32;

/// Upper bound, in bytes, on an encoded [`OriginatedContractInfo`]. The
/// record is `tup4(n, n, z, z)`: `code_size` and `storage_size` as
/// `Narith` and `used_bytes`/`paid_bytes` as `Zarith`. Each field holds a
/// byte count that fits in a `u64` in practice — bounded by the contract
/// size and storage limits — so each encodes to at most ~10/11 bytes,
/// roughly 42 bytes for the whole record. 64 leaves generous headroom. One
/// bounded `store_read` host call then reads the whole record, in place of
/// the `store_value_size` + `store_read` pair that
/// [`KeySpaceExtBin::read_nom`] performs. See
/// [`KeySpaceExtBounded::read_nom_bounded_with_len`].
const INFO_MAX_BYTES: usize = 64;

// This enum is inspired of `src/proto_alpha/lib_protocol/manager_repr.ml`
// A manager can be:
//  - a public key, it means that the account is revealed
//  - a public key hash, account is not yet revealed but the
//    reveal public key will match this public key hash
#[derive(Debug, PartialEq, Eq, BinWriter, NomReader)]
#[encoding(tags = "u8")]
pub enum Manager {
    #[encoding(tag = 0)]
    NotRevealed(PublicKeyHash),
    // Tag 1 is for public key before the Seoul
    // protocol and therefore is deprecated
    #[encoding(tag = 2)]
    Revealed(PublicKey),
}

pub trait TezosAccount {
    fn contract(&self) -> Contract;

    /// Get the **balance** of an account in Mutez held by the account.
    /// Each account kind reads it from its own storage layout (RLP `/info`
    /// for implicit accounts, the `/balance` key for originated ones), so
    /// there is no shared default. A stored value outside the mutez domain
    /// is a hard error: corruption to report, not a state to reach.
    ///
    /// Fails with a read error at the key that holds the balance when the stored value
    /// does not decode.
    fn balance(
        &self,
        tez_accounts: &impl KeySpace,
    ) -> Result<Mutez, KeySpaceError<StorageReadErrorKind>>;

    /// Set the **balance** of an account in Mutez held by the account.
    ///
    /// Fails with a write error at the key that holds the balance when `balance` does not
    /// encode.
    fn set_balance(
        &self,
        tez_accounts: &mut impl KeySpace,
        balance: &Mutez,
    ) -> Result<(), KeySpaceError>;
}

/// Why [`add_balance`] failed.
#[derive(Debug, thiserror::Error)]
pub enum CreditError {
    /// Reading or writing the balance failed.
    #[error(transparent)]
    KeySpace(#[from] KeySpaceError<StorageReadErrorKind>),
    /// The credit would push the balance past the mutez domain.
    #[error("the credit would push the balance past the mutez domain: {0}")]
    BalanceOverflow(MutezError),
}

/// Adds `amount` to the balance of `account`.
///
/// TODO: In TezosX, this causes two storage reads + two RLP decodes
/// (one in balance(), one in set_balance()). If add_balance becomes
/// a hot path, TezosX should replace it with a single
/// read-modify-write on the RLP blob.
///
/// Fails as [`TezosAccount::balance`] and [`TezosAccount::set_balance`] do,
/// and with [`CreditError::BalanceOverflow`] when the credit would push the
/// balance past the mutez domain.
pub fn add_balance(
    account: &impl TezosAccount,
    tez_accounts: &mut impl KeySpace,
    amount: Mutez,
) -> Result<(), CreditError> {
    let current = account.balance(tez_accounts)?;
    let new_balance = current
        .checked_add(amount)
        .map_err(CreditError::BalanceOverflow)?;
    // `add_balance` is sealed like `set_balance`: this write lets no caller
    // around the seal.
    #[allow(clippy::disallowed_methods)]
    account.set_balance(tez_accounts, &new_balance)?;
    Ok(())
}

impl From<KeySpaceError> for CreditError {
    fn from(e: KeySpaceError) -> Self {
        Self::KeySpace(e.widen())
    }
}

#[derive(Debug, Clone, PartialEq)]
pub struct TezosOriginatedAccount {
    kt1: ContractKt1Hash,
    /// The key of the account in the accounts keyspace,
    /// [`contracts::account_key`] of the originated contract `kt1`. Every key
    /// of the account starts with it.
    key: Key,
    /// Key of the mutez balance of the account, `/balance` under [`Self::key`].
    balance_key: Key,
    /// Key of the [`OriginatedContractInfo`] record, `/info` under
    /// [`Self::key`].
    info_key: Key,
    /// Key of the code blob, `/data/code` under [`Self::key`].
    code_key: Key,
    /// Key of the storage blob, `/data/storage` under [`Self::key`].
    storage_key: Key,
    /// Key of the [`Origin`] record, `/origin` under [`Self::key`].
    origin_key: Key,
}

impl TezosAccount for TezosOriginatedAccount {
    fn contract(&self) -> Contract {
        Contract::Originated(self.kt1.clone())
    }

    /// Reads as [`KeySpaceExtBounded::read_nom_bounded`] does, with a bound of 32 bytes.
    fn balance(
        &self,
        tez_accounts: &impl KeySpace,
    ) -> Result<Mutez, KeySpaceError<StorageReadErrorKind>> {
        Ok(tez_accounts
            .read_nom_bounded(&self.balance_key, NARITH_FIELD_MAX_BYTES)?
            .unwrap_or(Mutez::ZERO))
    }

    fn set_balance(
        &self,
        tez_accounts: &mut impl KeySpace,
        balance: &Mutez,
    ) -> Result<(), KeySpaceError> {
        tez_accounts.store_bin(&self.balance_key, balance)
    }
}
#[derive(Debug, PartialEq)]
pub enum Code {
    Code(Vec<u8>),
    Enshrined(EnshrinedContracts),
}

/// Key, in the `/tez/tez_accounts` keyspace, of the single shared Michelson
/// implementation that backs every Tezos X alias. An alias `KT1` carries no
/// script of its own. When its `/data/code` is absent and its classification
/// is [`Origin::Alias`], its code resolves to the bytes stored here (see
/// [`TezosOriginatedAccount::code`]).
///
/// The key is under `__system__` in the `tezosx/` account namespace. No
/// account key can collide with it, because `__system__` is not a valid
/// base58 account address. The key is in the accounts keyspace, so the
/// Michelson state hash covers it. Replicas with different implementations
/// get different Michelson block `state_root` values.
pub(crate) const ALIAS_IMPLEMENTATION_KEY: Key =
    Key::from_static(b"/tezosx/__system__/alias_implementation");

/// Returns the shared alias implementation, or `None` when it is absent or
/// when the host fails to read it.
pub fn read_alias_implementation(tez_accounts: &impl KeySpace) -> Option<Vec<u8>> {
    tez_accounts.get(&ALIAS_IMPLEMENTATION_KEY)
}

/// Overwrite the shared alias implementation with `code`. A single write here
/// changes the behaviour of every existing and future alias at once — the O(1)
/// upgrade primitive.
///
/// Fails with a write error when `code` is larger than the largest value that the
/// keyspace accepts.
pub fn write_alias_implementation(
    tez_accounts: &mut impl KeySpace,
    code: &[u8],
) -> Result<(), KeySpaceError> {
    tez_accounts.set(&ALIAS_IMPLEMENTATION_KEY, code)
}

/// Failure of a gas-metered durable read: the gas could not be paid, or the
/// store failed. Kept apart so callers map each to their own error.
#[derive(Debug)]
pub enum MeteredReadError {
    OutOfGas(mir::gas::OutOfGas),
    Storage(KeySpaceError<StorageReadErrorKind>),
}

impl From<mir::gas::OutOfGas> for MeteredReadError {
    fn from(err: mir::gas::OutOfGas) -> Self {
        Self::OutOfGas(err)
    }
}

impl From<KeySpaceError<StorageReadErrorKind>> for MeteredReadError {
    fn from(err: KeySpaceError<StorageReadErrorKind>) -> Self {
        Self::Storage(err)
    }
}

impl From<KeySpaceError> for MeteredReadError {
    fn from(err: KeySpaceError) -> Self {
        Self::Storage(err.widen())
    }
}

/// The failure of a write charged before it is made.
#[derive(Debug, thiserror::Error)]
pub enum MeteredWriteError {
    #[error(transparent)]
    OutOfGas(#[from] mir::gas::OutOfGas),
    #[error(transparent)]
    Storage(#[from] KeySpaceError),
}

impl From<MeteredReadError> for tezos_tezlink::operation_result::TransferError {
    fn from(err: MeteredReadError) -> Self {
        match err {
            MeteredReadError::OutOfGas(err) => err.into(),
            MeteredReadError::Storage(err) => err.into(),
        }
    }
}

impl From<MeteredWriteError> for tezos_tezlink::operation_result::TransferError {
    fn from(err: MeteredWriteError) -> Self {
        match err {
            MeteredWriteError::OutOfGas(err) => err.into(),
            MeteredWriteError::Storage(err) => err.into(),
        }
    }
}

/// Charge for, then read, the whole value at `key`. `None` when `key` holds
/// no value, having charged nothing. Probing the size first is what makes gas
/// *bound* the read: charging afterwards cannot un-read the bytes.
/// Fails only when the gas runs out.
pub(crate) fn read_all_metered(
    tez_accounts: &impl KeySpace,
    operation_gas: &mut TezlinkOperationGas,
    key: &Key,
) -> Result<Option<Vec<u8>>, mir::gas::OutOfGas> {
    let Some(size) = tez_accounts.value_length(key) else {
        return Ok(None);
    };
    consume_storage_read_milligas(operation_gas, 1, size as u64)?;
    Ok(tez_accounts.get(key))
}

/// Snapshot of a contract's storage-space.
#[derive(Debug, PartialEq)]
pub struct StorageSpace {
    pub used_bytes: Zarith,
    pub allocated_bytes: Zarith,
}

#[derive(Debug, PartialEq)]
pub struct StorageDelta(Zarith);

impl From<i32> for StorageDelta {
    fn from(value: i32) -> Self {
        Self(value.into())
    }
}

impl From<BigInt> for StorageDelta {
    fn from(value: BigInt) -> Self {
        Self(value.into())
    }
}

/// Aggregated storage-accounting record for an originated contract,
/// persisted at the `/info` key of the account. It bundles the four small
/// counters (`code_size`, `storage_size`, `used_bytes`, `paid_bytes`) into
/// a single value, so the whole accounting state is read and written with a
/// single host call. The code and storage *blobs* (`/data/code`,
/// `/data/storage`) are unbounded and stay at their own keys.
///
/// Binary layout (sequential, self-delimiting): `code_size` and
/// `storage_size` as `Narith`, then `used_bytes` and `paid_bytes` as
/// `Zarith`. The OCaml node decodes the same layout via
/// `Data_encoding.(tup4 n n z z)`.
#[derive(Debug, Clone, PartialEq, Eq, BinWriter, NomReader)]
pub struct OriginatedContractInfo {
    /// Byte length of the contract's code blob (`/data/code`).
    pub code_size: Narith,
    /// Byte length of the contract's storage blob (`/data/storage`).
    pub storage_size: Narith,
    /// Live storage size charged to the contract
    /// (`code_size + storage_size + lazy_storage_size`).
    pub used_bytes: Zarith,
    /// Monotonic high-water-mark of the bytes already paid for.
    pub paid_bytes: Zarith,
}

impl OriginatedContractInfo {
    /// The aggregated record of a freshly originated contract: its
    /// `used_bytes` is the code, storage and initial lazy-storage bytes it
    /// occupies, and `paid_bytes` starts at that same value. Single source of
    /// truth for both [`TezosOriginatedAccount::init`] (which persists it) and
    /// the origination gas charge (which sizes it before the write).
    pub(crate) fn for_new_contract(
        code_size: u64,
        storage_size: u64,
        lazy_storage_size_diff: Zarith,
    ) -> Self {
        let used_bytes = Zarith(
            BigInt::from(code_size)
                + BigInt::from(storage_size)
                + lazy_storage_size_diff.0,
        );
        OriginatedContractInfo {
            code_size: code_size.into(),
            storage_size: storage_size.into(),
            used_bytes: used_bytes.clone(),
            paid_bytes: used_bytes,
        }
    }

    /// Set `storage_size` to `new_storage_size`, fold the resulting
    /// storage-size delta together with `lazy_storage_size_diff` into
    /// `used_bytes`, and raise the `paid_bytes` watermark when the new
    /// size exceeds it. Returns the updated record and the [StorageSpace]
    /// (new `used_bytes` plus the freshly allocated bytes). Pure: no host
    /// access, so callers can size the record for gas before committing
    /// the write. The pure core of a transfer's storage update, shared by
    /// the gas-sizing and the write.
    pub(crate) fn with_storage_size(
        mut self,
        new_storage_size: u64,
        lazy_storage_size_diff: Zarith,
    ) -> (Self, StorageSpace) {
        let storage_size_diff =
            BigInt::from(new_storage_size) - Zarith::from(self.storage_size.clone()).0;
        self.storage_size = new_storage_size.into();

        let used_bytes = Zarith(
            self.used_bytes.0.clone() + storage_size_diff + lazy_storage_size_diff.0,
        );
        let already_paid = self.paid_bytes.0.clone();
        let allocated_bytes = if used_bytes.0 > already_paid {
            let diff = Zarith(&used_bytes.0 - &already_paid);
            self.paid_bytes = used_bytes.clone();
            diff
        } else {
            Zarith::from(0u64)
        };
        self.used_bytes = used_bytes.clone();
        (
            self,
            StorageSpace {
                used_bytes,
                allocated_bytes,
            },
        )
    }

    /// Encoded byte length of this record (`tup4 n n z z`). Used to charge
    /// gas for the exact number of bytes written to the `/info` key, rather
    /// than a fixed bound — the encoding is self-delimiting, so the length
    /// depends on the counter magnitudes. The read side does not call this:
    /// it sizes the read from the length the store returned (see
    /// [TezosOriginatedAccount::read_info_with_len]), so this only runs once
    /// per write, on the post-update record that has not been persisted yet.
    pub(crate) fn encoded_len(&self) -> Result<u64, BinError> {
        // `BinWriter` has no length-only path, so we serialise into a
        // throwaway buffer and read its length. The record is four small
        // counters (bounded by `INFO_MAX_BYTES`), so the allocation is
        // negligible; don't "optimise" it away without such a path existing.
        let mut buffer = vec![];
        self.bin_write(&mut buffer)?;
        Ok(buffer.len() as u64)
    }
}

impl TezosOriginatedAccount {
    /// Resolve the originated (`KT1`) account under the Tezos accounts root.
    ///
    /// Fails with a [`KeyError`] when a key of the account is not a valid key.
    pub fn from_kt1(kt1: &ContractKt1Hash) -> Result<Self, KeyError> {
        let key = contracts::account_key(&Contract::Originated(kt1.clone()))?;
        Ok(Self {
            kt1: kt1.clone(),
            balance_key: key.concat(&contracts::BALANCE)?,
            info_key: key.concat(&code::INFO)?,
            code_key: key.concat(&code::CODE)?,
            storage_key: key.concat(&code::STORAGE)?,
            origin_key: key.concat(&code::ORIGIN)?,
            key,
        })
    }

    pub fn kt1(&self) -> &ContractKt1Hash {
        &self.kt1
    }

    #[cfg(test)]
    pub(crate) fn balance_key(&self) -> &Key {
        &self.balance_key
    }

    /// Returns the code of the contract: its own script, the shared alias
    /// implementation for an alias, or the enshrined contract for its address.
    ///
    /// Fails with a read error at the `/data/code` key of the account when a
    /// contract that is not an alias has no code, at the shared alias
    /// implementation key when an alias has no implementation to share, and at
    /// the `/origin` key when the origin record does not decode.
    pub fn code(
        &self,
        tez_accounts: &impl KeySpace,
    ) -> Result<Code, KeySpaceError<StorageReadErrorKind>> {
        if let Some(c) = enshrined_contracts::from_kt1(self.kt1()) {
            return Ok(Code::Enshrined(c));
        }
        match tez_accounts.get(&self.code_key) {
            Some(code) => Ok(Code::Code(code)),
            // A KT1 with no `/data/code` is either a Tezos X alias — whose
            // script is the single shared implementation — or a genuinely
            // missing contract. Resolving on the code-miss keeps the common
            // path at one read and never reads `/origin` for ordinary
            // contracts; the gate on `is_alias` also means implicit `tz1`
            // accounts (which are never `TezosOriginatedAccount` values) are
            // untouched.
            None => {
                if self.is_alias(tez_accounts)? {
                    // The slot is guaranteed seeded before any code-less alias
                    // can exist: `ensure_alias` seeds it before materializing
                    // an alias (L2-1529), and migration / runtime activation
                    // seed it on existing networks. So an unseeded slot here is
                    // a should-never-happen invariant violation, surfaced as a
                    // `NotSeeded` read error at the slot key rather than
                    // silently substituting code.
                    read_alias_implementation(tez_accounts)
                        .map(Code::Code)
                        .ok_or_else(|| {
                            KeySpaceError::read(
                                tez_accounts.name(),
                                &ALIAS_IMPLEMENTATION_KEY,
                                ReadKind::Ext(StorageReadErrorKind::NotSeeded),
                            )
                        })
                } else {
                    Err(KeySpaceError::read(
                        tez_accounts.name(),
                        &self.code_key,
                        ReadKind::Ext(StorageReadErrorKind::NotFound),
                    ))
                }
            }
        }
    }

    /// [Self::code], with the durable read charged before it happens, at the
    /// same cost. Prefer it wherever an operation gas counter is at hand:
    /// [Self::code] reads an unbounded blob before its caller can charge.
    pub fn code_metered(
        &self,
        tez_accounts: &impl KeySpace,
        operation_gas: &mut TezlinkOperationGas,
    ) -> Result<Code, MeteredReadError> {
        if let Some(c) = enshrined_contracts::from_kt1(self.kt1()) {
            // Synthetic code: nothing is read, nothing is charged.
            return Ok(Code::Enshrined(c));
        }
        if let Some(code) = read_all_metered(tez_accounts, operation_gas, &self.code_key)?
        {
            return Ok(Code::Code(code));
        }
        // No `/data/code`: an alias resolves to the shared implementation.
        if !self.is_alias(tez_accounts)? {
            return Err(KeySpaceError::read(
                tez_accounts.name(),
                &self.code_key,
                ReadKind::Ext(StorageReadErrorKind::NotFound),
            )
            .into());
        }
        read_all_metered(tez_accounts, operation_gas, &ALIAS_IMPLEMENTATION_KEY)?
            .map(Code::Code)
            .ok_or_else(|| {
                MeteredReadError::Storage(KeySpaceError::read(
                    tez_accounts.name(),
                    &ALIAS_IMPLEMENTATION_KEY,
                    ReadKind::Ext(StorageReadErrorKind::NotSeeded),
                ))
            })
    }

    /// Reads the classification record ([`Origin`]) at the account's `/origin`
    /// key. Returns `None` when the account carries no classification, or when
    /// the host fails to read it. Fails when the bytes are not exactly one
    /// [`Origin`] encoding.
    pub fn origin(
        &self,
        tez_accounts: &impl KeySpace,
    ) -> Result<Option<Origin>, KeySpaceError> {
        tez_accounts.read_nom(&self.origin_key)
    }

    /// Write the classification record (`Origin`) at the account's `/origin`
    /// key.
    ///
    /// Fails with a write error when `origin` does not encode.
    pub fn set_origin(
        &self,
        tez_accounts: &mut impl KeySpace,
        origin: &Origin,
    ) -> Result<(), KeySpaceError> {
        tez_accounts.store_bin(&self.origin_key, origin)
    }

    /// Whether this originated account is a Tezos X alias (classified
    /// [`Origin::Alias`]), whose script resolves to the shared implementation.
    ///
    /// Fails as [`Self::origin`] does.
    pub fn is_alias(&self, tez_accounts: &impl KeySpace) -> Result<bool, KeySpaceError> {
        Ok(matches!(self.origin(tez_accounts)?, Some(Origin::Alias(_))))
    }

    /// Whether the originated contract exists in durable storage. A regular
    /// contract is marked by the presence of a code blob at `/data/code`
    /// (`Origination` always writes one); enshrined contracts always exist
    /// (their code is synthetic); a Tezos X alias exists despite having no
    /// `/data/code`, since its script is the shared implementation.
    ///
    /// Used as a guard before transferring to an originated destination,
    /// so a Transaction to a never-originated KT1 produces a typed
    /// user-level error instead of falling through to a kernel-internal
    /// `code()` failure.
    ///
    /// Fails as [`Self::origin`] does, for a contract with no code.
    pub fn exists(&self, tez_accounts: &impl KeySpace) -> Result<bool, KeySpaceError> {
        if enshrined_contracts::is_enshrined(self.kt1()) {
            return Ok(true);
        }
        if tez_accounts.contains(&self.code_key) {
            return Ok(true);
        }
        // A code-less KT1 exists iff it is an alias.
        self.is_alias(tez_accounts)
    }

    /// Reads the aggregated [`OriginatedContractInfo`] for this contract.
    ///
    /// It reads the single `/info` record with one bounded read of
    /// `tez_accounts` (see [`INFO_MAX_BYTES`]). A contract with no record, or
    /// whose record the host fails to read, reads as an all-zero record. Fails
    /// if the bytes that it reads do not decode. When the record is longer
    /// than [`INFO_MAX_BYTES`], the error says so.
    pub fn read_info(
        &self,
        tez_accounts: &impl KeySpace,
    ) -> Result<OriginatedContractInfo, KeySpaceError<StorageReadErrorKind>> {
        Ok(self.read_info_with_len(tez_accounts)?.0)
    }

    /// Returns the number of bytes that `info` takes once stored at the
    /// `/info` key of the account.
    ///
    /// Fails with a write error at that key when `info` does not encode.
    pub fn info_len(
        &self,
        tez_accounts: &impl KeySpace,
        info: &OriginatedContractInfo,
    ) -> Result<u64, KeySpaceError> {
        info.encoded_len().map_err(|e| {
            KeySpaceError::write(
                tez_accounts.name(),
                &self.info_key,
                WriteKind::Encode(e),
            )
        })
    }

    /// Like [Self::read_info], but also returns the number of bytes read
    /// from the `/info` key, so the transfer path can charge the read at
    /// the exact bytes the store returned instead of re-encoding the
    /// record. A contract with no record yet reads as an all-zero record
    /// of length `0`.
    pub fn read_info_with_len(
        &self,
        tez_accounts: &impl KeySpace,
    ) -> Result<(OriginatedContractInfo, u64), KeySpaceError<StorageReadErrorKind>> {
        Ok(tez_accounts
            .read_nom_bounded_with_len(&self.info_key, INFO_MAX_BYTES)?
            .map_or_else(
                || {
                    (
                        OriginatedContractInfo {
                            code_size: 0u64.into(),
                            storage_size: 0u64.into(),
                            used_bytes: Zarith::from(0u64),
                            paid_bytes: Zarith::from(0u64),
                        },
                        0,
                    )
                },
                |(info, len)| (info, len as u64),
            ))
    }

    /// Persist the aggregated record in a single host write.
    ///
    /// Fails with a write error when `info` does not encode.
    pub fn write_info(
        &self,
        tez_accounts: &mut impl KeySpace,
        info: &OriginatedContractInfo,
    ) -> Result<(), KeySpaceError> {
        tez_accounts.store_bin(&self.info_key, info)
    }

    /// Only the test suite writes the code blob in isolation: `init`
    /// inlines its own `/data/code` write and refreshes the aggregated
    /// record in one shot, so there is no production caller. Gated to
    /// `test` so it doesn't masquerade as production API.
    ///
    /// Fails as [`Self::read_info`] and [`Self::write_info`] do, and with a write error
    /// when `data` is larger than the largest value that the keyspace accepts.
    #[cfg(test)]
    pub fn set_code(
        &self,
        tez_accounts: &mut impl KeySpace,
        data: &[u8],
    ) -> Result<Zarith, KeySpaceError<StorageReadErrorKind>> {
        tez_accounts.set(&self.code_key, data)?;
        let code_size = data.len() as u64;
        let mut info = self.read_info(tez_accounts)?;
        info.code_size = code_size.into();
        self.write_info(tez_accounts, &info)?;
        Ok(code_size.into())
    }

    /// Returns the storage blob of the contract, or an empty blob for an enshrined
    /// contract.
    ///
    /// Fails with a read error at the `/data/storage` key of the account when the
    /// contract has no storage.
    pub fn storage(
        &self,
        tez_accounts: &impl KeySpace,
    ) -> Result<Vec<u8>, KeySpaceError<StorageReadErrorKind>> {
        if enshrined_contracts::is_enshrined(self.kt1()) {
            return Ok(vec![]);
        }
        tez_accounts.get(&self.storage_key).ok_or_else(|| {
            KeySpaceError::read(
                tez_accounts.name(),
                &self.storage_key,
                ReadKind::Ext(StorageReadErrorKind::NotFound),
            )
        })
    }

    /// [Self::storage], with the durable read charged before it happens, at
    /// the same cost — the base charge included on an enshrined contract,
    /// whose storage is synthetic. Prefer it over [Self::storage] likewise.
    pub fn storage_metered(
        &self,
        tez_accounts: &impl KeySpace,
        operation_gas: &mut TezlinkOperationGas,
    ) -> Result<Vec<u8>, MeteredReadError> {
        if enshrined_contracts::is_enshrined(self.kt1()) {
            consume_storage_read_milligas(operation_gas, 1, 0)?;
            return Ok(vec![]);
        }
        // `init` always writes the blob: an absent one is a corrupt account.
        read_all_metered(tez_accounts, operation_gas, &self.storage_key)?.ok_or_else(
            || {
                MeteredReadError::from(KeySpaceError::read(
                    tez_accounts.name(),
                    &self.storage_key,
                    ReadKind::Ext(StorageReadErrorKind::NotFound),
                ))
            },
        )
    }

    /// Returns the code size that the `/info` record of the contract holds.
    ///
    /// Fails as [`Self::read_info`] does.
    pub fn code_size(
        &self,
        tez_accounts: &impl KeySpace,
    ) -> Result<Zarith, KeySpaceError<StorageReadErrorKind>> {
        Ok(self.read_info(tez_accounts)?.code_size.into())
    }

    /// Returns the contract's `used_bytes` watermark, or `0` if nothing
    /// has been written yet.
    ///
    /// Fails as [`Self::read_info`] does.
    pub fn used_bytes(
        &self,
        tez_accounts: &impl KeySpace,
    ) -> Result<Zarith, KeySpaceError<StorageReadErrorKind>> {
        Ok(self.read_info(tez_accounts)?.used_bytes)
    }

    /// Returns the contract's `paid_bytes` watermark, or `0` if nothing
    /// has been written yet.
    ///
    /// Fails as [`Self::read_info`] does.
    pub fn paid_bytes(
        &self,
        tez_accounts: &impl KeySpace,
    ) -> Result<Zarith, KeySpaceError<StorageReadErrorKind>> {
        Ok(self.read_info(tez_accounts)?.paid_bytes)
    }

    /// Persists `data` as the contract's main storage and refreshes the
    /// `storage_size` field of the aggregated record. Returns the signed
    /// byte-length delta between the new and the previous content. Returns
    /// zero on enshrined contracts.
    ///
    /// The previous size is read from the record's `storage_size` (kept in
    /// sync with the blob), so this no longer needs a separate
    /// `store_value_size` call on the storage blob.
    ///
    /// Test-only: the transfer path computes the updated record with the
    /// pure [OriginatedContractInfo::with_storage_size] and commits it via
    /// [Self::write_storage_and_info]. Gated to `test` so it doesn't
    /// masquerade as production API.
    ///
    /// Fails as [`Self::read_info`] and [`Self::write_info`] do, and with a write error
    /// when `data` is larger than the largest value that the keyspace accepts.
    #[cfg(test)]
    pub fn set_storage(
        &self,
        tez_accounts: &mut impl KeySpace,
        data: &[u8],
    ) -> Result<StorageDelta, KeySpaceError<StorageReadErrorKind>> {
        if enshrined_contracts::is_enshrined(self.kt1()) {
            return Ok(0.into());
        }
        tez_accounts.set(&self.storage_key, data)?;
        let mut info = self.read_info(tez_accounts)?;
        let new_storage_size = data.len() as u64;
        let prev_storage_size = Zarith::from(info.storage_size.clone()).0;
        info.storage_size = new_storage_size.into();
        self.write_info(tez_accounts, &info)?;
        Ok((BigInt::from(new_storage_size) - prev_storage_size).into())
    }

    /// Initialise an originated contract's durable state, with a zero balance.
    ///
    /// `code` is `Some` for an ordinary origination. It is `None` for a
    /// Tezos X alias, which carries no script of its own: no `/data/code` is
    /// written, so [`TezosOriginatedAccount::code`] resolves the account to the
    /// single shared alias implementation. A zero code size is still recorded
    /// in the aggregated `/info` record so storage-space accounting reads a
    /// definite code size of `0` — the shared code is not charged per alias.
    ///
    /// Fails with a write error when `code` or `storage` is larger than the largest value
    /// that the keyspace accepts, or as [`Self::write_info`] and
    /// [`TezosAccount::set_balance`] do.
    pub fn init(
        &self,
        tez_accounts: &mut impl KeySpace,
        code: Option<&[u8]>,
        storage: &[u8],
        lazy_storage_size_diff: Zarith,
    ) -> Result<StorageSpace, KeySpaceError> {
        if enshrined_contracts::is_enshrined(self.kt1()) {
            return Ok(StorageSpace {
                used_bytes: 0.into(),
                allocated_bytes: 0.into(),
            });
        }
        // Origination always targets a fresh KT1, so the record is built
        // entirely from the blob lengths and the initial lazy-storage
        // delta — no read — and `paid_bytes` starts at the freshly
        // accounted `used_bytes`.
        //
        // `None` (a Tezos X alias) writes no `/data/code` and records a code
        // size of `0` in the aggregated record, so storage-space accounting
        // reads a definite code size of `0` — the shared implementation is not
        // charged per alias.
        let code_size = match code {
            Some(code) => {
                tez_accounts.set(&self.code_key, code)?;
                code.len() as u64
            }
            None => 0,
        };
        tez_accounts.set(&self.storage_key, storage)?;
        let storage_size = storage.len() as u64;
        let info = OriginatedContractInfo::for_new_contract(
            code_size,
            storage_size,
            lazy_storage_size_diff,
        );
        self.write_info(tez_accounts, &info)?;
        // Sanctioned account-balance write: it creates the new contract's
        // balance entry at zero, which moves no value.
        #[allow(clippy::disallowed_methods)]
        self.set_balance(tez_accounts, &Mutez::ZERO)?;
        Ok(StorageSpace {
            used_bytes: info.used_bytes.clone(),
            allocated_bytes: info.used_bytes,
        })
    }

    /// Increment the contract's `used_bytes` watermark by the signed sum
    /// of `storage_size_diff` and `lazy_storage_size_diff`, persisting the
    /// updated record in a single write. No-op on enshrined contracts.
    ///
    /// Test-only: production reaches the same accounting through the pure
    /// [OriginatedContractInfo::with_storage_size] (transfer) or builds the
    /// record directly in [Self::init] (origination). Gated to `test` so it
    /// doesn't masquerade as production API.
    ///
    /// This bumps `used_bytes` by the raw signed delta and leaves
    /// `storage_size` alone (the test sequences [Self::set_storage] first,
    /// which already refreshes it), so it intentionally does not route
    /// through `with_storage_size` — that would re-apply the storage delta.
    ///
    /// Fails as [`Self::read_info`] and [`Self::write_info`] do.
    #[cfg(test)]
    pub fn update_storage_space(
        &self,
        tez_accounts: &mut impl KeySpace,
        storage_size_diff: StorageDelta,
        lazy_storage_size_diff: Zarith,
    ) -> Result<StorageSpace, KeySpaceError<StorageReadErrorKind>> {
        if enshrined_contracts::is_enshrined(self.kt1()) {
            return Ok(StorageSpace {
                used_bytes: 0.into(),
                allocated_bytes: 0.into(),
            });
        }
        let mut info = self.read_info(tez_accounts)?;
        let used_bytes = Zarith(
            info.used_bytes.0.clone() + storage_size_diff.0 .0 + lazy_storage_size_diff.0,
        );
        let already_paid = info.paid_bytes.0.clone();
        let allocated_bytes = if used_bytes.0 > already_paid {
            let diff = Zarith(&used_bytes.0 - &already_paid);
            info.paid_bytes = used_bytes.clone();
            diff
        } else {
            Zarith::from(0u64)
        };
        info.used_bytes = used_bytes.clone();
        self.write_info(tez_accounts, &info)?;
        Ok(StorageSpace {
            used_bytes,
            allocated_bytes,
        })
    }

    /// Persist `data` as the contract's storage blob and `info` as its
    /// aggregated accounting record, in that order. No-op on enshrined
    /// contracts (their storage is synthetic and not accounted).
    ///
    /// The caller computes `info` from the pre-update record via
    /// [OriginatedContractInfo::with_storage_size] and charges gas for the
    /// blob and the record *before* calling this, so the durable writes
    /// happen only once their cost is secured.
    ///
    /// Fails with a write error when `data` is larger than the largest value that the
    /// keyspace accepts, or as [`Self::write_info`] does.
    pub fn write_storage_and_info(
        &self,
        tez_accounts: &mut impl KeySpace,
        data: &[u8],
        info: &OriginatedContractInfo,
    ) -> Result<(), KeySpaceError> {
        if enshrined_contracts::is_enshrined(self.kt1()) {
            return Ok(());
        }
        tez_accounts.set(&self.storage_key, data)?;
        self.write_info(tez_accounts, info)
    }
}

// Used as a value for the durable storage.
#[derive(Debug, Eq, PartialEq, Clone, Default)]
pub struct TezosAccountInfo {
    pub balance: Mutez,
    pub nonce: u64,
    pub pub_key: Option<PublicKey>,
}

impl Encodable for TezosAccountInfo {
    fn rlp_append(&self, s: &mut rlp::RlpStream) {
        s.begin_list(3);
        append_u256_le(s, &U256::from(self.balance.as_u64()));
        append_u64_le(s, &self.nonce);
        match &self.pub_key {
            Some(pub_key) => s.append(&pub_key.to_b58check().as_bytes()),
            None => s.append_empty_data(),
        };
    }
}

impl Decodable for TezosAccountInfo {
    fn decode(rlp: &Rlp) -> Result<Self, rlp::DecoderError> {
        if !rlp.is_list() {
            return Err(rlp::DecoderError::RlpExpectedToBeList);
        }
        if rlp.item_count()? != 3 {
            return Err(rlp::DecoderError::RlpIncorrectListLen);
        }
        let mut it = rlp.iter();
        let balance_decoder = it.next().ok_or(rlp::DecoderError::RlpExpectedToBeList)?;
        let balance = u64::try_from(decode_field_u256_le(&balance_decoder, "balance")?)
            .ok()
            .and_then(|balance| Mutez::try_from(balance).ok())
            .ok_or(rlp::DecoderError::Custom(
                "balance outside the mutez domain",
            ))?;
        let nonce_decoder = it.next().ok_or(rlp::DecoderError::RlpExpectedToBeList)?;
        let nonce = decode_field_u64_le(&nonce_decoder, "nonce")?;
        let pub_key_decoder = it.next().ok_or(rlp::DecoderError::RlpExpectedToBeList)?;
        let pub_key: Option<PublicKey> = if pub_key_decoder.is_empty() {
            None
        } else {
            let vec: Vec<u8> = pub_key_decoder.as_val()?;
            let s: String = String::from_utf8(vec).map_err(|_| {
                rlp::DecoderError::Custom("Invalid public key (not a string)")
            })?;
            let pub_key = PublicKey::from_b58check(&s).map_err(|_| {
                rlp::DecoderError::Custom("Invalid public key (b58check)")
            })?;
            Some(pub_key)
        };

        Ok(TezosAccountInfo {
            balance,
            nonce,
            pub_key,
        })
    }
}

/// Returns the key under which every key of the implicit account
/// `pub_key_hash` sits, relative to the accounts keyspace.
///
/// The RLP info record of the account is at `/info` under this key. Returns a
/// [`KeyError`] if the bytes do not form a valid keyspace key.
pub fn key_to_implicit_account_prefix(
    pub_key_hash: &PublicKeyHash,
) -> Result<Key, KeyError> {
    Key::from_bytes(format!("/tezosx/{pub_key_hash}").as_bytes())
}

/// Returns the key of the RLP info record of the implicit account
/// `pub_key_hash`, under [`key_to_implicit_account_prefix`] in the accounts
/// keyspace.
///
/// Returns a [`KeyError`] if the resulting bytes are not a valid keyspace key.
pub fn key_to_tezos_account(pub_key_hash: &PublicKeyHash) -> Result<Key, KeyError> {
    key_to_implicit_account_prefix(pub_key_hash)?.concat(&INFO_KEY)
}

/// Returns the info record of an implicit account at `key` in `tez_accounts`.
/// `key` must come from [`key_to_tezos_account`].
///
/// Returns `None` when the record is absent or when the host fails to read it.
///
/// Fails with a [`KeySpaceError`] when the stored bytes do not decode into a
/// [`TezosAccountInfo`].
pub fn get_tezos_account_info_at(
    tez_accounts: &impl KeySpace,
    key: &Key,
) -> Result<Option<TezosAccountInfo>, KeySpaceError> {
    tez_accounts.read_rlp(key)
}

/// Returns the info record at `key` as [`get_tezos_account_info_at`] does, or
/// the default record when the record is absent or when the host fails to
/// read it. `key` must come from [`key_to_tezos_account`].
pub fn get_tezos_account_info_or_init_at(
    tez_accounts: &impl KeySpace,
    key: &Key,
) -> Result<TezosAccountInfo, KeySpaceError> {
    Ok(get_tezos_account_info_at(tez_accounts, key)?.unwrap_or_default())
}

/// Replaces the info record of an implicit account at `key` in `tez_accounts`
/// with the RLP encoding of `info`. `key` must come from
/// [`key_to_tezos_account`].
///
/// Fails with a [`KeySpaceError`] when the write fails.
// Sealed by `disallowed-methods`. Use `TezosAccountInfoUpdate` for the
// fields other than the balance.
pub fn set_tezos_account_info_at(
    tez_accounts: &mut impl KeySpace,
    key: &Key,
    info: TezosAccountInfo,
) -> Result<(), KeySpaceError> {
    write_tezos_account_info_at(tez_accounts, key, info)
}

/// Encodes `info` at `key`, the info record of an implicit account.
// Keep private: the seal on `set_tezos_account_info_at` relies on it.
fn write_tezos_account_info_at(
    tez_accounts: &mut impl KeySpace,
    key: &Key,
    info: TezosAccountInfo,
) -> Result<(), KeySpaceError> {
    tez_accounts.store_rlp(key, &info)
}

/// Returns `counter` as the nonce stored in the record of an implicit account.
///
/// Fails with [`WriteKind::Encode`] when `counter` does not fit in a `u64`.
fn counter_to_nonce(counter: &Narith) -> Result<u64, WriteKind> {
    u64::try_from(&counter.0)
        .map_err(|e| WriteKind::Encode(BinError::custom(e.to_string())))
}

/// A pending write of an implicit account's info record that cannot
/// change its balance. Dropping it writes nothing.
pub(crate) struct TezosAccountInfoUpdate<'a, K: KeySpace> {
    tez_accounts: &'a mut K,
    key: &'a Key,
    info: TezosAccountInfo,
}

impl<K: KeySpace> TezosAccountInfoUpdate<'_, K> {
    fn with_pub_key(mut self, pub_key: PublicKey) -> Self {
        self.info.pub_key = Some(pub_key);
        self
    }

    /// Set the account's counter.
    ///
    /// Fails with a write error when `counter` does not fit in a `u64`.
    pub(crate) fn with_counter(
        mut self,
        counter: &Narith,
    ) -> Result<Self, KeySpaceError> {
        self.info.nonce = counter_to_nonce(counter).map_err(|kind| {
            KeySpaceError::write(self.tez_accounts.name(), self.key, kind)
        })?;
        Ok(self)
    }

    /// Write the record back with the balance it was read with.
    pub(crate) fn apply(self) -> Result<(), KeySpaceError> {
        write_tezos_account_info_at(self.tez_accounts, self.key, self.info)
    }
}

pub struct TezosImplicitAccount {
    pub(crate) pkh: PublicKeyHash,
    /// Key of the account's RLP info record in the accounts keyspace, as
    /// [`key_to_tezos_account`] derives it from `pkh`.
    pub(crate) key: Key,
    /// Key of the keyring of the account, `/keyring` under its prefix.
    keyring_key: Key,
}

impl TezosAccount for TezosImplicitAccount {
    fn contract(&self) -> Contract {
        Contract::Implicit(self.pkh.clone())
    }

    fn balance(
        &self,
        tez_accounts: &impl KeySpace,
    ) -> Result<Mutez, KeySpaceError<StorageReadErrorKind>> {
        Ok(get_tezos_account_info_at(tez_accounts, &self.key)?
            .map_or(Mutez::ZERO, |info| info.balance))
    }

    /// Also fails with a read error when the record of the account does not decode, and
    /// with a write error when the keyspace refuses the record.
    fn set_balance(
        &self,
        tez_accounts: &mut impl KeySpace,
        balance: &Mutez,
    ) -> Result<(), KeySpaceError> {
        let mut info = get_tezos_account_info_or_init_at(tez_accounts, &self.key)?;
        info.balance = *balance;
        write_tezos_account_info_at(tez_accounts, &self.key, info)
    }
}

impl TezosImplicitAccount {
    /// The implicit account `pkh`, with the keys of its records.
    ///
    /// Fails with a [`KeyError`] when a key of the account is not a valid key.
    pub(crate) fn from_pkh(pkh: &PublicKeyHash) -> Result<Self, KeyError> {
        let prefix = key_to_implicit_account_prefix(pkh)?;
        Ok(Self {
            pkh: pkh.clone(),
            key: prefix.concat(&INFO_KEY)?,
            keyring_key: prefix.concat(&KEYRING_KEY)?,
        })
    }

    pub fn pkh(&self) -> &PublicKeyHash {
        &self.pkh
    }

    /// Read this account's info record, or the default one when it is
    /// absent, and open it for a balance-preserving update.
    pub(crate) fn info_update<'a, K: KeySpace>(
        &'a self,
        tez_accounts: &'a mut K,
    ) -> Result<TezosAccountInfoUpdate<'a, K>, KeySpaceError> {
        let info = get_tezos_account_info_or_init_at(tez_accounts, &self.key)?;
        Ok(TezosAccountInfoUpdate {
            tez_accounts,
            key: &self.key,
            info,
        })
    }

    /// Returns the counter of the account, or zero when the account has no record.
    ///
    /// Fails with a read error when the record of the account does not decode.
    pub fn counter(&self, tez_accounts: &impl KeySpace) -> Result<Narith, KeySpaceError> {
        match get_tezos_account_info_at(tez_accounts, &self.key)? {
            Some(info) => Ok(Narith::from(info.nonce)),
            None => Ok(Narith::from(0u64)),
        }
    }

    /// Returns the manager of the account: its public key once revealed, its public key
    /// hash before.
    ///
    /// Fails with a read error when the record of the account does not decode.
    pub fn manager(
        &self,
        tez_accounts: &impl KeySpace,
    ) -> Result<Manager, KeySpaceError> {
        match get_tezos_account_info_at(tez_accounts, &self.key)? {
            Some(info) => match info.pub_key {
                Some(pk) => Ok(Manager::Revealed(pk)),
                None => Ok(Manager::NotRevealed(self.pkh.clone())),
            },
            None => Ok(Manager::NotRevealed(self.pkh.clone())),
        }
    }

    /// [`Self::manager`], with the read of the info record charged first.
    pub fn manager_metered(
        &self,
        tez_accounts: &impl KeySpace,
        operation_gas: &mut TezlinkOperationGas,
    ) -> Result<Manager, MeteredReadError> {
        let size = tez_accounts.value_length(&self.key).unwrap_or(0);
        consume_storage_read_milligas(operation_gas, 1, size as u64)?;
        Ok(self.manager(tez_accounts)?)
    }

    /// Records `public_key` as the revealed public key of the account, and creates the
    /// record of the account when it is absent.
    ///
    /// Fails with a read error when the record of the account does not decode.
    pub fn set_manager_public_key(
        &self,
        tez_accounts: &mut impl KeySpace,
        public_key: &tezos_smart_rollup::types::PublicKey,
    ) -> Result<(), KeySpaceError> {
        self.info_update(tez_accounts)?
            .with_pub_key(public_key.clone())
            .apply()
    }

    /// Returns whether the account has a record.
    ///
    /// Fails with a read error when the record of the account does not decode.
    pub fn allocated(&self, tez_accounts: &impl KeySpace) -> Result<bool, KeySpaceError> {
        Ok(get_tezos_account_info_at(tez_accounts, &self.key)?.is_some())
    }

    /// Allocate an account in the durable storage. Does nothing if account was
    /// already allocated.
    ///
    /// Fails as [`Self::allocated`] does, and with a write error when the keyspace
    /// refuses the record.
    pub fn allocate(
        &self,
        tez_accounts: &mut impl KeySpace,
    ) -> Result<bool, KeySpaceError> {
        if self.allocated(tez_accounts)? {
            return Ok(true);
        }
        // TODO: use a global counter instead of initializing counter at 0
        write_tezos_account_info_at(
            tez_accounts,
            &self.key,
            TezosAccountInfo::default(),
        )?;
        Ok(false)
    }

    /// Returns whether the account has a keyring: whether it is stateful. The
    /// lookup is charged first, as a read of no bytes: the keyring is not read.
    pub fn has_keyring(
        &self,
        tez_accounts: &impl KeySpace,
        operation_gas: &mut TezlinkOperationGas,
    ) -> Result<bool, mir::gas::OutOfGas> {
        consume_storage_read_milligas(operation_gas, 1, 0)?;
        Ok(tez_accounts.contains(&self.keyring_key))
    }

    /// Returns the keyring of the account, if it has one.
    ///
    /// Fails with a read error when the stored keyring does not decode.
    pub fn keyring(
        &self,
        tez_accounts: &impl KeySpace,
    ) -> Result<Option<Keyring>, KeySpaceError> {
        Ok(tez_accounts
            .read_nom::<KeyringRecord>(&self.keyring_key)?
            .map(|record| record.keyring))
    }

    /// [Self::keyring], with the bytes the account paid for it.
    ///
    /// Fails with a read error when the stored record does not decode.
    pub fn keyring_record(
        &self,
        tez_accounts: &impl KeySpace,
    ) -> Result<Option<KeyringRecord>, KeySpaceError> {
        tez_accounts.read_nom(&self.keyring_key)
    }

    /// [Self::keyring_record], charged before the work: the read, and the
    /// decoding of the Micheline. The keys are not validated again.
    ///
    /// Without keyring nothing is charged, as for the other metered reads.
    pub fn keyring_metered(
        &self,
        tez_accounts: &impl KeySpace,
        operation_gas: &mut TezlinkOperationGas,
    ) -> Result<Option<KeyringRecord>, MeteredReadError> {
        let Some(bytes) =
            read_all_metered(tez_accounts, operation_gas, &self.keyring_key)?
        else {
            return Ok(None);
        };
        let micheline_size = bytes.len().saturating_sub(KEYRING_RECORD_PREFIX_SIZE);
        operation_gas.remaining.consume(
            mir::gas::interpret_cost::micheline_decoding_bytes(micheline_size)
                .map_err(|_| mir::gas::OutOfGas)?,
        )?;
        KeyringRecord::nom_read_exact(&bytes)
            .map(Some)
            .map_err(|e| {
                MeteredReadError::Storage(KeySpaceError::read(
                    tez_accounts.name(),
                    &self.keyring_key,
                    e.into(),
                ))
            })
    }

    /// Writes `keyring` as the first keyring of the account, and records all
    /// its bytes as paid. Returns the bytes it uses as both `used_bytes` and
    /// `allocated_bytes`.
    ///
    /// The account must have no keyring: the bytes it paid for before are
    /// overwritten.
    ///
    /// The encoding and the write are charged before they are made. Fails with
    /// a write error when `keyring` does not encode, before any write, and when
    /// the keyspace refuses the write.
    pub fn install_keyring(
        &self,
        tez_accounts: &mut impl KeySpace,
        operation_gas: &mut TezlinkOperationGas,
        keyring: &Keyring,
    ) -> Result<StorageSpace, MeteredWriteError> {
        Ok(self
            .write_keyring(tez_accounts, operation_gas, keyring, 0)?
            .0)
    }

    /// Writes `keyring` in place of `previous`, the record of the account
    /// that the caller read.
    ///
    /// Returns the bytes that `keyring` uses, and as `allocated_bytes` the
    /// bytes to pay: the bytes beyond the paid bytes of `previous`, or 0. The
    /// paid bytes then become the larger of the two.
    ///
    /// Also returns the Micheline of `keyring`, which a receipt shows.
    ///
    /// Charged and fails as [`Self::install_keyring`] does.
    pub fn update_keyring(
        &self,
        tez_accounts: &mut impl KeySpace,
        operation_gas: &mut TezlinkOperationGas,
        previous: &KeyringRecord,
        keyring: &Keyring,
    ) -> Result<(StorageSpace, Vec<u8>), MeteredWriteError> {
        self.write_keyring(tez_accounts, operation_gas, keyring, previous.paid_bytes)
    }

    /// Writes the record of `keyring`, whose paid bytes are `paid_bytes` or
    /// the bytes it uses when larger, in a single write. Also returns the
    /// Micheline of `keyring`.
    fn write_keyring(
        &self,
        tez_accounts: &mut impl KeySpace,
        operation_gas: &mut TezlinkOperationGas,
        keyring: &Keyring,
        paid_bytes: u32,
    ) -> Result<(StorageSpace, Vec<u8>), MeteredWriteError> {
        let storage = keyring
            .encode(&mut operation_gas.remaining)?
            .map_err(|e| self.keyring_encode_error(tez_accounts, e))?;
        let record_size = KEYRING_RECORD_PREFIX_SIZE.saturating_add(storage.len());
        consume_storage_write_milligas(operation_gas, 1, record_size as u64)?;
        let space = self.write_record(tez_accounts, &storage, paid_bytes)?;
        Ok((space, storage))
    }

    fn keyring_encode_error(
        &self,
        tez_accounts: &impl KeySpace,
        e: BinError,
    ) -> KeySpaceError {
        KeySpaceError::write(tez_accounts.name(), &self.keyring_key, WriteKind::Encode(e))
    }

    /// [`Self::write_keyring`], for the encoding `storage` of the keyring.
    fn write_record(
        &self,
        tez_accounts: &mut impl KeySpace,
        storage: &[u8],
        paid_bytes: u32,
    ) -> Result<StorageSpace, KeySpaceError> {
        let encode_error = |e| self.keyring_encode_error(tez_accounts, e);
        // As L1 counts them: with the 4 bytes of the length prefix with which
        // L1 stores the keyring.
        let used_bytes = u32::try_from(storage.len())
            .ok()
            .and_then(|len| len.checked_add(4))
            .ok_or_else(|| encode_error(BinError::custom("keyring too large".into())))?;
        let new_paid_bytes = paid_bytes.max(used_bytes);
        tez_accounts.set(
            &self.keyring_key,
            [&new_paid_bytes.to_le_bytes()[..], storage].concat(),
        )?;
        Ok(StorageSpace {
            used_bytes: Zarith(BigInt::from(used_bytes)),
            allocated_bytes: Zarith(BigInt::from(
                new_paid_bytes.saturating_sub(paid_bytes),
            )),
        })
    }
}

#[cfg(test)]
mod tests {
    #[test]
    fn set_manager_public_key_reveals_manager() {
        use super::Manager;
        use tezos_crypto_rs::{public_key::PublicKey, public_key_hash::PublicKeyHash};
        use tezos_evm_runtime::runtime::MockKernelHost;
        use tezos_evm_runtime::runtime_keyspaces::RuntimeKeyspaces;

        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let pkh =
            PublicKeyHash::from_b58check("tz1KqTpEZ7Yob7QbPE4Hy4Wo8fHG8LhKxZSx").unwrap();
        let public_key = PublicKey::from_b58check(
            "edpkuBknW28nW72KG6RoHtYW7p12T6GKc7nAbwYX5m8Wd9sDVC9yav",
        )
        .unwrap();
        let account = crate::context::implicit_from_public_key_hash(&pkh).unwrap();

        // Reveal records the public key as the account's manager. It writes no
        // `/origin` record — an implicit account is Native by construction.
        account
            .set_manager_public_key(rk.tez_accounts_mut(), &public_key)
            .unwrap();
        assert_eq!(
            account.manager(rk.tez_accounts()).unwrap(),
            Manager::Revealed(public_key)
        );
    }
}

#[cfg(test)]
mod test {
    // Tests read blobs directly, with no operation to charge, and write
    // account records whole to set up their state.
    #![allow(clippy::disallowed_methods)]

    use super::*;
    use crate::account_storage::{TezosAccountInfo, TezosImplicitAccount};
    use crate::context::{
        implicit_from_contract, implicit_from_public_key_hash, originated_from_contract,
    };
    use primitive_types::U256;
    use tezos_crypto_rs::PublicKeyWithHash;
    use tezos_evm_runtime::runtime::MockKernelHost;
    use tezos_evm_runtime::runtime_keyspaces::RuntimeKeyspaces;
    use tezos_tezlink::operation_result::StatefulAccountError;
    use tezosx_interfaces::TezosXRuntimeError;

    /// Build the live implicit account for `pkh` (RLP `/info` layout).
    fn implicit(pkh: &PublicKeyHash) -> TezosImplicitAccount {
        implicit_from_public_key_hash(pkh).expect("implicit account resolution")
    }

    /// Build the live implicit account for an implicit `contract`.
    fn implicit_of(contract: &Contract) -> TezosImplicitAccount {
        implicit_from_contract(contract).expect("implicit account resolution")
    }

    /// Build the originated account for `contract` under the test root.
    fn originated(contract: &Contract) -> TezosOriginatedAccount {
        originated_from_contract(contract).expect("originated account resolution")
    }

    fn keyring_key1() -> PublicKey {
        PublicKey::from_b58check("edpkuBknW28nW72KG6RoHtYW7p12T6GKc7nAbwYX5m8Wd9sDVC9yav")
            .unwrap()
    }

    /// `{default: keyring_key1, rescue_key: <an SLH-DSA key>}`.
    fn base_keyring() -> Keyring {
        Keyring::new(vec![
            ("default".to_string(), keyring_key1()),
            (
                "rescue_key".to_string(),
                PublicKey::from_b58check(
                    "SLpk1s8JAG7bvj8qEETpaRk9VnZ4n7F3U6dht9rLaJE73TSUeVbunb",
                )
                .unwrap(),
            ),
        ])
        .unwrap()
    }

    #[test]
    fn a_written_keyring_is_read() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let account = implicit(
            &PublicKeyHash::from_b58check("tz1KqTpEZ7Yob7QbPE4Hy4Wo8fHG8LhKxZSx")
                .unwrap(),
        );
        assert_eq!(account.keyring(rk.tez_accounts()).unwrap(), None);
        let changed = base_keyring()
            .add_key(
                "k2",
                PublicKey::from_b58check(
                    "sppk7cdA7Afj8MvuBFrP6KsTLfbM5DtH9GwYaRZwCf5tBVCz6UKGQFR",
                )
                .unwrap(),
                Ok::<_, StatefulAccountError>,
            )
            .unwrap();
        // The second keyring is written over the first.
        for keyring in [base_keyring(), changed] {
            account
                .write_keyring(
                    rk.tez_accounts_mut(),
                    &mut TezlinkOperationGas::default(),
                    &keyring,
                    0,
                )
                .unwrap();
            let storage = keyring.to_bytes().unwrap();
            let paid_bytes = (storage.len() as u32 + 4).to_le_bytes();
            assert_eq!(account.keyring(rk.tez_accounts()).unwrap(), Some(keyring));
            // Under the account, next to its info record, after its paid
            // bytes.
            let at = |suffix: &str| {
                let path =
                    format!("/tezosx/tz1KqTpEZ7Yob7QbPE4Hy4Wo8fHG8LhKxZSx/{suffix}");
                rk.tez_accounts()
                    .get(&Key::from_bytes(path.as_bytes()).unwrap())
            };
            assert_eq!(at("keyring"), Some([&paid_bytes[..], &storage].concat()));
        }
    }

    #[test]
    fn a_corrupted_keyring_is_a_read_error() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let account = implicit(
            &PublicKeyHash::from_b58check("tz1KqTpEZ7Yob7QbPE4Hy4Wo8fHG8LhKxZSx")
                .unwrap(),
        );
        // Cut in its paid bytes, then paid bytes with no keyring after them.
        for stored in [vec![0xde, 0xad], vec![0; KEYRING_RECORD_PREFIX_SIZE]] {
            rk.tez_accounts_mut()
                .set(&account.keyring_key, &stored)
                .unwrap();
            assert!(account.keyring(rk.tez_accounts()).is_err());
        }
    }

    /// [`base_keyring`] and, before it, the keys `k2`, ... in `others`.
    fn keyring_of(others: &[&str]) -> Keyring {
        let mut keyring = base_keyring();
        for (i, key) in others.iter().enumerate() {
            keyring = keyring
                .add_key(
                    &format!("k{}", i + 2),
                    PublicKey::from_b58check(key).unwrap(),
                    Ok::<_, StatefulAccountError>,
                )
                .unwrap();
        }
        keyring
    }

    const SPPK: &str = "sppk7cdA7Afj8MvuBFrP6KsTLfbM5DtH9GwYaRZwCf5tBVCz6UKGQFR";
    const EDPK2: &str = "edpktzNbDAUjUk697W7gYg2CRuBQjyPxbEg8dLccYYwKSKvkPvjtV9";
    const EDPK3: &str = "edpkuTXkJDGcFd5nh6VvMz8phXxU3Bi7h6hqgywNFi1vZTfQNnS1RV";

    /// The bytes `keyring` uses.
    fn used(keyring: &Keyring) -> Zarith {
        Zarith(BigInt::from(keyring.to_bytes().unwrap().len() + 4))
    }

    fn space(used_bytes: &Zarith, allocated_bytes: u64) -> StorageSpace {
        StorageSpace {
            used_bytes: used_bytes.clone(),
            allocated_bytes: Zarith(BigInt::from(allocated_bytes)),
        }
    }

    fn account() -> TezosImplicitAccount {
        implicit(
            &PublicKeyHash::from_b58check("tz1KqTpEZ7Yob7QbPE4Hy4Wo8fHG8LhKxZSx")
                .unwrap(),
        )
    }

    #[test]
    fn an_installed_keyring_pays_for_all_its_bytes() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let account = account();
        let keyring = keyring_of(&[]);
        // The sequence (5 bytes); `Pair "default" 0x00<32 bytes>`: the pair
        // (2), the name (12) and the key (38); `Pair "rescue_key"
        // 0x05<32 bytes>`: the pair (2), the name (15) and the key (38); with
        // a 4-byte length prefix.
        let size = Zarith(BigInt::from(116));
        assert_eq!(used(&keyring), size);
        assert_eq!(
            account
                .install_keyring(
                    rk.tez_accounts_mut(),
                    &mut TezlinkOperationGas::default(),
                    &keyring
                )
                .unwrap(),
            space(&size, 116)
        );
        assert_eq!(
            account.keyring_record(rk.tez_accounts()).unwrap(),
            Some(KeyringRecord {
                keyring,
                paid_bytes: 116
            })
        );
    }

    #[test]
    fn a_keyring_pays_only_for_its_growth_beyond_its_paid_bytes() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let account = account();
        let one = keyring_of(&[]);
        let two = keyring_of(&[SPPK]);
        let three = keyring_of(&[SPPK, EDPK2]);
        let four = keyring_of(&[SPPK, EDPK2, EDPK3]);
        let size = |keyring: &Keyring| u32::try_from(used(keyring).0).unwrap();
        account
            .install_keyring(
                rk.tez_accounts_mut(),
                &mut TezlinkOperationGas::default(),
                &one,
            )
            .unwrap();
        // (keyring, bytes to pay, paid bytes after)
        let steps = [
            // It grows: it pays for the growth.
            (&three, size(&three) - size(&one), size(&three)),
            // It shrinks: it pays nothing and keeps its paid bytes.
            (&one, 0, size(&three)),
            // It grows back within its paid bytes: it pays nothing.
            (&two, 0, size(&three)),
            (&three, 0, size(&three)),
            // It grows beyond them: it pays for the excess only.
            (&four, size(&four) - size(&three), size(&four)),
        ];
        for (keyring, to_pay, paid_bytes) in steps {
            let previous = account.keyring_record(rk.tez_accounts()).unwrap().unwrap();
            assert_eq!(
                account
                    .update_keyring(
                        rk.tez_accounts_mut(),
                        &mut TezlinkOperationGas::default(),
                        &previous,
                        keyring
                    )
                    .unwrap()
                    .0,
                space(&used(keyring), u64::from(to_pay))
            );
            assert_eq!(
                account.keyring_record(rk.tez_accounts()).unwrap(),
                Some(KeyringRecord {
                    keyring: keyring.clone(),
                    paid_bytes
                })
            );
        }
    }

    // The read and the decoding are charged before they happen, and only
    // when there is a keyring.
    #[test]
    fn keyring_metered_charges_before_reading() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let account = implicit(&PublicKeyHash::from_b58check(BOOTSTRAP1_PKH).unwrap());
        let mut gas = TezlinkOperationGas::start_milligas(1_000_000).unwrap();
        assert!(matches!(
            account.keyring_metered(rk.tez_accounts(), &mut gas),
            Ok(None)
        ));
        assert_eq!(u64::from(gas.total_milligas_consumed()), 0);

        let keyring = base_keyring();
        account
            .install_keyring(
                rk.tez_accounts_mut(),
                &mut TezlinkOperationGas::default(),
                &keyring,
            )
            .unwrap();
        let record = account.keyring_record(rk.tez_accounts()).unwrap();
        // The paid bytes, then the binary Micheline.
        let micheline_size = keyring.to_bytes().unwrap().len();
        let stored_len = (KEYRING_RECORD_PREFIX_SIZE + micheline_size) as u64;
        // 20 milligas per byte of Micheline.
        let cost =
            crate::storage_read_cost_milligas(1, stored_len) + 20 * micheline_size as u64;
        let mut gas = TezlinkOperationGas::start_milligas(cost).unwrap();
        assert_eq!(
            account
                .keyring_metered(rk.tez_accounts(), &mut gas)
                .unwrap(),
            record
        );
        assert_eq!(u64::from(gas.total_milligas_consumed()), cost);
        let mut gas = TezlinkOperationGas::start_milligas(cost - 1).unwrap();
        assert!(matches!(
            account.keyring_metered(rk.tez_accounts(), &mut gas),
            Err(MeteredReadError::OutOfGas(_))
        ));
    }

    // The encoding and the write are charged before the write, which a lack
    // of gas prevents.
    #[test]
    fn install_keyring_charges_before_writing() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let account = implicit(&PublicKeyHash::from_b58check(BOOTSTRAP1_PKH).unwrap());
        let keyring = base_keyring();
        let mut encoding = mir::gas::Gas::new(1_000_000);
        let micheline = keyring.encode(&mut encoding).unwrap().unwrap();
        let cost = u64::from(1_000_000 - encoding.milligas().unwrap())
            + crate::storage_write_cost_milligas(
                1,
                (KEYRING_RECORD_PREFIX_SIZE + micheline.len()) as u64,
            );
        let mut gas = TezlinkOperationGas::start_milligas(cost - 1).unwrap();
        assert!(matches!(
            account.install_keyring(rk.tez_accounts_mut(), &mut gas, &keyring),
            Err(MeteredWriteError::OutOfGas(_))
        ));
        assert_eq!(account.keyring(rk.tez_accounts()).unwrap(), None);
        let mut gas = TezlinkOperationGas::start_milligas(cost).unwrap();
        account
            .install_keyring(rk.tez_accounts_mut(), &mut gas, &keyring)
            .unwrap();
        assert_eq!(u64::from(gas.total_milligas_consumed()), cost);
    }

    // The whole info record is charged, since it is read whole.
    #[test]
    fn manager_metered_charges_the_info_record() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let account = implicit(&PublicKeyHash::from_b58check(BOOTSTRAP1_PKH).unwrap());
        let mut gas = TezlinkOperationGas::start_milligas(1_000_000).unwrap();
        assert!(matches!(
            account.manager_metered(rk.tez_accounts(), &mut gas),
            Ok(Manager::NotRevealed(_))
        ));
        assert_eq!(
            u64::from(gas.total_milligas_consumed()),
            crate::storage_read_cost_milligas(1, 0)
        );
        let key = PublicKey::from_b58check(
            "edpkuBknW28nW72KG6RoHtYW7p12T6GKc7nAbwYX5m8Wd9sDVC9yav",
        )
        .unwrap();
        account
            .set_manager_public_key(rk.tez_accounts_mut(), &key)
            .unwrap();
        let size = rk.tez_accounts().value_length(&account.key).unwrap();
        let cost = crate::storage_read_cost_milligas(1, size as u64);
        let mut gas = TezlinkOperationGas::start_milligas(cost).unwrap();
        assert_eq!(
            account
                .manager_metered(rk.tez_accounts(), &mut gas)
                .unwrap(),
            Manager::Revealed(key)
        );
        let mut gas = TezlinkOperationGas::start_milligas(cost - 1).unwrap();
        assert!(matches!(
            account.manager_metered(rk.tez_accounts(), &mut gas),
            Err(MeteredReadError::OutOfGas(_))
        ));
    }

    // A corrupted keyring is a read error, never an account without keyring.
    #[test]
    fn keyring_metered_fails_on_a_corrupted_keyring() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let account = implicit(&PublicKeyHash::from_b58check(BOOTSTRAP1_PKH).unwrap());
        account
            .install_keyring(
                rk.tez_accounts_mut(),
                &mut TezlinkOperationGas::default(),
                &base_keyring(),
            )
            .unwrap();
        rk.tez_accounts_mut()
            .set(&account.keyring_key, [0xde, 0xad])
            .unwrap();
        let mut gas = TezlinkOperationGas::start_milligas(10_000_000).unwrap();
        assert!(matches!(
            account.keyring_metered(rk.tez_accounts(), &mut gas),
            Err(MeteredReadError::Storage(_))
        ));
    }

    /// Makes sure that every key of an originated account resolves to its
    /// durable path under `/tez/tez_accounts/contracts/index/<hex>`.
    #[test]
    fn originated_account_keys_keep_their_durable_paths() {
        let contract = Contract::from_b58check(KT1).unwrap();
        let account = originated(&contract);
        let mut encoded = Vec::new();
        contract.bin_write(&mut encoded).unwrap();
        let index = format!("/tez/tez_accounts/contracts/index/{}", hex::encode(encoded));
        for (key, segment) in [
            (&account.key, ""),
            (&account.balance_key, "/balance"),
            (&account.info_key, "/info"),
            (&account.code_key, "/data/code"),
            (&account.storage_key, "/data/storage"),
            (&account.origin_key, "/origin"),
        ] {
            assert_eq!(
                [b"/tez/tez_accounts", key.as_bytes()].concat(),
                format!("{index}{segment}").into_bytes()
            );
        }
    }

    /// obtained by `octez-client show address bootstrap1` in mockup mode
    const BOOTSTRAP1_PKH: &str = "tz1KqTpEZ7Yob7QbPE4Hy4Wo8fHG8LhKxZSx";
    const BOOTSTRAP1_PK: &str = "edpkuBknW28nW72KG6RoHtYW7p12T6GKc7nAbwYX5m8Wd9sDVC9yav";
    const KT1: &str = "KT1QbKzQAyJtzprfvUJZv8VGqwQNch2o89di";

    /// Seed the live RLP `/info` record for `pkh` directly via the durable
    /// storage helper, bypassing the account API, so the read tests below
    /// verify that the account reads from the right path / layout.
    fn seed_account_info(
        tez_accounts: &mut impl KeySpace,
        pkh: &PublicKeyHash,
        info: TezosAccountInfo,
    ) {
        set_tezos_account_info(tez_accounts, pkh, info)
            .expect("seeding the account info should succeed");
    }

    // Read tests seed the live RLP `/info` record directly (not through the
    // account API) to verify the account reads at the right path / layout.
    #[test]
    fn test_read_balance() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();

        let balance: Narith = 2944_u64.into();

        let pkh = PublicKeyHash::from_b58check(BOOTSTRAP1_PKH)
            .expect("PublicKeyHash base58 conversion should succeeded");

        seed_account_info(
            rk.tez_accounts_mut(),
            &pkh,
            TezosAccountInfo {
                balance: Mutez::try_from(&balance).unwrap(),
                nonce: 0,
                pub_key: None,
            },
        );

        let account = implicit(&pkh);

        let read_balance = account
            .balance(rk.tez_accounts())
            .expect("read_balance should have succeeded");

        assert_eq!(balance, read_balance.to_narith());
    }

    #[test]
    fn test_read_counter() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();

        let counter: Narith = 3u64.into();

        let pkh = PublicKeyHash::from_b58check(BOOTSTRAP1_PKH)
            .expect("PublicKeyHash base58 conversion should succeeded");

        seed_account_info(
            rk.tez_accounts_mut(),
            &pkh,
            TezosAccountInfo {
                balance: Mutez::ZERO,
                nonce: 3,
                pub_key: None,
            },
        );

        let account = implicit(&pkh);

        let read_counter = account
            .counter(rk.tez_accounts())
            .expect("read_counter should have succeeded");

        assert_eq!(counter, read_counter);
    }

    #[test]
    fn test_set_and_read_balance() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();

        let balance = Mutez::try_from(4579_u64).unwrap();

        let contract = Contract::from_b58check(BOOTSTRAP1_PKH)
            .expect("Contract base58 conversion should succeeded");

        let account = implicit_of(&contract);

        let () = account
            .set_balance(rk.tez_accounts_mut(), &balance)
            .expect("set_balance should succeeded");

        let read_balance = account
            .balance(rk.tez_accounts())
            .expect("read_balance should have succeeded");

        assert_eq!(balance, read_balance);
    }

    /// A raw-stored balance past the mutez domain (`> i64::MAX`) is a
    /// hard read error — corruption to report, not a state to reach.
    #[test]
    fn test_read_balance_out_of_domain_is_hard_error() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();

        let pkh = PublicKeyHash::from_b58check(BOOTSTRAP1_PKH)
            .expect("PublicKeyHash base58 conversion should succeeded");

        // i64::MAX + 1: outside the mutez domain.
        let out_of_domain_balance = U256::from(i64::MAX as u128 + 1);

        let mut record = rlp::RlpStream::new();
        record.begin_list(3);
        append_u256_le(&mut record, &out_of_domain_balance);
        append_u64_le(&mut record, &0);
        record.append_empty_data();
        rk.tez_accounts_mut()
            .write(&key_to_tezos_account(&pkh).unwrap(), 0, record.out())
            .expect("seeding the raw account info should succeed");

        let account = implicit(&pkh);

        assert!(
            account.balance(rk.tez_accounts()).is_err(),
            "a stored balance past the mutez domain must be a read error"
        );
    }

    /// Same as [`test_read_balance_out_of_domain_is_hard_error`] for the
    /// originated (`KT1`) `/balance` layout: a raw-stored `Narith` past the
    /// mutez domain is a hard read error.
    #[test]
    fn test_read_kt1_balance_out_of_domain_is_hard_error() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();

        let contract = Contract::from_b58check(KT1)
            .expect("Contract base58 conversion should succeeded");
        let account = originated(&contract);

        // i64::MAX + 1: outside the mutez domain.
        let out_of_domain_balance: Narith = (i64::MAX as u64 + 1).into();

        rk.tez_accounts_mut()
            .store_bin(&account.balance_key, &out_of_domain_balance)
            .expect("seeding the raw balance should have succeeded");

        assert!(
            account.balance(rk.tez_accounts()).is_err(),
            "a stored balance past the mutez domain must be a read error"
        );
    }

    /// A credit that would push the balance past the mutez domain
    /// (`Mutez::MAX`) is an error, not an unbounded add.
    #[test]
    fn test_add_balance_past_domain_errors() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();

        let contract = Contract::from_b58check(BOOTSTRAP1_PKH)
            .expect("Contract base58 conversion should succeeded");
        let account = implicit_of(&contract);

        account
            .set_balance(rk.tez_accounts_mut(), &Mutez::MAX)
            .expect("set_balance should have succeeded");

        let result = add_balance(
            &account,
            rk.tez_accounts_mut(),
            Mutez::try_from(1u64).unwrap(),
        );

        assert!(
            result.is_err(),
            "crediting past Mutez::MAX must error instead of wrapping"
        );
        assert_eq!(
            account.balance(rk.tez_accounts()).unwrap(),
            Mutez::MAX,
            "a rejected credit must not mutate the stored balance"
        );
    }

    #[test]
    fn setting_the_counter_keeps_the_balance() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();

        let balance = Mutez::try_from(42u64).unwrap();
        let counter: Narith = 6u64.into();

        let contract = Contract::from_b58check(BOOTSTRAP1_PKH)
            .expect("Contract base58 conversion should succeeded");

        let account = implicit_of(&contract);

        account
            .set_balance(rk.tez_accounts_mut(), &balance)
            .expect("set_balance should have succeeded");
        account
            .info_update(rk.tez_accounts_mut())
            .and_then(|update| update.with_counter(&counter))
            .and_then(TezosAccountInfoUpdate::apply)
            .expect("the counter update should have succeeded");

        let read_balance = account
            .balance(rk.tez_accounts())
            .expect("read_balance should have succeeded");
        let read_counter = account
            .counter(rk.tez_accounts())
            .expect("read_counter should have succeeded");

        assert_eq!(balance, read_balance);
        assert_eq!(counter, read_counter);
    }

    #[test]
    fn test_read_manager() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();

        let pkh = PublicKeyHash::from_b58check(BOOTSTRAP1_PKH)
            .expect("PublicKeyHash base58 conversion should succeeded");
        let public_key = PublicKey::from_b58check(BOOTSTRAP1_PK).unwrap();

        seed_account_info(
            rk.tez_accounts_mut(),
            &pkh,
            TezosAccountInfo {
                balance: Mutez::ZERO,
                nonce: 0,
                pub_key: Some(public_key),
            },
        );

        let account = implicit(&pkh);

        let manager = account
            .manager(rk.tez_accounts())
            .expect("Can't read manager");

        let read_pkh = match manager {
            Manager::NotRevealed(pkh) => {
                panic!("Manager should be revealed (manager key is a pkh: {pkh:?})")
            }
            Manager::Revealed(pk) => pk.pk_hash(),
        };

        assert_eq!(Contract::Implicit(pkh), Contract::Implicit(read_pkh));
    }

    #[test]
    fn test_set_read_manager_public_key() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();

        // Create an account for bootstrap1
        let contract = Contract::from_b58check(BOOTSTRAP1_PKH)
            .expect("Contract base58 conversion should succeeded");

        let account = implicit_of(&contract);

        let public_key = PublicKey::from_b58check(BOOTSTRAP1_PK).unwrap();

        let () = account
            .set_manager_public_key(rk.tez_accounts_mut(), &public_key)
            .expect("set_manager_public_key should have succeeded");

        let manager = Manager::Revealed(public_key);

        let read_manager = account
            .manager(rk.tez_accounts())
            .expect("read_manager should have succeeded");

        assert_eq!(manager, read_manager);
    }

    #[test]
    fn test_read_manager_of_an_unrevealed_account() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();

        // Create an account for bootstrap1
        let pkh = PublicKeyHash::from_b58check(BOOTSTRAP1_PKH)
            .expect("PublicKeyHash base58 conversion should succeeded");

        let contract = Contract::Implicit(pkh);
        let account = implicit_of(&contract);

        account
            .allocate(rk.tez_accounts_mut())
            .expect("Account initialization should have succeeded");

        let pkh = PublicKeyHash::from_b58check(BOOTSTRAP1_PKH)
            .expect("PublicKeyHash base58 conversion should succeeded");

        let manager = Manager::NotRevealed(pkh);

        let read_manager = account
            .manager(rk.tez_accounts())
            .expect("read_manager should have succeeded");

        assert_eq!(manager, read_manager);
    }

    #[test]
    fn test_account_initialization() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();

        // Create an account for bootstrap1
        let pkh = PublicKeyHash::from_b58check(BOOTSTRAP1_PKH)
            .expect("PublicKeyHash base58 conversion should succeeded");

        let contract = Contract::Implicit(pkh);
        let account = implicit_of(&contract);

        let exist = account
            .allocated(rk.tez_accounts())
            .expect("Exist account should have succeeded");

        assert!(!exist);

        account
            .allocate(rk.tez_accounts_mut())
            .expect("Account initialization should have succeeded");

        let exist = account
            .allocated(rk.tez_accounts())
            .expect("Exist account should have succeeded");

        assert!(exist);

        let test_balance = Mutez::try_from(1999_u64).unwrap();

        account
            .set_balance(rk.tez_accounts_mut(), &test_balance)
            .expect("Set balance should have succeeded");

        // Calling init on a contract already initialized will do nothing
        // So the balance should not change and still be 1999
        account
            .allocate(rk.tez_accounts_mut())
            .expect("Account initialization should have succeeded");

        let read_balance = account
            .balance(rk.tez_accounts())
            .expect("Read balance should have succeeded");

        assert_eq!(test_balance, read_balance);
    }

    #[test]
    fn test_set_read_large_code() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();

        // Create an originated account for KT1
        let contract = Contract::from_b58check(KT1).unwrap();
        let account = originated(&contract);

        let code = vec![1u8; 10_000];

        // Set the code of the KT1
        account
            .set_code(rk.tez_accounts_mut(), &code)
            .expect("Setting code of the KT1 should succeed");

        let read_code = account
            .code(rk.tez_accounts())
            .expect("Read the code of the KT1 should succeed");

        assert_eq!(
            Code::Code(code),
            read_code,
            "Set/Read code have inconsistent behavior"
        );
    }

    /// Writing a bigger value grows the watermark and the delta;
    /// `used_bytes` is the live size.
    #[test]
    fn test_update_storage_space_after_grow() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let contract = Contract::from_b58check(KT1).unwrap();
        let account = originated(&contract);

        let code = vec![0xab_u8; 30];
        let storage = vec![0xcd_u8; 20];
        let larger_storage = vec![0x12_u8; 50];

        let StorageSpace {
            allocated_bytes, ..
        } = account
            .init(rk.tez_accounts_mut(), Some(&code), &storage, 0.into())
            .unwrap();
        let initial_size = (code.len() + storage.len()) as u64;
        assert_eq!(allocated_bytes, Zarith::from(initial_size));
        assert_eq!(
            account.used_bytes(rk.tez_accounts()).unwrap(),
            Zarith::from(initial_size)
        );
        assert_eq!(
            account.paid_bytes(rk.tez_accounts()).unwrap(),
            Zarith::from(initial_size)
        );

        let diff = account
            .set_storage(rk.tez_accounts_mut(), &larger_storage)
            .unwrap();
        let StorageSpace {
            allocated_bytes, ..
        } = account
            .update_storage_space(rk.tez_accounts_mut(), diff, 0.into())
            .unwrap();
        let larger_size = (code.len() + larger_storage.len()) as u64;
        assert_eq!(allocated_bytes, Zarith::from(larger_size - initial_size));
        assert_eq!(
            account.used_bytes(rk.tez_accounts()).unwrap(),
            Zarith::from(larger_size)
        );
        assert_eq!(
            account.paid_bytes(rk.tez_accounts()).unwrap(),
            Zarith::from(larger_size)
        );
    }

    #[test]
    fn test_init_writes_a_zero_balance() {
        let contract = Contract::from_b58check(KT1).unwrap();
        let account = originated(&contract);
        for code in [Some(vec![0xab_u8; 30]), None] {
            let mut host = MockKernelHost::default();
            let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
            account
                .init(
                    rk.tez_accounts_mut(),
                    code.as_deref(),
                    &[0xcd_u8; 20],
                    0.into(),
                )
                .unwrap();
            assert!(rk.tez_accounts().contains(&account.balance_key));
            assert_eq!(account.balance(rk.tez_accounts()).unwrap(), Mutez::ZERO);
        }
    }

    /// Writing a smaller value leaves the watermark unchanged and
    /// returns no delta; `used_bytes` is the live size.
    #[test]
    fn test_update_storage_space_after_shrink() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let contract = Contract::from_b58check(KT1).unwrap();
        let account = originated(&contract);

        let code = vec![0xab_u8; 30];
        let storage = vec![0xcd_u8; 20];
        let smaller_storage = vec![0x34_u8; 5];

        account
            .init(rk.tez_accounts_mut(), Some(&code), &storage, 0.into())
            .unwrap();
        let initial_size = (code.len() + storage.len()) as u64;

        let diff = account
            .set_storage(rk.tez_accounts_mut(), &smaller_storage)
            .unwrap();
        let StorageSpace {
            allocated_bytes, ..
        } = account
            .update_storage_space(rk.tez_accounts_mut(), diff, 0.into())
            .unwrap();
        assert_eq!(allocated_bytes, Zarith::from(0u64));
        assert_eq!(
            account.used_bytes(rk.tez_accounts()).unwrap(),
            Zarith::from((code.len() + smaller_storage.len()) as u64),
        );
        assert_eq!(
            account.paid_bytes(rk.tez_accounts()).unwrap(),
            Zarith::from(initial_size)
        );
    }

    /// `set_storage` returns the signed byte-length delta.
    #[test]
    fn test_set_storage_returns_signed_diff() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let contract = Contract::from_b58check(KT1).unwrap();
        let account = originated(&contract);

        let first = account
            .set_storage(rk.tez_accounts_mut(), &[0u8; 30])
            .unwrap();
        assert_eq!(first, 30.into(), "first write reports new_len");

        let grow = account
            .set_storage(rk.tez_accounts_mut(), &[0u8; 50])
            .unwrap();
        assert_eq!(grow, 20.into(), "grow reports new_len - prev_len");

        let shrink = account
            .set_storage(rk.tez_accounts_mut(), &[0u8; 5])
            .unwrap();
        assert_eq!(shrink, (-45).into(), "shrink reports the negative delta");

        let same = account
            .set_storage(rk.tez_accounts_mut(), &[1u8; 5])
            .unwrap();
        assert_eq!(same, 0.into(), "same-size overwrite reports zero delta");
    }

    /// `set_storage` early-returns `(0, 0)` on enshrined contracts and
    /// does not write to durable storage.
    #[test]
    fn test_set_storage_returns_zero_for_enshrined() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();

        // Gateway is an enshrined contract; set_storage early-returns on it
        // without touching durable storage.
        const GATEWAY_KT1: &str = "KT18oDJJKXMKhfE1bSuAPGp92pYcwVDiqsPw";
        let contract = Contract::from_b58check(GATEWAY_KT1).unwrap();
        let account = originated(&contract);

        let diff = account
            .set_storage(rk.tez_accounts_mut(), &[0xef_u8; 15])
            .unwrap();
        assert_eq!(
            diff,
            0.into(),
            "enshrined set_storage must report zero delta"
        );
        let StorageSpace {
            used_bytes,
            allocated_bytes,
        } = account
            .update_storage_space(rk.tez_accounts_mut(), diff, 0.into())
            .unwrap();
        assert_eq!(used_bytes, Zarith::from(0u64));
        assert_eq!(allocated_bytes, Zarith::from(0u64));

        assert!(!rk.tez_accounts().contains(&account.storage_key));
        assert!(!rk.tez_accounts().contains(&account.info_key));
    }

    /// `exists` is the guard the transfer pipeline uses to reject calls
    /// to never-originated KT1s before any state write. An enshrined
    /// contract must always report as existing — its code is synthetic
    /// and never written to durable storage.
    #[test]
    fn test_exists_returns_true_for_enshrined() {
        let mut host = MockKernelHost::default();
        let rk = RuntimeKeyspaces::init(&mut host).unwrap();

        const GATEWAY_KT1: &str = "KT18oDJJKXMKhfE1bSuAPGp92pYcwVDiqsPw";
        let contract = Contract::from_b58check(GATEWAY_KT1).unwrap();
        let account = originated(&contract);

        assert!(account.exists(rk.tez_accounts()).unwrap());
    }

    /// A regular originated KT1 with no code blob in storage must report
    /// as not existing — this is the case `transfer` rejects with
    /// `ContractDoesNotExist`.
    #[test]
    fn test_exists_returns_false_when_never_originated() {
        let mut host = MockKernelHost::default();
        let rk = RuntimeKeyspaces::init(&mut host).unwrap();

        let contract = Contract::from_b58check(KT1).unwrap();
        let account = originated(&contract);

        assert!(!account.exists(rk.tez_accounts()).unwrap());
    }

    /// After `set_code` writes a code blob at `/data/code`, `exists`
    /// must report as existing — `Origination` always writes a code blob,
    /// so the presence of one is the marker.
    #[test]
    fn test_exists_returns_true_after_set_code() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();

        let contract = Contract::from_b58check(KT1).unwrap();
        let account = originated(&contract);

        assert!(!account.exists(rk.tez_accounts()).unwrap());
        account
            .set_code(rk.tez_accounts_mut(), &[0xab_u8; 4])
            .unwrap();
        assert!(account.exists(rk.tez_accounts()).unwrap());
    }

    /// `used_bytes` and `paid_bytes` default to zero on a contract that
    /// was never written. The default holds for both freshly-created
    /// accounts (no prior `init`) and for the `paid_bytes` slot of a
    /// contract that has been initialised but whose watermark has not
    /// yet been bumped by the storage-payment pass.
    #[test]
    fn test_getters_default_to_zero_on_absent_path() {
        let mut host = MockKernelHost::default();
        let rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let contract = Contract::from_b58check(KT1).unwrap();
        let account = originated(&contract);

        assert_eq!(
            account.used_bytes(rk.tez_accounts()).unwrap(),
            Zarith::from(0u64)
        );
        assert_eq!(
            account.paid_bytes(rk.tez_accounts()).unwrap(),
            Zarith::from(0u64)
        );
    }

    /// Helper: originate a contract with the given main-storage size,
    /// then return the live account.
    fn init_with_storage(
        tez_accounts: &mut impl KeySpace,
        storage_len: usize,
    ) -> TezosOriginatedAccount {
        let contract = Contract::from_b58check(KT1).unwrap();
        let account = originated(&contract);
        let code = vec![0xab_u8; 30];
        let storage = vec![0xcd_u8; storage_len];
        account
            .init(tez_accounts, Some(&code), &storage, 0.into())
            .unwrap();
        account
    }

    /// A positive `lazy_storage_size_diff` bumps `used_bytes` and the
    /// `paid_bytes` watermark by the same amount.
    #[test]
    fn test_update_storage_space_grows_on_positive_lazy_delta() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let account = init_with_storage(rk.tez_accounts_mut(), 20);
        let prev_used = account.used_bytes(rk.tez_accounts()).unwrap();

        let StorageSpace {
            used_bytes,
            allocated_bytes,
        } = account
            .update_storage_space(rk.tez_accounts_mut(), 0.into(), (65 + 7).into())
            .unwrap();

        assert_eq!(used_bytes, Zarith(prev_used.0.clone() + (65 + 7)));
        assert_eq!(allocated_bytes, Zarith::from((65 + 7) as u64));
        assert_eq!(account.paid_bytes(rk.tez_accounts()).unwrap(), used_bytes);
    }

    /// A negative `lazy_storage_size_diff` lowers `used_bytes` and
    /// leaves `paid_bytes` (the watermark) unchanged.
    #[test]
    fn test_update_storage_space_shrinks_on_negative_lazy_delta() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let account = init_with_storage(rk.tez_accounts_mut(), 20);
        let prev_used = account.used_bytes(rk.tez_accounts()).unwrap();
        let prev_paid = account.paid_bytes(rk.tez_accounts()).unwrap();

        // First grow above the watermark so we have headroom to shrink.
        account
            .update_storage_space(rk.tez_accounts_mut(), 0.into(), 200.into())
            .unwrap();
        let prev_paid_after_grow = account.paid_bytes(rk.tez_accounts()).unwrap();

        let StorageSpace {
            used_bytes,
            allocated_bytes,
        } = account
            .update_storage_space(rk.tez_accounts_mut(), 0.into(), (-100).into())
            .unwrap();

        assert_eq!(used_bytes, Zarith(prev_used.0 + 100));
        assert_eq!(allocated_bytes, Zarith::from(0u64));
        assert_eq!(
            account.paid_bytes(rk.tez_accounts()).unwrap(),
            prev_paid_after_grow
        );
        assert!(prev_paid_after_grow.0 > prev_paid.0);
    }

    /// Zero deltas on both sides are a no-op on `used_bytes` /
    /// `paid_bytes` and report `allocated_bytes = 0`.
    #[test]
    fn test_update_storage_space_unchanged_when_both_diffs_zero() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let account = init_with_storage(rk.tez_accounts_mut(), 20);
        let prev_used = account.used_bytes(rk.tez_accounts()).unwrap();
        let prev_paid = account.paid_bytes(rk.tez_accounts()).unwrap();

        let StorageSpace {
            used_bytes,
            allocated_bytes,
        } = account
            .update_storage_space(rk.tez_accounts_mut(), 0.into(), 0.into())
            .unwrap();

        assert_eq!(used_bytes, prev_used);
        assert_eq!(allocated_bytes, Zarith::from(0u64));
        assert_eq!(account.paid_bytes(rk.tez_accounts()).unwrap(), prev_paid);
    }

    /// `used_bytes` is the sum of both deltas added to the previous
    /// watermark.
    #[test]
    fn test_update_storage_space_sums_storage_and_lazy_diffs() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let account = init_with_storage(rk.tez_accounts_mut(), 20);
        let prev_used = account.used_bytes(rk.tez_accounts()).unwrap();

        let StorageSpace { used_bytes, .. } = account
            .update_storage_space(rk.tez_accounts_mut(), 11.into(), 22.into())
            .unwrap();

        assert_eq!(used_bytes, Zarith(prev_used.0 + 33));
    }

    /// Shrinking below the previous `paid_bytes` watermark leaves the
    /// watermark unchanged and reports `allocated_bytes = 0`.
    #[test]
    fn test_update_storage_space_shrink_below_paid_bytes_no_diff() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let account = init_with_storage(rk.tez_accounts_mut(), 20);

        // Push the watermark up by 500 first.
        account
            .update_storage_space(rk.tez_accounts_mut(), 0.into(), 500.into())
            .unwrap();
        let paid_high = account.paid_bytes(rk.tez_accounts()).unwrap();

        // Now drop used_bytes by 400 (still below the watermark).
        let StorageSpace {
            used_bytes,
            allocated_bytes,
        } = account
            .update_storage_space(rk.tez_accounts_mut(), 0.into(), (-400).into())
            .unwrap();

        assert!(used_bytes.0 < paid_high.0);
        assert_eq!(allocated_bytes, Zarith::from(0u64));
        assert_eq!(account.paid_bytes(rk.tez_accounts()).unwrap(), paid_high);
    }

    /// A non-zero `lazy_storage_size_diff` at origination contributes
    /// to the initial `used_bytes` and `paid_bytes` watermarks.
    #[test]
    fn test_init_with_initial_lazy_storage() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let contract = Contract::from_b58check(KT1).unwrap();
        let account = originated(&contract);

        let code = vec![0xab_u8; 30];
        let storage = vec![0xcd_u8; 20];
        let initial_lazy: u64 = 33 + 65 + 7;

        let StorageSpace {
            used_bytes,
            allocated_bytes,
        } = account
            .init(
                rk.tez_accounts_mut(),
                Some(&code),
                &storage,
                initial_lazy.into(),
            )
            .unwrap();

        let expected = (code.len() + storage.len()) as u64 + initial_lazy;
        assert_eq!(used_bytes, Zarith::from(expected));
        assert_eq!(allocated_bytes, Zarith::from(expected));
        assert_eq!(account.paid_bytes(rk.tez_accounts()).unwrap(), used_bytes);
    }

    /// Enshrined contracts short-circuit `update_storage_space` and
    /// return `(0, 0)` regardless of the deltas they receive.
    #[test]
    fn test_update_storage_space_enshrined_ignores_diffs() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        const GATEWAY_KT1: &str = "KT18oDJJKXMKhfE1bSuAPGp92pYcwVDiqsPw";
        let contract = Contract::from_b58check(GATEWAY_KT1).unwrap();
        let account = originated(&contract);

        let StorageSpace {
            used_bytes,
            allocated_bytes,
        } = account
            .update_storage_space(rk.tez_accounts_mut(), 999_999.into(), 999_999.into())
            .unwrap();

        assert_eq!(used_bytes, Zarith::from(0u64));
        assert_eq!(allocated_bytes, Zarith::from(0u64));
    }

    /// The alias implementation key resolves to
    /// `/tez/tez_accounts/tezosx/__system__/alias_implementation`, under the
    /// root that the Michelson state hash commits to.
    #[test]
    fn alias_implementation_key_keeps_its_durable_path() {
        assert_eq!(
            [b"/tez/tez_accounts", ALIAS_IMPLEMENTATION_KEY.as_bytes()].concat(),
            b"/tez/tez_accounts/tezosx/__system__/alias_implementation"
        );
    }

    fn classify_as_alias(
        tez_accounts: &mut impl KeySpace,
        account: &TezosOriginatedAccount,
    ) {
        use tezosx_interfaces::{AliasInfo, RuntimeId};
        let origin = Origin::Alias(AliasInfo {
            runtime: RuntimeId::Ethereum,
            native_address: "0xabc".to_string(),
        });
        account.set_origin(tez_accounts, &origin).unwrap();
    }

    /// The `Origin` classification round-trips through `set_origin` / `origin`:
    /// an account with no record reads as `None`, and both variants survive a
    /// write/read cycle.
    #[test]
    fn origin_roundtrip() {
        use tezosx_interfaces::{AliasInfo, RuntimeId};

        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let contract = Contract::from_b58check(KT1).unwrap();
        let account = originated(&contract);

        // An account with no `/origin` record carries no classification.
        assert!(account.origin(rk.tez_accounts()).unwrap().is_none());

        // The native variant round-trips.
        account
            .set_origin(rk.tez_accounts_mut(), &Origin::Native)
            .unwrap();
        assert_eq!(
            account.origin(rk.tez_accounts()).unwrap(),
            Some(Origin::Native)
        );

        // The alias variant round-trips.
        let alias = Origin::Alias(AliasInfo {
            runtime: RuntimeId::Tezos,
            native_address: "tz1...".to_string(),
        });
        account.set_origin(rk.tez_accounts_mut(), &alias).unwrap();
        assert_eq!(account.origin(rk.tez_accounts()).unwrap(), Some(alias));
    }

    /// A KT1 classified `Origin::Alias` and carrying no `/data/code` resolves to
    /// the shared implementation, and reports as existing.
    #[test]
    fn alias_code_resolves_to_shared_implementation() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let contract = Contract::from_b58check(KT1).unwrap();
        let account = originated(&contract);

        classify_as_alias(rk.tez_accounts_mut(), &account);
        let implementation = vec![0x02u8, 0x00, 0x00, 0x00, 0x00];
        write_alias_implementation(rk.tez_accounts_mut(), &implementation).unwrap();

        assert_eq!(
            account.code(rk.tez_accounts()).unwrap(),
            Code::Code(implementation)
        );
        assert!(account.exists(rk.tez_accounts()).unwrap());
    }

    /// An alias whose shared implementation has not been seeded is an error, not
    /// a silent fallback.
    #[test]
    fn alias_without_seeded_implementation_errors() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let contract = Contract::from_b58check(KT1).unwrap();
        let account = originated(&contract);

        classify_as_alias(rk.tez_accounts_mut(), &account);
        // Pin the error: an unseeded slot is a `NotSeeded` error at the slot
        // key, not a missing contract.
        assert_eq!(
            account.code(rk.tez_accounts()),
            Err(KeySpaceError::read(
                rk.tez_accounts().name(),
                &ALIAS_IMPLEMENTATION_KEY,
                ReadKind::Ext(StorageReadErrorKind::NotSeeded),
            ))
        );
        // Still classified, so it exists.
        assert!(account.exists(rk.tez_accounts()).unwrap());
    }

    /// A code-less KT1 that is not an alias is a genuinely missing contract:
    /// `code()` errors and `exists()` is false. The `/origin` read only happens
    /// because `/data/code` is absent — a regular contract never pays for it.
    #[test]
    fn code_less_non_alias_is_missing() {
        let mut host = MockKernelHost::default();
        let rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let contract = Contract::from_b58check(KT1).unwrap();
        let account = originated(&contract);

        // Pin the variant: a code-less non-alias must surface as the plain
        // missing-value error, and must not go through the alias branch (which
        // yields the error at the slot key).
        assert_eq!(
            account.code(rk.tez_accounts()),
            Err(KeySpaceError::read(
                rk.tez_accounts().name(),
                &account.code_key,
                ReadKind::Ext(StorageReadErrorKind::NotFound),
            ))
        );
        assert!(!account.exists(rk.tez_accounts()).unwrap());
    }

    /// A code-less KT1 classified `Origin::Native` is not an alias either:
    /// still a genuinely missing contract. Guards against relaxing `is_alias`
    /// to `origin.is_some()`, which would flip every Native-classified code-less
    /// KT1 to the shared forwarder.
    #[test]
    fn code_less_native_classified_is_missing() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let contract = Contract::from_b58check(KT1).unwrap();
        let account = originated(&contract);

        account
            .set_origin(rk.tez_accounts_mut(), &Origin::Native)
            .unwrap();

        assert_eq!(
            account.code(rk.tez_accounts()),
            Err(KeySpaceError::read(
                rk.tez_accounts().name(),
                &account.code_key,
                ReadKind::Ext(StorageReadErrorKind::NotFound),
            ))
        );
        assert!(!account.exists(rk.tez_accounts()).unwrap());
    }

    /// A regular originated contract (with `/data/code`) is unaffected: its own
    /// script is returned and it exists, regardless of the shared slot.
    #[test]
    fn regular_contract_returns_own_code() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let contract = Contract::from_b58check(KT1).unwrap();
        let account = originated(&contract);

        let own_code = vec![0x05u8, 0x01, 0x02, 0x03];
        account.set_code(rk.tez_accounts_mut(), &own_code).unwrap();

        assert_eq!(
            account.code(rk.tez_accounts()).unwrap(),
            Code::Code(own_code)
        );
        assert!(account.exists(rk.tez_accounts()).unwrap());
    }

    /// The `OriginatedContractInfo` binary layout is a fixed cross-language
    /// contract: the OCaml node decodes the same bytes via
    /// `Data_encoding.(tup4 n n z z)`. This test pins the wire format so a
    /// kernel-side encoding change can't silently desync the node decoder.
    /// `code_size`/`storage_size` are `Narith` (`n`), `used`/`paid` are
    /// `Zarith` (`z`); for these small positive values each is a single
    /// byte.
    #[test]
    fn test_info_record_binary_layout() {
        let info = OriginatedContractInfo {
            code_size: 30u64.into(),
            storage_size: 20u64.into(),
            used_bytes: Zarith::from(50u64),
            paid_bytes: Zarith::from(80u64),
        };
        let mut buffer = vec![];
        info.bin_write(&mut buffer).unwrap();
        // n(30)=0x1e, n(20)=0x14, z(50)=0x32 (fits in the 6 low bits of the
        // first z byte), z(80)=0x90 0x01 (80 = 64 + 16: first byte carries
        // the low 6 value bits 0b010000 with the continuation bit set, the
        // second byte the remaining 0b1).
        assert_eq!(buffer, vec![0x1e, 0x14, 0x32, 0x90, 0x01]);

        // Round-trips through the decoder used by the getters.
        let (rest, decoded) = OriginatedContractInfo::nom_read(&buffer).unwrap();
        assert!(rest.is_empty());
        assert_eq!(decoded, info);
    }

    /// A contract just originated reads its record back through the bounded
    /// `store_read` path (`read_info`, capped at [INFO_MAX_BYTES]) and gets
    /// exactly what `init` wrote — the generous bound being larger than the
    /// record is the normal case and must not corrupt the read.
    #[test]
    fn test_bounded_record_read_roundtrips() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let account = init_with_storage(rk.tez_accounts_mut(), 20);

        let info = account.read_info(rk.tez_accounts()).unwrap();
        assert_eq!(info.code_size, Narith::from(30u64));
        assert_eq!(info.storage_size, Narith::from(20u64));
        assert_eq!(info.used_bytes, Zarith::from(50u64));
        assert_eq!(info.paid_bytes, Zarith::from(50u64));
    }

    /// Origination writes the aggregated record with the counters computed
    /// from the code and storage blob lengths.
    #[test]
    fn test_init_writes_aggregated_record() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let contract = Contract::from_b58check(KT1).unwrap();
        let account = originated(&contract);

        let code = vec![0xab_u8; 30];
        let storage = vec![0xcd_u8; 20];
        account
            .init(rk.tez_accounts_mut(), Some(&code), &storage, 0.into())
            .unwrap();

        let info: OriginatedContractInfo = rk
            .tez_accounts()
            .read_nom(&account.info_key)
            .unwrap()
            .expect("the aggregated record must be present after init");
        assert_eq!(info.code_size, Narith::from(30u64));
        assert_eq!(info.storage_size, Narith::from(20u64));
        assert_eq!(info.used_bytes, Zarith::from(50u64));
        assert_eq!(info.paid_bytes, Zarith::from(50u64));
    }

    fn set_tezos_account_info(
        tez_accounts: &mut impl KeySpace,
        pub_key_hash: &PublicKeyHash,
        info: TezosAccountInfo,
    ) -> Result<(), TezosXRuntimeError> {
        Ok(set_tezos_account_info_at(
            tez_accounts,
            &key_to_tezos_account(pub_key_hash)?,
            info,
        )?)
    }
}
