// SPDX-FileCopyrightText: 2022-2023 TriliTech <contact@trili.tech>
// SPDX-FileCopyrightText: 2025 Functori <contact@functori.com>
// SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>
//
// SPDX-License-Identifier: MIT

//! Account addressing, construction, and origin classification helpers.

use crate::account_storage::{TezosImplicitAccount, TezosOriginatedAccount};
use mir::ast::{big_map::BigMapId, AddressHash};
use tezos_protocol::contract::Contract;
use tezos_smart_rollup::types::PublicKeyHash;
use tezos_smart_rollup_keyspace::{Key, KeyError, KeySpace, KeySpaceError};
use tezos_tezlink::operation_result::{
    ContextError, ImplicitToOriginated, OriginatedToImplicit,
};
use tezosx_interfaces::Origin;
use tezosx_types::TezosXRuntimeError;

// Account resolution helpers.

/// Resolve the implicit (`tz1`/`tz2`/`tz3`) account for a public key hash.
///
/// Fails with a [`KeyError`] when a key of the account is not a valid key.
pub fn implicit_from_public_key_hash(
    pkh: &PublicKeyHash,
) -> Result<TezosImplicitAccount, KeyError> {
    let key = crate::account_storage::key_to_tezos_account(pkh)?;
    Ok(TezosImplicitAccount {
        pkh: pkh.clone(),
        key,
    })
}

/// Resolve the implicit account backing a [`Contract`].
///
/// Fails with [`ContextError::OriginatedToImplicit`] on an originated (`KT1`)
/// contract, and with [`ContextError::Key`] when a key of the account is not
/// a valid key.
pub fn implicit_from_contract(
    contract: &Contract,
) -> Result<TezosImplicitAccount, ContextError> {
    match contract {
        Contract::Implicit(pkh) => Ok(implicit_from_public_key_hash(pkh)?),
        Contract::Originated(kt1) => Err(OriginatedToImplicit(kt1.clone()).into()),
    }
}

/// Resolve the originated account backing a [`Contract`] under the Tezos
/// accounts root.
///
/// Fails with [`ContextError::ImplicitToOriginated`] on an implicit contract,
/// and with [`ContextError::Key`] when a key of the account is not a valid
/// key.
pub fn originated_from_contract(
    contract: &Contract,
) -> Result<TezosOriginatedAccount, ContextError> {
    match contract {
        Contract::Originated(kt1) => Ok(TezosOriginatedAccount::from_kt1(kt1)?),
        Contract::Implicit(pkh) => Err(ImplicitToOriginated(pkh.clone()).into()),
    }
}

/// Failure of [`read_origin_for_address`].
#[derive(Debug, thiserror::Error)]
pub enum OriginReadError {
    /// The account key of the KT1 is not valid.
    #[error(transparent)]
    Key(#[from] KeyError),
    /// The origin record of the KT1 does not decode.
    #[error(transparent)]
    KeySpace(#[from] KeySpaceError),
}

impl From<OriginReadError> for TezosXRuntimeError {
    fn from(e: OriginReadError) -> Self {
        match e {
            OriginReadError::Key(e) => TezosXRuntimeError::Key(e),
            OriginReadError::KeySpace(e) => e.into(),
        }
    }
}

/// Read the origin classification (native / alias) for the given address.
pub fn read_origin_for_address(
    tez_accounts: &impl KeySpace,
    address: &AddressHash,
) -> Result<Option<Origin>, OriginReadError> {
    match address {
        // A tz1/2/3 is a public-key hash: it is intrinsically Tezos-native
        // and can never be an alias (aliases are materialized as KT1
        // forwarders). Its classification is therefore [Origin::Native] by
        // construction, with no durable read and no stored `/origin` record.
        AddressHash::Implicit(_) => Ok(Some(Origin::Native)),
        AddressHash::Kt1(kt1) => {
            let originated = TezosOriginatedAccount::from_kt1(kt1)?;
            Ok(originated.origin(tez_accounts)?)
        }
        AddressHash::Sr1(_) => Ok(None),
    }
}

pub mod contracts {
    use mir::ast::ByteReprTrait;

    use super::*;

    pub(crate) const BALANCE: Key = Key::from_static(b"/balance");

    /// The contract index, as a key of the accounts keyspace.
    const INDEX_KEY: Key = Key::from_static(b"/contracts/index");

    /// Returns the key of `contract` under the contract index of the accounts
    /// keyspace, `/contracts/index/<hex>`. `<hex>` is the hex form of the
    /// binary encoding that the context of the octez node uses (see
    /// `octez-codec describe alpha.contract binary schema`). Every key of an
    /// originated account starts with this key.
    ///
    /// Fails when the resulting key is invalid (for example, too long).
    pub fn account_key(contract: &Contract) -> Result<Key, KeyError> {
        let encoded = crate::address_from_contract(contract.clone()).to_bytes_vec();
        INDEX_KEY.concat(format!("/{}", hex::encode(encoded)))
    }
}

pub mod big_maps {
    use mir::ast::big_map::LazyStorageError;
    use tezos_crypto_rs::hash::ScriptExprHash;
    use tezos_evm_runtime::runtime_keyspaces::{BigMapError, BigMapKeyspaceId};

    use super::*;

    /// The key, in the accounts keyspace, of the counter that holds the next
    /// permanent big-map ID.
    pub const NEXT_ID_KEY: Key = Key::from_static(b"/big_map/next_id");

    /// The key of a big map's key type, in its keyspace.
    pub const KEY_TYPE_KEY: Key = Key::from_static(b"/key_type");

    /// The key of a big map's value type, in its keyspace.
    pub const VALUE_TYPE_KEY: Key = Key::from_static(b"/value_type");

    /// The key of a big map's `total_bytes` counter, in its keyspace.
    pub const TOTAL_BYTES_KEY: Key = Key::from_static(b"/total_bytes");

    /// The id of the keyspace of big map `id`, `/tez/big_maps/{id}`.
    ///
    /// Errors with [`LazyStorageError::BigMapNotFound`] if `id` does not fit
    /// in an `i64`.
    pub fn keyspace_id(id: &BigMapId) -> Result<BigMapKeyspaceId, LazyStorageError> {
        i64::try_from(&id.value.0)
            .map(BigMapKeyspaceId)
            .map_err(|_| LazyStorageError::BigMapNotFound(id.clone()))
    }

    /// The error of an access to the keyspace of a big map.
    pub fn big_map_error(err: BigMapError) -> LazyStorageError {
        match err {
            BigMapError::Loader(err) => LazyStorageError::KeySpaceLoader(err),
            BigMapError::UnsupportedInSafeCopy => LazyStorageError::BigMapsUnsupported,
        }
    }

    /// Returns the key of the entry whose packed Michelson key hashes to
    /// `key_hashed`, in the keyspace of its big map. Never fails for a hash.
    pub fn value_key(key_hashed: &ScriptExprHash) -> Result<Key, KeyError> {
        Key::from_bytes(format!("/{}", hex::encode(key_hashed)).as_bytes())
    }
}

pub mod address_registry {
    use mir::ast::{AddressHash, ByteReprTrait};

    use super::*;

    /// The registry, as a key of the accounts keyspace.
    const ROOT: Key = Key::from_static(b"/address_registry");

    /// Returns the key of the registry entry of `address`, relative to the
    /// accounts keyspace.
    ///
    /// Returns a [`KeyError`] if the key breaks the size or path limits of
    /// [`Key`]. The hex encoding of an address hash stays within them.
    pub fn entry_key(address: &AddressHash) -> Result<Key, KeyError> {
        let addr_hex = hex::encode(address.to_bytes_vec());
        ROOT.concat(format!("/{addr_hex}"))
    }

    /// Key of the registry counter (the next free index), relative to the
    /// accounts keyspace.
    pub const COUNTER_KEY: Key = Key::from_static(b"/address_registry/counter");
}

pub mod code {
    use super::*;

    pub(crate) const CODE: Key = Key::from_static(b"/data/code");

    pub(crate) const STORAGE: Key = Key::from_static(b"/data/storage");

    /// Segment of the classification record ([`Origin`]) under the key of an
    /// originated account.
    pub(crate) const ORIGIN: Key = Key::from_static(b"/origin");

    /// Aggregated storage-accounting record: holds [code_size],
    /// [storage_size], [used_bytes] and [paid_bytes] in a single value, so
    /// they can be read and written with one host call. The code and storage
    /// *blobs* (`/data/code`, `/data/storage`) stay separate.
    pub(crate) const INFO: Key = Key::from_static(b"/info");
}

#[cfg(test)]
mod tests {
    use super::*;
    use mir::ast::big_map::LazyStorageError;
    use mir::ast::{BinWriter, ByteReprTrait};
    use num_bigint::BigInt;
    use tezos_crypto_rs::blake2b;
    use tezos_crypto_rs::hash::ContractKt1Hash;
    use tezos_crypto_rs::hash::ScriptExprHash;
    use tezos_evm_runtime::runtime::MockKernelHost;
    use tezos_evm_runtime::runtime_keyspaces::{BigMapKeyspaceId, RuntimeKeyspaces};
    use tezos_smart_rollup_host::path::RefPath;
    use tezos_smart_rollup_host::storage::StorageV1;

    /// Returns the durable path that `key` resolves to in the accounts
    /// keyspace, which prepends its name to every key. This function writes
    /// the name in full, and it does not read the name from the keyspace.
    fn durable(key: &Key) -> Vec<u8> {
        [b"/tez/tez_accounts", key.as_bytes()].concat()
    }

    /// Makes sure that every key of the address registry resolves to its
    /// durable path under `/tez/tez_accounts/address_registry`. The expected
    /// paths are literals, not rebuilt from the key builders, so a builder
    /// that moves a key fails the test.
    #[test]
    fn address_registry_keys_keep_their_durable_paths() {
        assert_eq!(
            durable(&address_registry::COUNTER_KEY),
            b"/tez/tez_accounts/address_registry/counter"
        );
        let zero = AddressHash::default();
        assert_eq!(
            durable(&address_registry::entry_key(&zero).unwrap()),
            format!(
                "/tez/tez_accounts/address_registry/{}",
                hex::encode(zero.to_bytes_vec())
            )
            .into_bytes()
        );
    }

    /// Makes sure that the key of the next-ID counter resolves to its durable
    /// path. The test writes the path in full, so it fails if the key changes.
    #[test]
    fn big_map_next_id_key_keeps_its_durable_path() {
        assert_eq!(
            durable(&big_maps::NEXT_ID_KEY),
            b"/tez/tez_accounts/big_map/next_id"
        );
    }

    /// Makes sure that the keys of a big map are stored at their durable
    /// paths under `/tez/big_maps/<id>`, spelled out in full.
    #[test]
    fn big_map_keys_keep_their_durable_paths() {
        let key_hashed = ScriptExprHash::from([0u8; 32]);
        let value_path = format!("/tez/big_maps/7/{}", hex::encode([0u8; 32]));
        let keys = [
            (big_maps::KEY_TYPE_KEY, "/tez/big_maps/7/key_type"),
            (big_maps::VALUE_TYPE_KEY, "/tez/big_maps/7/value_type"),
            (big_maps::TOTAL_BYTES_KEY, "/tez/big_maps/7/total_bytes"),
            (
                big_maps::value_key(&key_hashed).unwrap(),
                value_path.as_str(),
            ),
        ];
        let mut host = MockKernelHost::default();
        {
            let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
            let id = big_maps::keyspace_id(&BigMapId::from(7)).unwrap();
            let map = rk.big_map_mut(&id).unwrap();
            for (key, _) in &keys {
                map.set(key, key.as_bytes()).unwrap();
            }
        }
        for (key, path) in &keys {
            let path = RefPath::assert_from(path.as_bytes());
            assert_eq!(host.store_read_all(&path).unwrap(), key.as_bytes());
        }
    }

    /// Makes sure that a big-map id names a keyspace if, and only if, it fits
    /// in an `i64`.
    #[test]
    fn big_map_ids_name_a_keyspace_within_i64() {
        for id in [i64::MIN, -1, 0, i64::MAX] {
            assert_eq!(
                big_maps::keyspace_id(&BigMapId::from(id)),
                Ok(BigMapKeyspaceId(id))
            );
        }
        for id in [BigInt::from(i64::MIN) - 1, BigInt::from(i64::MAX) + 1] {
            let id = BigMapId::from(id);
            assert_eq!(
                big_maps::keyspace_id(&id),
                Err(LazyStorageError::BigMapNotFound(id))
            );
        }
    }

    /// Makes sure that the key of a contract resolves to
    /// `/tez/tez_accounts/contracts/index/<hex>`, for an originated contract
    /// and for an implicit one.
    #[test]
    fn account_key_keeps_its_durable_path() {
        let contract =
            Contract::from_b58check("KT18amZmM5W7qDWVt2pH6uj7sCEd3kbzLrHT").unwrap();
        let mut bytes = Vec::new();
        contract.bin_write(&mut bytes).unwrap();
        assert_eq!(
            durable(&contracts::account_key(&contract).unwrap()),
            format!("/tez/tez_accounts/contracts/index/{}", hex::encode(bytes))
                .into_bytes()
        );

        let implicit =
            Contract::from_b58check("tz1KqTpEZ7Yob7QbPE4Hy4Wo8fHG8LhKxZSx").unwrap();
        let mut bytes = Vec::new();
        implicit.bin_write(&mut bytes).unwrap();
        assert_eq!(
            durable(&contracts::account_key(&implicit).unwrap()),
            format!("/tez/tez_accounts/contracts/index/{}", hex::encode(bytes))
                .into_bytes()
        );
    }

    /// The RLP info record of an implicit account resolves to
    /// `/tez/tez_accounts/tezosx/<pkh>/info`.
    #[test]
    fn implicit_account_key_keeps_its_durable_path() {
        let pkh =
            PublicKeyHash::from_b58check("tz1KqTpEZ7Yob7QbPE4Hy4Wo8fHG8LhKxZSx").unwrap();
        assert_eq!(
            durable(&crate::account_storage::key_to_tezos_account(&pkh).unwrap()),
            b"/tez/tez_accounts/tezosx/tz1KqTpEZ7Yob7QbPE4Hy4Wo8fHG8LhKxZSx/info"
        );
    }

    #[test]
    fn read_origin_for_address_implicit_is_native_by_construction() {
        let mut host = MockKernelHost::default();
        let rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let pkh =
            PublicKeyHash::from_b58check("tz1KqTpEZ7Yob7QbPE4Hy4Wo8fHG8LhKxZSx").unwrap();
        let address = AddressHash::Implicit(pkh);

        // An implicit account is Native by construction: classification needs
        // no durable read and stores no `/origin` record.
        assert_eq!(
            read_origin_for_address(rk.tez_accounts(), &address).unwrap(),
            Some(Origin::Native),
        );
    }

    #[test]
    fn read_origin_for_address_kt1_round_trips_classification() {
        let mut host = MockKernelHost::default();
        let mut rk = RuntimeKeyspaces::init(&mut host).unwrap();
        let kt1 = ContractKt1Hash::from(blake2b::digest_160(b"kt1-test-seed"));
        let address = AddressHash::Kt1(kt1.clone());

        // Unrecorded: returns None.
        assert!(read_origin_for_address(rk.tez_accounts(), &address)
            .unwrap()
            .is_none());

        // Native: returns Native.
        TezosOriginatedAccount::from_kt1(&kt1)
            .unwrap()
            .set_origin(rk.tez_accounts_mut(), &Origin::Native)
            .unwrap();
        assert_eq!(
            read_origin_for_address(rk.tez_accounts(), &address).unwrap(),
            Some(Origin::Native),
        );
    }
}
