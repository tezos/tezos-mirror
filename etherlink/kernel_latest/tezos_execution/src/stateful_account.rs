// SPDX-FileCopyrightText: 2026 Trilitech <contact@trili.tech>
// SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>
//
// SPDX-License-Identifier: MIT

//! Stateful accounts of the Michelson runtime, as on Tezos L1.
//!
//! A stateful account is an implicit account whose manager operations are
//! authorized by a *keyring* of named keys instead of its manager key.
//!
//! The keyring holds keys of any scheme of [`PublicKey`]: BLS keys exist
//! only with the `bls` feature. One of them is the rescue key of the
//! account.
//!
//! The keyring is encoded as L1 encodes it: the binary Micheline of a
//! sequence of `Pair <name> <key bytes>`. The account stores it after the
//! bytes it paid for (see [`crate::account_storage::KeyringRecord`]).

use mir::ast::annotations::NO_ANNS;
use mir::ast::Micheline;
use mir::gas::{Gas, OutOfGas};
use mir::lexer::Prim;
use nom::error::{ErrorKind, ParseError};
use tezos_crypto_rs::public_key::PublicKey;
use tezos_data_encoding::enc::{BinError, BinResult, BinWriter};
use tezos_data_encoding::nom::{error::DecodeError, NomReader, NomResult};
use tezos_tezlink::key_name::{KeyName, DEFAULT_KEY_NAME, RESCUE_KEY_NAME};
use tezos_tezlink::operation_result::StatefulAccountError;
use typed_arena::Arena;

/// The maximal number of keys of a keyring.
pub const MAX_KEYS: usize = 10;

/// A keyring: 2 to [`MAX_KEYS`] keys with distinct [`KeyName`]s, one of
/// them [`DEFAULT_KEY_NAME`] and one [`RESCUE_KEY_NAME`], an SLH-DSA key.
///
/// [`Keyring::new`] and the changes of a keyring check these rules.
/// They are enforced whenever a keyring checks its inputs
/// (`%set_keys`, `%add_key`, `%remove_key`, the initial
/// storage of an `Init_account`).
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Keyring {
    keys: Vec<(KeyName, PublicKey)>,
}

impl Keyring {
    /// Returns the keyring of `keys`, in their order.
    ///
    /// # Errors
    ///
    /// The error of the first rule that `keys` breaks, in the order of L1's
    /// `%set_keys`:
    ///
    /// 1. [`StatefulAccountError::EmptyKeyList`]
    /// 2. [`StatefulAccountError::TooManyKeys`]
    /// 3. [`StatefulAccountError::InvalidKeyName`], for the first malformed name
    /// 4. [`StatefulAccountError::DuplicateKeyName`], for the first name given
    ///    twice
    /// 5. [`StatefulAccountError::MissingDefaultKey`]
    /// 6. [`StatefulAccountError::MissingRescueKey`]
    /// 7. [`StatefulAccountError::RescueKeyNotSlhDsa`]
    pub fn new(keys: Vec<(String, PublicKey)>) -> Result<Self, StatefulAccountError> {
        Self::set_keys(keys, Ok)
    }

    /// `%set_keys`: the keyring of `entries`, in their order.
    ///
    /// `verify` turns the payload of an entry into its key, e.g. checks the
    /// proof of possession that comes with it.
    ///
    /// # Errors
    ///
    /// Those of [`Self::new`], and those of `verify` after the names (3) and
    /// before the rules on the set (4).
    pub fn set_keys<T, E: From<StatefulAccountError>>(
        entries: Vec<(String, T)>,
        verify: impl FnMut(T) -> Result<PublicKey, E>,
    ) -> Result<Self, E> {
        Self::build(entries, vec![], verify)
    }

    /// The keyring of `entries` followed by `kept`, checked in the order of
    /// L1:
    ///
    /// ```text
    /// number of keys -> names of `entries` -> `verify` -> rules on the set
    /// ```
    fn build<T, E: From<StatefulAccountError>>(
        entries: Vec<(String, T)>,
        kept: Vec<(KeyName, PublicKey)>,
        mut verify: impl FnMut(T) -> Result<PublicKey, E>,
    ) -> Result<Self, E> {
        if entries.is_empty() {
            return Err(StatefulAccountError::EmptyKeyList.into());
        }
        if entries.len() + kept.len() > MAX_KEYS {
            return Err(StatefulAccountError::TooManyKeys.into());
        }

        // Every name before the first `verify`, which may be costly.
        for (name, _) in &entries {
            KeyName::validate(name)?;
        }
        let mut keys = entries
            .into_iter()
            .map(|(name, payload)| Ok((KeyName::new_unchecked(name), verify(payload)?)))
            .collect::<Result<Vec<_>, E>>()?;

        // The new keys come first, as on L1.
        keys.extend(kept);
        let keyring = Self { keys };
        keyring.validate_set()?;
        Ok(keyring)
    }

    /// Checks the rules on the set of [`Self::new`] (4 to 7).
    fn validate_set(&self) -> Result<(), StatefulAccountError> {
        for (i, (name, _)) in self.keys.iter().enumerate() {
            if self.keys[i + 1..].iter().any(|(other, _)| other == name) {
                return Err(StatefulAccountError::DuplicateKeyName(name.to_string()));
            }
        }
        if self.default_key().is_none() {
            return Err(StatefulAccountError::MissingDefaultKey);
        }
        match self.find(RESCUE_KEY_NAME) {
            None => Err(StatefulAccountError::MissingRescueKey),
            Some(PublicKey::SlhDsa(_)) => Ok(()),
            Some(_) => Err(StatefulAccountError::RescueKeyNotSlhDsa),
        }
    }

    /// The named keys of the keyring, in their order.
    pub fn keys(&self) -> impl ExactSizeIterator<Item = &(KeyName, PublicKey)> {
        self.keys.iter()
    }

    /// The key named `name`.
    pub fn find(&self, name: &str) -> Option<&PublicKey> {
        self.keys.iter().find(|(n, _)| n == name).map(|(_, k)| k)
    }

    /// The key named [`DEFAULT_KEY_NAME`]. A keyring has one; the [`Option`]
    /// spares the kernel a panic should that invariant ever break.
    pub fn default_key(&self) -> Option<&PublicKey> {
        self.find(DEFAULT_KEY_NAME)
    }

    /// `%add_key`: adds the key named `name` first, as L1. `verify` turns
    /// `payload` into the key, as in [`Self::set_keys`].
    ///
    /// # Errors
    ///
    /// In the order of L1: [`StatefulAccountError::TooManyKeys`] when the
    /// keyring is full, [`StatefulAccountError::InvalidKeyName`], those of
    /// `verify`, then the rules on the set of [`Self::new`]
    /// ([`StatefulAccountError::DuplicateKeyName`] when the keyring has a key
    /// named `name`).
    pub fn add_key<T, E: From<StatefulAccountError>>(
        self,
        name: &str,
        payload: T,
        verify: impl FnMut(T) -> Result<PublicKey, E>,
    ) -> Result<Self, E> {
        Self::build(vec![(name.to_string(), payload)], self.keys, verify)
    }

    /// `%remove_key`: removes the key named `name`, keeping the order of the
    /// others.
    ///
    /// # Errors
    ///
    /// In the order of L1:
    /// [`StatefulAccountError::InvalidKeyName`],
    /// [`StatefulAccountError::UnknownKeyName`] when the keyring has no key
    /// named `name`, [`StatefulAccountError::LastKey`] when it is the only
    /// key, then the rules on the set of [`Self::new`]
    /// ([`StatefulAccountError::MissingDefaultKey`] when `name` is
    /// [`DEFAULT_KEY_NAME`], [`StatefulAccountError::MissingRescueKey`] when
    /// it is [`RESCUE_KEY_NAME`]).
    pub fn remove_key(mut self, name: &str) -> Result<Self, StatefulAccountError> {
        KeyName::validate(name)?;
        let Some(index) = self.keys.iter().position(|(n, _)| n == name) else {
            return Err(StatefulAccountError::UnknownKeyName {
                name: name.to_string(),
                known: self.keys.iter().map(|(n, _)| n.to_string()).collect(),
            });
        };
        if self.keys.len() == 1 {
            return Err(StatefulAccountError::LastKey);
        }
        self.keys.remove(index);
        self.validate_set()?;
        Ok(self)
    }
}

/// The name and key of a stored entry: `Pair <name> <key bytes>` without
/// annotations, whose key decodes. The name and the key, checked when the
/// keyring was written, are not checked again.
///
/// Stricter than L1's reader of stored keyrings, which also accepts
/// annotations on the `Pair` and keys in Readable form (b58check strings):
/// the storage never holds them, as L1's `Init_account` accepts only this
/// form and the changes of a keyring write it.
fn stored_entry(item: &Micheline) -> Option<(KeyName, PublicKey)> {
    let Micheline::App(
        Prim::Pair,
        [Micheline::String(name), Micheline::Bytes(key)],
        annots,
    ) = item
    else {
        return None;
    };
    if !annots.is_empty() {
        return None;
    }
    let key = PublicKey::nom_read_exact(key).ok()?;
    Some((KeyName::new_unchecked(name.clone()), key))
}

impl NomReader<'_> for Keyring {
    /// Reads a stored keyring by its format: a sequence of
    /// `Pair <name> <key bytes>` without annotations, in any binary form of a
    /// primitive application. The rules on the set, checked when the keyring
    /// was written, are not checked again.
    ///
    /// Only for keyrings the kernel wrote, not for user input: the initial
    /// storage of an `Init_account` is checked by its own decoder.
    fn nom_read(input: &[u8]) -> NomResult<'_, Self> {
        let fail =
            || nom::Err::Error(DecodeError::from_error_kind(input, ErrorKind::Fail));
        let arena = Arena::new();
        // The default gas pays the decoding of far more than `MAX_KEYS` keys.
        let (storage, read) =
            Micheline::decode_raw_prefix(&arena, input, &mut Gas::default())
                .ok()
                .and_then(Result::ok)
                .ok_or_else(fail)?;
        let Micheline::Seq(items) = storage else {
            return Err(fail());
        };
        let keys = items
            .iter()
            .map(stored_entry)
            .collect::<Option<Vec<_>>>()
            .ok_or_else(fail)?;
        Ok((&input[read..], Keyring { keys }))
    }
}

impl Keyring {
    /// The keyring as L1 stores it: the canonical binary Micheline of
    /// `{ Pair "<name>" 0x<key> ; ... }`, its encoding charged to `gas` first.
    /// Micheline and not RLP, the kernel's usual encoding, because the bytes
    /// paid for the keyring are counted on these bytes, as on L1.
    pub fn encode(&self, gas: &mut Gas) -> Result<Result<Vec<u8>, BinError>, OutOfGas> {
        let args = self
            .keys
            .iter()
            .map(|(name, key)| {
                Ok([
                    Micheline::String(name.as_str().to_string()),
                    Micheline::Bytes(key.to_bytes()?),
                ])
            })
            .collect::<Result<Vec<_>, BinError>>();
        let args = match args {
            Ok(args) => args,
            Err(e) => return Ok(Err(e)),
        };
        let items: Vec<Micheline> = args
            .iter()
            .map(|args| Micheline::App(Prim::Pair, args, NO_ANNS))
            .collect();
        Micheline::Seq(&items).encode(gas)
    }
}

impl BinWriter for Keyring {
    /// Writes [`Keyring::encode`].
    fn bin_write(&self, output: &mut Vec<u8>) -> BinResult {
        // The default gas pays the encoding of far more than `MAX_KEYS` keys.
        let bytes = self
            .encode(&mut Gas::default())
            .map_err(|_| BinError::custom("out of gas".to_string()))??;
        output.extend_from_slice(&bytes);
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use tezos_tezlink::key_name::{InvalidKeyNameReason, MAX_KEY_NAME_BYTES};

    fn key1() -> PublicKey {
        PublicKey::from_b58check("edpkuBknW28nW72KG6RoHtYW7p12T6GKc7nAbwYX5m8Wd9sDVC9yav")
            .unwrap()
    }

    fn key2() -> PublicKey {
        PublicKey::from_b58check("edpktzNbDAUjUk697W7gYg2CRuBQjyPxbEg8dLccYYwKSKvkPvjtV9")
            .unwrap()
    }

    fn key3() -> PublicKey {
        PublicKey::from_b58check(
            "sppk7bn9MKAWDUFwqowcxA1zJgp12yn2kEnMQJP3WmqSZ4W8WQhLqJN",
        )
        .unwrap()
    }

    #[cfg(feature = "bls")]
    fn bls_key() -> PublicKey {
        PublicKey::from_b58check(
            "BLpk1yoPpFtFF3jGUSn2GrGzgHVcj1cm5o6HTMwiqSjiTNFSJskXFady9nrdhoZzrG6ybXiTSK5G",
        )
        .unwrap()
    }

    fn rescue() -> PublicKey {
        PublicKey::from_b58check("SLpk1s8JAG7bvj8qEETpaRk9VnZ4n7F3U6dht9rLaJE73TSUeVbunb")
            .unwrap()
    }

    fn named(name: &str, key: PublicKey) -> (String, PublicKey) {
        (name.to_string(), key)
    }

    /// The names and keys of `keyring`, in their order.
    fn entries(keyring: &Keyring) -> Vec<(&str, &PublicKey)> {
        keyring.keys().map(|(n, k)| (n.as_str(), k)).collect()
    }

    /// `{default: key1, rescue_key: rescue}`, the smallest keyring.
    fn base() -> Keyring {
        Keyring::new(vec![
            named(DEFAULT_KEY_NAME, key1()),
            named(RESCUE_KEY_NAME, rescue()),
        ])
        .unwrap()
    }

    /// `%add_key` of `key` to `keyring`, without a proof.
    fn add(
        keyring: Keyring,
        name: &str,
        key: PublicKey,
    ) -> Result<Keyring, StatefulAccountError> {
        keyring.add_key(name, key, Ok)
    }

    /// The keyring of `entries`, without its rules: for the checks that a
    /// keyring following them never reaches.
    fn unchecked(entries: &[(&str, PublicKey)]) -> Keyring {
        Keyring {
            keys: entries
                .iter()
                .map(|(n, k)| (KeyName::new_unchecked(n.to_string()), k.clone()))
                .collect(),
        }
    }

    /// A keyring of `default`, `rescue_key` and `n - 2` other keys.
    fn keys_of_len(n: usize) -> Vec<(String, PublicKey)> {
        let mut keys = vec![
            named(DEFAULT_KEY_NAME, key1()),
            named(RESCUE_KEY_NAME, rescue()),
        ];
        for i in 2..n {
            keys.push(named(&format!("k{i}"), key2()));
        }
        keys
    }

    #[test]
    fn a_keyring_keeps_its_keys_in_order() {
        let keyring = Keyring::new(vec![
            named("k2", key3()),
            named("default", key1()),
            named("rescue_key", rescue()),
        ])
        .unwrap();
        assert_eq!(
            entries(&keyring),
            vec![
                ("k2", &key3()),
                ("default", &key1()),
                ("rescue_key", &rescue())
            ]
        );
        assert_eq!(keyring.find("k2"), Some(&key3()));
        assert_eq!(keyring.find("default"), Some(&key1()));
        assert_eq!(keyring.find("rescue_key"), Some(&rescue()));
        assert_eq!(keyring.find("k3"), None);
        assert_eq!(keyring.default_key(), Some(&key1()));
    }

    #[test]
    fn a_keyring_has_two_to_ten_keys() {
        assert_eq!(
            Keyring::new(vec![]),
            Err(StatefulAccountError::EmptyKeyList)
        );
        assert_eq!(Keyring::new(keys_of_len(2)).unwrap().keys().len(), 2);
        assert_eq!(
            Keyring::new(keys_of_len(MAX_KEYS)).unwrap().keys().len(),
            MAX_KEYS
        );
        assert_eq!(
            Keyring::new(keys_of_len(MAX_KEYS + 1)),
            Err(StatefulAccountError::TooManyKeys)
        );
    }

    #[test]
    fn a_keyring_has_valid_names() {
        let long = "x".repeat(MAX_KEY_NAME_BYTES + 1);
        for (bad, reason) in [
            ("", InvalidKeyNameReason::Empty),
            ("a.b", InvalidKeyNameReason::ForbiddenCharacter),
            ("a:b", InvalidKeyNameReason::ForbiddenCharacter),
            ("é", InvalidKeyNameReason::ForbiddenCharacter),
            (
                long.as_str(),
                InvalidKeyNameReason::TooLong(MAX_KEY_NAME_BYTES + 1),
            ),
        ] {
            let mut keys = keys_of_len(2);
            keys.push(named(bad, key2()));
            assert_eq!(
                Keyring::new(keys),
                Err(StatefulAccountError::InvalidKeyName {
                    name: bad.into(),
                    reason,
                })
            );
        }
    }

    #[test]
    fn a_keyring_has_distinct_names() {
        let mut keys = keys_of_len(2);
        keys.push(named("default", key2()));
        assert_eq!(
            Keyring::new(keys),
            Err(StatefulAccountError::DuplicateKeyName("default".into()))
        );
        // As L1: the first name which comes again.
        let mut keys = keys_of_len(2);
        keys.extend([
            named("a", key2()),
            named("b", key2()),
            named("b", key2()),
            named("a", key2()),
        ]);
        assert_eq!(
            Keyring::new(keys),
            Err(StatefulAccountError::DuplicateKeyName("a".into()))
        );
    }

    #[test]
    fn a_keyring_has_a_default_key() {
        assert_eq!(
            Keyring::new(vec![named("k1", key1()), named("rescue_key", rescue())]),
            Err(StatefulAccountError::MissingDefaultKey)
        );
    }

    #[test]
    fn a_keyring_has_a_rescue_key() {
        assert_eq!(
            Keyring::new(vec![named("default", key1())]),
            Err(StatefulAccountError::MissingRescueKey)
        );
        assert_eq!(
            Keyring::new(vec![named("default", key1()), named("k2", rescue())]),
            Err(StatefulAccountError::MissingRescueKey)
        );
    }

    #[test]
    fn a_keyring_has_an_slh_dsa_rescue_key() {
        for key in [key1(), key2(), key3()] {
            assert_eq!(
                Keyring::new(vec![named("default", key1()), named("rescue_key", key)]),
                Err(StatefulAccountError::RescueKeyNotSlhDsa)
            );
        }
        // Other keys may be SLH-DSA keys.
        let mut keys = keys_of_len(2);
        keys.push(named("k2", rescue()));
        assert!(Keyring::new(keys).is_ok());
    }

    #[cfg(feature = "bls")]
    #[test]
    fn a_keyring_has_bls_keys_with_the_bls_feature() {
        let mut keys = keys_of_len(2);
        keys.push(named("k2", bls_key()));
        let keyring = Keyring::new(keys).unwrap();
        assert_eq!(keyring.find("k2"), Some(&bls_key()));
    }

    #[test]
    fn add_key_puts_the_key_first() {
        let keyring = add(base(), "k2", key2()).unwrap();
        assert_eq!(
            entries(&keyring),
            vec![
                ("k2", &key2()),
                ("default", &key1()),
                ("rescue_key", &rescue())
            ]
        );
        let keyring = add(keyring, "k3", key3()).unwrap();
        assert_eq!(
            entries(&keyring),
            vec![
                ("k3", &key3()),
                ("k2", &key2()),
                ("default", &key1()),
                ("rescue_key", &rescue())
            ]
        );
    }

    #[test]
    fn add_key_keeps_the_rules_of_keyrings() {
        let full = Keyring::new(keys_of_len(MAX_KEYS)).unwrap();
        assert_eq!(
            add(full, "k10", key2()),
            Err(StatefulAccountError::TooManyKeys)
        );
        for (name, key, error) in [
            (
                "a.b",
                key2(),
                StatefulAccountError::InvalidKeyName {
                    name: "a.b".into(),
                    reason: InvalidKeyNameReason::ForbiddenCharacter,
                },
            ),
            (
                "default",
                key2(),
                StatefulAccountError::DuplicateKeyName("default".into()),
            ),
            (
                "rescue_key",
                key2(),
                StatefulAccountError::DuplicateKeyName("rescue_key".into()),
            ),
        ] {
            assert_eq!(add(base(), name, key), Err(error));
        }
    }

    #[cfg(feature = "bls")]
    #[test]
    fn add_key_adds_bls_keys_with_the_bls_feature() {
        let keyring = add(base(), "k2", bls_key()).unwrap();
        assert_eq!(keyring.find("k2"), Some(&bls_key()));
    }

    // As L1's `%add_key`: the number of keys, the name, then the set.
    #[test]
    fn add_key_checks_in_the_order_of_l1() {
        let full = Keyring::new(keys_of_len(MAX_KEYS)).unwrap();
        assert_eq!(
            add(full, "a.b", key2()),
            Err(StatefulAccountError::TooManyKeys)
        );
        assert_eq!(
            add(base(), "default", key2()),
            Err(StatefulAccountError::DuplicateKeyName("default".into()))
        );
    }

    #[test]
    fn mutations_revalidate_stored_keys() {
        let keys = unchecked(&[
            ("default", key1()),
            ("rescue_key", key2()),
            ("extra", key3()),
        ]);
        assert_eq!(
            add(keys.clone(), "another", key1()),
            Err(StatefulAccountError::RescueKeyNotSlhDsa)
        );
        assert_eq!(
            keys.remove_key("extra"),
            Err(StatefulAccountError::RescueKeyNotSlhDsa)
        );
    }

    #[test]
    fn remove_key_removes_the_key_named() {
        let keyring = add(base(), "k2", key2()).unwrap();
        let keyring = add(keyring, "k3", key3()).unwrap();
        let keyring = keyring.remove_key("k2").unwrap();
        assert_eq!(
            entries(&keyring),
            vec![
                ("k3", &key3()),
                ("default", &key1()),
                ("rescue_key", &rescue())
            ]
        );
        let keyring = keyring.remove_key("k3").unwrap();
        assert_eq!(keyring, base());
    }

    #[test]
    fn remove_key_keeps_the_rules_of_keyrings() {
        for (name, error) in [
            (
                "a.b",
                StatefulAccountError::InvalidKeyName {
                    name: "a.b".into(),
                    reason: InvalidKeyNameReason::ForbiddenCharacter,
                },
            ),
            (
                "k3",
                StatefulAccountError::UnknownKeyName {
                    name: "k3".into(),
                    known: vec!["default".into(), "rescue_key".into()],
                },
            ),
            ("default", StatefulAccountError::MissingDefaultKey),
            ("rescue_key", StatefulAccountError::MissingRescueKey),
        ] {
            assert_eq!(base().remove_key(name), Err(error));
        }
    }

    // As L1: the name, its presence, the last key, then the set. A keyring
    // has two keys at least: only a stored one breaking the rules has one.
    #[test]
    fn remove_key_checks_in_the_order_of_l1() {
        let one = unchecked(&[("rescue_key", rescue())]);
        assert_eq!(
            one.clone().remove_key("k2"),
            Err(StatefulAccountError::UnknownKeyName {
                name: "k2".into(),
                known: vec!["rescue_key".into()],
            })
        );
        assert_eq!(
            one.remove_key("rescue_key"),
            Err(StatefulAccountError::LastKey)
        );
    }

    // The rules are checked in the order of L1's `%set_keys`, then the
    // rescue key.
    #[test]
    fn the_rules_are_checked_in_the_order_of_l1() {
        // The number of keys before their names.
        let mut keys = keys_of_len(MAX_KEYS + 1);
        keys.push(named("a.b", key2()));
        assert_eq!(Keyring::new(keys), Err(StatefulAccountError::TooManyKeys));
        // Every name before the duplicates.
        assert_eq!(
            Keyring::new(vec![
                named("a", key1()),
                named("a", key2()),
                named("b.c", key2())
            ]),
            Err(StatefulAccountError::InvalidKeyName {
                name: "b.c".into(),
                reason: InvalidKeyNameReason::ForbiddenCharacter,
            })
        );
        // The duplicates before the default key.
        assert_eq!(
            Keyring::new(vec![named("a", key1()), named("a", key2())]),
            Err(StatefulAccountError::DuplicateKeyName("a".into()))
        );
        // The default key before the rescue key, and before its scheme.
        for keys in [
            vec![named("a", key1())],
            vec![named("a", key1()), named("rescue_key", key2())],
        ] {
            assert_eq!(
                Keyring::new(keys),
                Err(StatefulAccountError::MissingDefaultKey)
            );
        }
    }

    // Micheline binary tags.
    const MICHELINE_STRING: u8 = 0x01;
    const MICHELINE_SEQ: u8 = 0x02;
    const MICHELINE_PRIM_2_ARGS: u8 = 0x07;
    const MICHELINE_PRIM_2_ARGS_ANNOTS: u8 = 0x08;
    const MICHELINE_PRIM_GENERIC: u8 = 0x09;
    const MICHELINE_BYTES: u8 = 0x0a;
    const D_PAIR: u8 = 0x07;

    /// A stored keyring, read by its format.
    fn decode(bytes: &[u8]) -> Option<Keyring> {
        Keyring::nom_read_exact(bytes).ok()
    }

    /// The canonical storage of `entries`, written byte by byte, without the
    /// rules of keyrings.
    fn raw_storage(entries: &[(&str, &PublicKey)]) -> Vec<u8> {
        let mut items = vec![];
        for (name, key) in entries {
            let key = key.to_bytes().unwrap();
            items.extend_from_slice(&[MICHELINE_PRIM_2_ARGS, D_PAIR, MICHELINE_STRING]);
            items.extend_from_slice(&(name.len() as u32).to_be_bytes());
            items.extend_from_slice(name.as_bytes());
            items.push(MICHELINE_BYTES);
            items.extend_from_slice(&(key.len() as u32).to_be_bytes());
            items.extend_from_slice(&key);
        }
        let mut bytes = vec![MICHELINE_SEQ];
        bytes.extend_from_slice(&(items.len() as u32).to_be_bytes());
        bytes.extend_from_slice(&items);
        bytes
    }

    #[test]
    fn a_keyring_is_stored_as_the_micheline_of_l1() {
        let keyring = Keyring::new(vec![
            named("k2", key3()),
            named("default", key1()),
            named("rescue_key", rescue()),
        ])
        .unwrap();
        let expected = raw_storage(&[
            ("k2", &key3()),
            ("default", &key1()),
            ("rescue_key", &rescue()),
        ]);
        assert_eq!(keyring.to_bytes().unwrap(), expected);
        assert_eq!(decode(&expected), Some(keyring));
    }

    // As L1: a `Pair` in any binary form of a primitive application (with two
    // arguments, with empty annotations, or generic) is read as the same
    // value; annotations are refused.
    #[test]
    fn a_stored_keyring_is_read_in_any_binary_form() {
        // One entry, to write its binary forms by hand.
        let keyring = unchecked(&[("default", key1())]);
        let canonical = keyring.to_bytes().unwrap();
        let key = key1().to_bytes().unwrap();
        let mut args = vec![MICHELINE_STRING, 0, 0, 0, 7];
        args.extend_from_slice(b"default");
        args.push(MICHELINE_BYTES);
        args.extend_from_slice(&(key.len() as u32).to_be_bytes());
        args.extend_from_slice(&key);
        let seq = |entry: Vec<u8>| {
            let mut bytes = vec![MICHELINE_SEQ];
            bytes.extend_from_slice(&(entry.len() as u32).to_be_bytes());
            bytes.extend_from_slice(&entry);
            bytes
        };
        let with_annots = |annots: &[u8]| {
            let mut entry = vec![MICHELINE_PRIM_2_ARGS_ANNOTS, D_PAIR];
            entry.extend_from_slice(&args);
            entry.extend_from_slice(&(annots.len() as u32).to_be_bytes());
            entry.extend_from_slice(annots);
            seq(entry)
        };
        let generic = |annots: &[u8]| {
            let mut entry = vec![MICHELINE_PRIM_GENERIC, D_PAIR];
            entry.extend_from_slice(&(args.len() as u32).to_be_bytes());
            entry.extend_from_slice(&args);
            entry.extend_from_slice(&(annots.len() as u32).to_be_bytes());
            entry.extend_from_slice(annots);
            seq(entry)
        };
        for bytes in [with_annots(b""), generic(b"")] {
            assert_ne!(bytes, canonical);
            let read = decode(&bytes).unwrap();
            assert_eq!(read, keyring);
            assert_eq!(read.to_bytes().unwrap(), canonical);
        }
        assert_eq!(decode(&with_annots(b"%a")), None);
        assert_eq!(decode(&generic(b"%a")), None);
    }

    // The names and the rules on the set, checked when the keyring was
    // written, are not checked again; the format of each entry is.
    #[test]
    fn a_stored_keyring_is_read_by_its_format() {
        for stored in [
            vec![("k1", &key1())],
            vec![("default", &key1()), ("default", &key2())],
            vec![("default", &key1()), ("a.b", &key2())],
        ] {
            let keyring = decode(&raw_storage(&stored)).unwrap();
            assert_eq!(entries(&keyring), stored);
        }
        assert_eq!(decode(&[MICHELINE_STRING, 0, 0, 0, 0]), None);
    }
}
