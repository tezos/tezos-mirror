// SPDX-FileCopyrightText: 2026 Trilitech <contact@trili.tech>
// SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>
//
// SPDX-License-Identifier: MIT

//! Stateful accounts of the Michelson runtime, as on Tezos L1.
//!
//! A stateful account is an implicit account whose manager operations are
//! authorized by a *keyring* of named keys instead of its manager key.
//!
//! The keyring holds keys of the schemes whose operation signatures the
//! Michelson runtime verifies: a new variant of [`PublicKey`] must be
//! accepted or refused explicitly here. BLS keys are accepted only with the
//! `bls` feature.

use std::collections::VecDeque;

use tezos_crypto_rs::public_key::PublicKey;
use tezos_tezlink::key_name::{KeyName, DEFAULT_KEY_NAME};
use tezos_tezlink::operation_result::StatefulAccountError;

/// The maximal number of keys of a keyring.
pub const MAX_KEYS: usize = 10;

/// A keyring: 1 to [`MAX_KEYS`] keys with distinct [`KeyName`]s, one of
/// them [`DEFAULT_KEY_NAME`], and no BLS key without the `bls` feature.
///
/// [`Keyring::new`] and the changes of a keyring check these rules.
/// They are enforced whenever a keyring checks its inputs
/// (`%set_keys`, `%add_key`, `%remove_key`, the initial
/// storage of an `Init_account`).
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Keyring {
    // A deque: L1 adds keys first, which `push_front` does without moving
    // the other keys.
    keys: VecDeque<(KeyName, PublicKey)>,
}

/// Fails with [`StatefulAccountError::UnsupportedKeyScheme`] when `key` is a
/// BLS key and the `bls` feature is off.
#[cfg_attr(feature = "bls", allow(unused_variables))]
fn check_scheme(name: &KeyName, key: &PublicKey) -> Result<(), StatefulAccountError> {
    match key {
        PublicKey::Ed25519(_) | PublicKey::Secp256k1(_) | PublicKey::P256(_) => Ok(()),
        #[cfg(feature = "bls")]
        PublicKey::Bls(_) => Ok(()),
        #[cfg(not(feature = "bls"))]
        PublicKey::Bls(_) => {
            Err(StatefulAccountError::UnsupportedKeyScheme(name.to_string()))
        }
    }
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
    /// 6. [`StatefulAccountError::UnsupportedKeyScheme`], for the first BLS key
    ///    when the `bls` feature is off (a rule of the Michelson runtime, not
    ///    of L1)
    pub fn new(keys: Vec<(String, PublicKey)>) -> Result<Self, StatefulAccountError> {
        if keys.is_empty() {
            return Err(StatefulAccountError::EmptyKeyList);
        }
        if keys.len() > MAX_KEYS {
            return Err(StatefulAccountError::TooManyKeys);
        }
        // Like in L1 we check the name correctness before the checks on the keyring
        let keys = keys
            .into_iter()
            .map(|(name, key)| Ok((KeyName::try_from(name)?, key)))
            .collect::<Result<Vec<_>, StatefulAccountError>>()?;
        Self::of_named_keys(keys)
    }

    /// The keyring of `keys`, whose number and name formats the caller has
    /// already checked: checks the rules on the set of [`Self::new`].
    fn of_named_keys(
        keys: Vec<(KeyName, PublicKey)>,
    ) -> Result<Self, StatefulAccountError> {
        for (i, (name, _)) in keys.iter().enumerate() {
            if keys[i + 1..].iter().any(|(other, _)| other == name) {
                return Err(StatefulAccountError::DuplicateKeyName(name.to_string()));
            }
        }
        if !keys.iter().any(|(name, _)| name == DEFAULT_KEY_NAME) {
            return Err(StatefulAccountError::MissingDefaultKey);
        }
        for (name, key) in &keys {
            check_scheme(name, key)?;
        }
        Ok(Self {
            keys: VecDeque::from(keys),
        })
    }

    /// Returns the keyring `{default: key}`.
    ///
    /// Fails with [`StatefulAccountError::UnsupportedKeyScheme`] when `key`
    /// is a BLS key and the `bls` feature is off.
    pub fn of_default_key(key: PublicKey) -> Result<Self, StatefulAccountError> {
        Self::new(vec![(DEFAULT_KEY_NAME.to_string(), key)])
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

    /// `%add_key`: adds `key`, named `name`, first, as L1. The other keys
    /// are not moved, and the keyring reallocates only when out of room.
    ///
    /// # Errors
    ///
    /// In the order of L1: [`StatefulAccountError::TooManyKeys`] when the
    /// keyring is full, [`StatefulAccountError::InvalidKeyName`], then the
    /// rules on the set of [`Self::new`]
    /// ([`StatefulAccountError::DuplicateKeyName`] when the keyring has a key
    /// named `name`, [`StatefulAccountError::UnsupportedKeyScheme`]). The
    /// keyring is unchanged on error.
    pub fn add_key(
        &mut self,
        name: &str,
        key: PublicKey,
    ) -> Result<(), StatefulAccountError> {
        if self.keys.len() >= MAX_KEYS {
            return Err(StatefulAccountError::TooManyKeys);
        }
        let name = KeyName::try_from(name)?;
        // The other keys already follow the rules on the set.
        if self.find(name.as_str()).is_some() {
            return Err(StatefulAccountError::DuplicateKeyName(name.to_string()));
        }
        check_scheme(&name, &key)?;
        self.keys.push_front((name, key));
        Ok(())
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
    /// [`DEFAULT_KEY_NAME`]). The keyring is unchanged on error.
    pub fn remove_key(&mut self, name: &str) -> Result<(), StatefulAccountError> {
        let name = KeyName::try_from(name)?;
        let Some(index) = self.keys.iter().position(|(n, _)| *n == name) else {
            return Err(StatefulAccountError::UnknownKeyName {
                name: name.to_string(),
                known: self.keys.iter().map(|(n, _)| n.to_string()).collect(),
            });
        };
        if self.keys.len() == 1 {
            return Err(StatefulAccountError::LastKey);
        }
        if name == DEFAULT_KEY_NAME {
            return Err(StatefulAccountError::MissingDefaultKey);
        }
        self.keys.remove(index);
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

    fn bls_key() -> PublicKey {
        PublicKey::from_b58check(
            "BLpk1yoPpFtFF3jGUSn2GrGzgHVcj1cm5o6HTMwiqSjiTNFSJskXFady9nrdhoZzrG6ybXiTSK5G",
        )
        .unwrap()
    }

    fn named(name: &str, key: PublicKey) -> (String, PublicKey) {
        (name.to_string(), key)
    }

    /// The names and keys of `keyring`, in their order.
    fn entries(keyring: &Keyring) -> Vec<(&str, &PublicKey)> {
        keyring.keys().map(|(n, k)| (n.as_str(), k)).collect()
    }

    /// A keyring of `default` and `n - 1` other keys.
    fn keys_of_len(n: usize) -> Vec<(String, PublicKey)> {
        let mut keys = vec![named(DEFAULT_KEY_NAME, key1())];
        for i in 1..n {
            keys.push(named(&format!("k{i}"), key2()));
        }
        keys
    }

    #[test]
    fn a_keyring_keeps_its_keys_in_order() {
        let keyring =
            Keyring::new(vec![named("k2", key3()), named("default", key1())]).unwrap();
        assert_eq!(
            entries(&keyring),
            vec![("k2", &key3()), ("default", &key1())]
        );
        assert_eq!(keyring.find("k2"), Some(&key3()));
        assert_eq!(keyring.find("default"), Some(&key1()));
        assert_eq!(keyring.find("k3"), None);
        assert_eq!(keyring.default_key(), Some(&key1()));
    }

    #[test]
    fn of_default_key_is_the_keyring_of_its_key_named_default() {
        let keyring = Keyring::of_default_key(key3()).unwrap();
        assert_eq!(entries(&keyring), vec![("default", &key3())]);
        assert_eq!(
            keyring,
            Keyring::new(vec![named(DEFAULT_KEY_NAME, key3())]).unwrap()
        );
    }

    #[test]
    fn a_keyring_has_one_to_ten_keys() {
        assert_eq!(
            Keyring::new(vec![]),
            Err(StatefulAccountError::EmptyKeyList)
        );
        assert_eq!(Keyring::new(keys_of_len(1)).unwrap().keys().len(), 1);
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
            assert_eq!(
                Keyring::new(vec![named("default", key1()), named(bad, key2())]),
                Err(StatefulAccountError::InvalidKeyName {
                    name: bad.into(),
                    reason,
                })
            );
        }
    }

    #[test]
    fn a_keyring_has_distinct_names() {
        assert_eq!(
            Keyring::new(vec![named("default", key1()), named("default", key2())]),
            Err(StatefulAccountError::DuplicateKeyName("default".into()))
        );
        // As L1: the first name which comes again.
        assert_eq!(
            Keyring::new(vec![
                named("default", key1()),
                named("a", key2()),
                named("b", key2()),
                named("b", key2()),
                named("a", key2())
            ]),
            Err(StatefulAccountError::DuplicateKeyName("a".into()))
        );
    }

    #[test]
    fn a_keyring_has_a_default_key() {
        assert_eq!(
            Keyring::new(vec![named("k1", key1())]),
            Err(StatefulAccountError::MissingDefaultKey)
        );
    }

    #[test]
    fn a_keyring_has_bls_keys_only_with_the_bls_feature() {
        let keys = vec![named("default", key1()), named("k2", bls_key())];
        #[cfg(not(feature = "bls"))]
        {
            assert_eq!(
                Keyring::of_default_key(bls_key()),
                Err(StatefulAccountError::UnsupportedKeyScheme("default".into()))
            );
            assert_eq!(
                Keyring::new(keys),
                Err(StatefulAccountError::UnsupportedKeyScheme("k2".into()))
            );
        }
        #[cfg(feature = "bls")]
        {
            let keyring = Keyring::new(keys).unwrap();
            assert_eq!(
                entries(&keyring),
                vec![("default", &key1()), ("k2", &bls_key())]
            );
        }
    }

    #[test]
    fn add_key_puts_the_key_first() {
        let mut keyring = Keyring::of_default_key(key1()).unwrap();
        keyring.add_key("k2", key2()).unwrap();
        assert_eq!(
            entries(&keyring),
            vec![("k2", &key2()), ("default", &key1())]
        );
        keyring.add_key("k3", key3()).unwrap();
        assert_eq!(
            entries(&keyring),
            vec![("k3", &key3()), ("k2", &key2()), ("default", &key1())]
        );
    }

    #[test]
    fn add_key_keeps_the_rules_of_keyrings() {
        let mut full = Keyring::new(keys_of_len(MAX_KEYS)).unwrap();
        assert_eq!(
            full.add_key("k10", key2()),
            Err(StatefulAccountError::TooManyKeys)
        );
        assert_eq!(full, Keyring::new(keys_of_len(MAX_KEYS)).unwrap());
        let mut keyring = Keyring::of_default_key(key1()).unwrap();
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
        ] {
            assert_eq!(keyring.add_key(name, key), Err(error));
            assert_eq!(entries(&keyring), vec![("default", &key1())]);
        }
    }

    #[test]
    fn add_key_adds_bls_keys_only_with_the_bls_feature() {
        let mut keyring = Keyring::of_default_key(key1()).unwrap();
        #[cfg(not(feature = "bls"))]
        {
            assert_eq!(
                keyring.add_key("k2", bls_key()),
                Err(StatefulAccountError::UnsupportedKeyScheme("k2".into()))
            );
            assert_eq!(entries(&keyring), vec![("default", &key1())]);
        }
        #[cfg(feature = "bls")]
        {
            keyring.add_key("k2", bls_key()).unwrap();
            assert_eq!(
                entries(&keyring),
                vec![("k2", &bls_key()), ("default", &key1())]
            );
        }
    }

    // As L1's `%add_key`: the number of keys, the name, then the set.
    #[test]
    fn add_key_checks_in_the_order_of_l1() {
        let mut full = Keyring::new(keys_of_len(MAX_KEYS)).unwrap();
        assert_eq!(
            full.add_key("a.b", key2()),
            Err(StatefulAccountError::TooManyKeys)
        );
        let mut keyring = Keyring::of_default_key(key1()).unwrap();
        assert_eq!(
            keyring.add_key("default", bls_key()),
            Err(StatefulAccountError::DuplicateKeyName("default".into()))
        );
    }

    #[test]
    fn remove_key_removes_the_key_named() {
        let mut keyring = Keyring::of_default_key(key1()).unwrap();
        keyring.add_key("k2", key2()).unwrap();
        keyring.add_key("k3", key3()).unwrap();
        keyring.remove_key("k2").unwrap();
        assert_eq!(
            entries(&keyring),
            vec![("k3", &key3()), ("default", &key1())]
        );
        keyring.remove_key("k3").unwrap();
        assert_eq!(keyring, Keyring::of_default_key(key1()).unwrap());
    }

    #[test]
    fn remove_key_keeps_the_rules_of_keyrings() {
        let mut two = Keyring::of_default_key(key1()).unwrap();
        two.add_key("k2", key2()).unwrap();
        let before = two.clone();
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
                    known: vec!["k2".into(), "default".into()],
                },
            ),
            ("default", StatefulAccountError::MissingDefaultKey),
        ] {
            assert_eq!(two.remove_key(name), Err(error));
            assert_eq!(two, before);
        }
        let mut one = Keyring::of_default_key(key1()).unwrap();
        assert_eq!(
            one.remove_key("default"),
            Err(StatefulAccountError::LastKey)
        );
        assert_eq!(one, Keyring::of_default_key(key1()).unwrap());
    }

    // As L1: the name, its presence, the last key, then the set.
    #[test]
    fn remove_key_checks_in_the_order_of_l1() {
        let mut keyring = Keyring::of_default_key(key1()).unwrap();
        assert_eq!(
            keyring.remove_key("k2"),
            Err(StatefulAccountError::UnknownKeyName {
                name: "k2".into(),
                known: vec!["default".into()],
            })
        );
    }

    // The rules are checked in the order of L1's `%set_keys`.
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
        // The default key before the schemes.
        assert_eq!(
            Keyring::new(vec![named("a", bls_key())]),
            Err(StatefulAccountError::MissingDefaultKey)
        );
    }
}
