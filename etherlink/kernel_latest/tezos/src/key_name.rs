// SPDX-FileCopyrightText: 2026 Trilitech <contact@trili.tech>
// SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>
//
// SPDX-License-Identifier: MIT

//! The names of the keys of a keyring, with the rule of L1.

use thiserror::Error;

use crate::operation_result::StatefulAccountError;

/// The maximal length of a key name, in bytes.
pub const MAX_KEY_NAME_BYTES: usize = 31;

/// The name of the key which signs the plain signatures of the account.
pub const DEFAULT_KEY_NAME: &str = "default";

/// The name of the key which recovers the account if the network retires
/// the schemes of its other keys.
pub const RESCUE_KEY_NAME: &str = "rescue_key";

/// Why a string is not a key name. Its message is the reason that L1 gives.
#[derive(Error, Debug, Clone, PartialEq, Eq)]
pub enum InvalidKeyNameReason {
    #[error("empty")]
    Empty,
    #[error("longer than {} bytes (got {0})", MAX_KEY_NAME_BYTES)]
    TooLong(usize),
    #[error("contains characters outside the allowed set [a-zA-Z0-9_-]")]
    ForbiddenCharacter,
}

/// The name of a key of a keyring: 1 to [`MAX_KEY_NAME_BYTES`] bytes, all in
/// `[a-zA-Z0-9_-]`.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct KeyName(String);

impl KeyName {
    /// Checks a borrowed key name without allocating on success.
    pub fn validate(name: &str) -> Result<(), StatefulAccountError> {
        match invalid_reason(name) {
            None => Ok(()),
            Some(reason) => Err(StatefulAccountError::InvalidKeyName {
                name: name.to_string(),
                reason,
            }),
        }
    }

    /// Returns the name as a string.
    pub fn as_str(&self) -> &str {
        &self.0
    }

    /// Returns the key name `name`, without checking it. `name` must follow
    /// the rule of [`KeyName`].
    pub fn new_unchecked(name: String) -> Self {
        Self(name)
    }
}

/// Why `name` is not a key name, if it is not: it is empty, longer than
/// [`MAX_KEY_NAME_BYTES`] bytes, or has a character outside `[a-zA-Z0-9_-]`,
/// checked in this order, as L1.
fn invalid_reason(name: &str) -> Option<InvalidKeyNameReason> {
    if name.is_empty() {
        Some(InvalidKeyNameReason::Empty)
    } else if name.len() > MAX_KEY_NAME_BYTES {
        Some(InvalidKeyNameReason::TooLong(name.len()))
    } else if !name
        .bytes()
        .all(|c| c.is_ascii_alphanumeric() || c == b'_' || c == b'-')
    {
        Some(InvalidKeyNameReason::ForbiddenCharacter)
    } else {
        None
    }
}

impl TryFrom<String> for KeyName {
    type Error = StatefulAccountError;

    /// Fails with [`StatefulAccountError::InvalidKeyName`] when `name` breaks
    /// the rule of key names.
    fn try_from(name: String) -> Result<Self, Self::Error> {
        match invalid_reason(&name) {
            None => Ok(Self(name)),
            Some(reason) => Err(StatefulAccountError::InvalidKeyName { name, reason }),
        }
    }
}

impl TryFrom<&str> for KeyName {
    type Error = StatefulAccountError;

    /// Fails with [`StatefulAccountError::InvalidKeyName`] when `name` breaks
    /// the rule of key names.
    fn try_from(name: &str) -> Result<Self, Self::Error> {
        Self::validate(name)?;
        Ok(Self(name.to_string()))
    }
}

impl std::fmt::Display for KeyName {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(&self.0)
    }
}

impl PartialEq<str> for KeyName {
    fn eq(&self, other: &str) -> bool {
        self.0 == other
    }
}

impl PartialEq<&str> for KeyName {
    fn eq(&self, other: &&str) -> bool {
        self.0 == *other
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn key_name(name: &str) -> Result<KeyName, StatefulAccountError> {
        KeyName::try_from(name.to_string())
    }

    fn invalid(name: &str, reason: InvalidKeyNameReason) -> StatefulAccountError {
        StatefulAccountError::InvalidKeyName {
            name: name.to_string(),
            reason,
        }
    }

    #[test]
    fn key_names_follow_the_rule_of_l1() {
        for name in ["default", "a", "A-z_09", &"x".repeat(MAX_KEY_NAME_BYTES)] {
            assert_eq!(key_name(name).unwrap().as_str(), name);
        }
        let long = "x".repeat(MAX_KEY_NAME_BYTES + 1);
        for (name, reason) in [
            ("", InvalidKeyNameReason::Empty),
            (
                long.as_str(),
                InvalidKeyNameReason::TooLong(MAX_KEY_NAME_BYTES + 1),
            ),
            ("a.b", InvalidKeyNameReason::ForbiddenCharacter),
            ("a:b", InvalidKeyNameReason::ForbiddenCharacter),
            ("a b", InvalidKeyNameReason::ForbiddenCharacter),
            ("é", InvalidKeyNameReason::ForbiddenCharacter),
        ] {
            assert_eq!(key_name(name), Err(invalid(name, reason)));
        }
    }

    #[test]
    fn a_key_name_from_a_str_is_checked_as_from_a_string() {
        let long = "x".repeat(MAX_KEY_NAME_BYTES + 1);
        for name in ["default", "", "a.b", long.as_str()] {
            assert_eq!(KeyName::try_from(name), key_name(name));
        }
    }

    // As L1: the length is checked before the characters.
    #[test]
    fn the_length_is_checked_before_the_characters() {
        let long = ".".repeat(MAX_KEY_NAME_BYTES + 1);
        assert_eq!(
            key_name(&long),
            Err(invalid(
                &long,
                InvalidKeyNameReason::TooLong(MAX_KEY_NAME_BYTES + 1)
            ))
        );
    }

    // The reasons are the ones L1 gives.
    #[test]
    fn reasons_are_the_messages_of_l1() {
        assert_eq!(InvalidKeyNameReason::Empty.to_string(), "empty");
        assert_eq!(
            InvalidKeyNameReason::TooLong(32).to_string(),
            "longer than 31 bytes (got 32)"
        );
        assert_eq!(
            InvalidKeyNameReason::ForbiddenCharacter.to_string(),
            "contains characters outside the allowed set [a-zA-Z0-9_-]"
        );
    }
}
