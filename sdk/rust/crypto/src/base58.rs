// Copyright (c) SimpleStaking, Viable Systems and Tezedge Contributors
// SPDX-FileCopyrightText: 2023 TriliTech <contact@trili.tech>
// SPDX-License-Identifier: MIT

use cryptoxide::hashing::sha256;
use std::num::NonZeroUsize;
use thiserror::Error;

// When updating this constant, keep in mind b58check decoding is O(n²) (n being the input size).
// This constant should remain within the same order of magnitude.
pub const B58CHECK_ENCODED_MAX_SIZE: usize = 150;

/// Possible errors for base58checked
#[derive(Debug, Error, PartialEq, Eq)]
pub enum FromBase58CheckError {
    /// Base58 error.
    #[error("invalid base58")]
    InvalidBase58,
    /// The input had invalid checksum.
    #[error("invalid checksum")]
    InvalidChecksum,
    /// The input is missing checksum.
    #[error("missing checksum")]
    MissingChecksum,
    /// The input is too long
    #[error("input is {actual} long but cannot exceed {B58CHECK_ENCODED_MAX_SIZE}")]
    InputTooLong { actual: usize },
    #[error("mismatched data length: expected {expected}, actual {actual}")]
    MismatchedLength { expected: usize, actual: usize },
    /// A multipart input does not have the number of parts of its value.
    #[error("mismatched number of parts: expected {expected}, actual {actual}")]
    MismatchedPartCount { expected: usize, actual: usize },
    /// Prefix does not match expected.
    #[error("incorrect base58 prefix for hash type")]
    IncorrectBase58Prefix,
}

/// Create double hash of given binary data
fn double_sha256(data: &[u8]) -> [u8; 32] {
    let digest = sha256(data);
    sha256(digest.as_ref())
}

/// A trait for converting a value to base58 encoded string.
pub trait ToBase58Check {
    /// Converts a value of `self` to a base58 value, returning the owned string.
    fn to_base58check(&self) -> String;
}

/// A trait for converting base58check encoded values.
pub trait FromBase58Check {
    /// Size of the checksum used by implementation.
    const CHECKSUM_BYTE_SIZE: usize = 4;

    /// Convert a value of `self`, interpreted as base58check encoded data, into the tuple with version and payload as bytes vector.
    #[allow(clippy::wrong_self_convention)]
    fn from_base58check(&self) -> Result<Vec<u8>, FromBase58CheckError>;
}

impl ToBase58Check for [u8] {
    fn to_base58check(&self) -> String {
        // 4 bytes checksum
        let mut payload = Vec::with_capacity(self.len() + 4);
        payload.extend(self);
        let checksum = double_sha256(self);
        payload.extend(&checksum[..4]);

        bs58::encode(payload).into_string()
    }
}

impl FromBase58Check for str {
    fn from_base58check(&self) -> Result<Vec<u8>, FromBase58CheckError> {
        if self.len() > B58CHECK_ENCODED_MAX_SIZE {
            return Err(FromBase58CheckError::InputTooLong { actual: self.len() });
        }
        decode_checked(self)
    }
}

/// The bytes of the base58check string `s`, of any length.
fn decode_checked(s: &str) -> Result<Vec<u8>, FromBase58CheckError> {
    const CHECKSUM_BYTE_SIZE: usize = <str as FromBase58Check>::CHECKSUM_BYTE_SIZE;
    match bs58::decode(s).into_vec() {
        Ok(mut payload) => {
            if payload.len() >= CHECKSUM_BYTE_SIZE {
                let data_len = payload.len() - CHECKSUM_BYTE_SIZE;
                let data = &payload[..data_len];
                let checksum_provided = &payload[data_len..];

                let checksum_expected = double_sha256(data);
                let checksum_expected = &checksum_expected[..4];

                if checksum_expected == checksum_provided {
                    payload.truncate(data_len);
                    Ok(payload)
                } else {
                    Err(FromBase58CheckError::InvalidChecksum)
                }
            } else {
                Err(FromBase58CheckError::MissingChecksum)
            }
        }
        Err(_) => Err(FromBase58CheckError::InvalidBase58),
    }
}

/// The separator of the parts of a multipart base58check string.
const MULTIPART_SEPARATOR: char = '.';

/// The sizes of the chunks of `raw_len` bytes and their checksum.
fn chunk_sizes(raw_len: usize, chunk_length: NonZeroUsize) -> impl Iterator<Item = usize> {
    let total = raw_len + 4;
    (0..total)
        .step_by(chunk_length.get())
        .map(move |offset| chunk_length.get().min(total - offset))
}

/// The multipart base58check string of `raw`, as Octez encodes values too
/// long for one string (e.g. post-quantum signatures): the checksum of `raw`
/// is appended to it, the result is split in chunks of `chunk_length` bytes,
/// and the base58check strings of the chunks are joined with `.`.
pub fn to_multipart_base58check(raw: &[u8], chunk_length: NonZeroUsize) -> String {
    let mut full = Vec::with_capacity(raw.len() + 4);
    full.extend(raw);
    full.extend(&double_sha256(raw)[..4]);
    full.chunks(chunk_length.get())
        .map(|chunk| chunk.to_base58check())
        .collect::<Vec<_>>()
        .join(&MULTIPART_SEPARATOR.to_string())
}

/// The `raw_len` bytes of the multipart base58check string `data` (see
/// [`to_multipart_base58check`]), which start with `prefix`.
///
/// The number of parts, then the prefix, are checked before the other
/// parts are decoded, and each part is bounded by the size of its chunk.
pub fn from_multipart_base58check(
    data: &str,
    prefix: &[u8],
    raw_len: usize,
    chunk_length: NonZeroUsize,
) -> Result<Vec<u8>, FromBase58CheckError> {
    let sizes: Vec<usize> = chunk_sizes(raw_len, chunk_length).collect();
    let parts = data.split(MULTIPART_SEPARATOR).count();
    if parts != sizes.len() {
        return Err(FromBase58CheckError::MismatchedPartCount {
            expected: sizes.len(),
            actual: parts,
        });
    }
    // The longest base58check string of `size` bytes: all chunks but the
    // last have the same size.
    let max_len = |size: usize| vec![0xff; size].to_base58check().len();
    let chunk_max_len = max_len(chunk_length.get());
    let mut full = Vec::with_capacity(raw_len + 4);
    for (part, size) in data.split(MULTIPART_SEPARATOR).zip(sizes) {
        let max_len = if size == chunk_length.get() {
            chunk_max_len
        } else {
            max_len(size)
        };
        if part.len() > max_len {
            return Err(FromBase58CheckError::InputTooLong { actual: part.len() });
        }
        let chunk = decode_checked(part)?;
        if chunk.len() != size {
            return Err(FromBase58CheckError::MismatchedLength {
                expected: size,
                actual: chunk.len(),
            });
        }
        if full.is_empty() && !chunk.starts_with(prefix) {
            return Err(FromBase58CheckError::IncorrectBase58Prefix);
        }
        full.extend(chunk);
    }
    let raw_end = full.len() - 4;
    if double_sha256(&full[..raw_end])[..4] != full[raw_end..] {
        return Err(FromBase58CheckError::InvalidChecksum);
    }
    full.truncate(raw_end);
    Ok(full)
}

#[cfg(test)]
mod tests {
    use super::*;

    // The checksum of the whole value binds its parts together.
    #[test]
    fn multipart_roundtrip() {
        let raw: Vec<u8> = (0..2100u32).map(|i| i as u8).collect();
        let chunk = NonZeroUsize::new(1024).unwrap();
        let text = to_multipart_base58check(&raw, chunk);
        // 2104 bytes with the checksum: three parts.
        assert_eq!(text.split('.').count(), 3);
        assert_eq!(
            from_multipart_base58check(&text, &raw[..2], raw.len(), chunk),
            Ok(raw.clone())
        );
        let mut changed = raw.clone();
        changed[100] ^= 1;
        let other = to_multipart_base58check(&changed, chunk);
        let parts: Vec<&str> = text.split('.').collect();
        let other_parts: Vec<&str> = other.split('.').collect();
        // The first part of another value, with the checksum of `raw`.
        let mixed = [other_parts[0], parts[1], parts[2]].join(".");
        assert_eq!(
            from_multipart_base58check(&mixed, &raw[..2], raw.len(), chunk),
            Err(FromBase58CheckError::InvalidChecksum)
        );
        assert_eq!(
            from_multipart_base58check(&text, &[1, 2], raw.len(), chunk),
            Err(FromBase58CheckError::IncorrectBase58Prefix)
        );
        let missing = parts[..2].join(".");
        assert_eq!(
            from_multipart_base58check(&missing, &raw[..2], raw.len(), chunk),
            Err(FromBase58CheckError::MismatchedPartCount {
                expected: 3,
                actual: 2
            })
        );
    }

    #[test]
    fn test_encode() -> Result<(), anyhow::Error> {
        let decoded = hex::decode("8eceda2f")?.to_base58check();
        let expected = "QtRAcc9FSRg";
        assert_eq!(expected, &decoded);

        Ok(())
    }

    #[test]
    fn test_decode() -> Result<(), anyhow::Error> {
        let decoded = "QtRAcc9FSRg".from_base58check()?;
        let expected = hex::decode("8eceda2f")?;
        assert_eq!(expected, decoded);

        Ok(())
    }

    #[test]
    fn test_decode_max_size_roundtrip() -> Result<(), anyhow::Error> {
        // BLS signature-shaped value: 4-byte prefix + 96-byte payload, the
        // largest supported decoded content.
        let data = [42u8; 100];
        let decoded = data.to_base58check().from_base58check()?;
        assert_eq!(data.to_vec(), decoded);

        Ok(())
    }

    #[test]
    fn test_decode_too_long() {
        // Each leading '1' decodes to one zero byte, so this input decodes
        // to one byte more than the buffer can hold.
        let input = "1".repeat(B58CHECK_ENCODED_MAX_SIZE + 1);
        assert!(matches!(
            input.from_base58check(),
            Err(FromBase58CheckError::InputTooLong { .. })
        ));
    }
}
