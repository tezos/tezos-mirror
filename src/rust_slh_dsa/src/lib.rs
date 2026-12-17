// SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>
//
// SPDX-License-Identifier: MIT

//! OCaml bindings for the SLH-DSA (FIPS 205) signature schemes of the
//! RustCrypto `slh-dsa` crate, for its twelve parameter sets, and the basis of
//! the octez-rust-slh-dsa OCaml library.
//!
//! Public keys and signatures cross the FFI as bytes, in their FIPS 205
//! encodings. Secret keys are custom blocks, zeroised when collected. Signing
//! uses the pure FIPS 205 interface, with an empty context, and is hedged with
//! the randomness of the caller.
//!
//! The `slh-dsa` crate keeps whole signatures on the stack. Signing needs
//! under 64 KB of stack for the 128s parameter sets, and between 256 and
//! 512 KB for the 256f ones; verifying needs about half of that.

use ocaml::{Pointer, Runtime, ToValue, Value};
use slh_dsa::signature::Verifier;
use slh_dsa::{
    ParameterSet as _, Signature, SignatureLen, SigningKey, SigningKeyLen, VerifyingKey,
    VerifyingKeyLen,
};
use typenum::Unsigned;
use zeroize::{Zeroize, Zeroizing};

/// The parameter sets, in the order of FIPS 205, Table 2.
#[expect(
    non_camel_case_types,
    reason = "Mirrors the constructors of the OCaml type"
)]
#[derive(ocaml::FromValue, ocaml::ToValue, Clone, Copy)]
#[ocaml::sig(
    "Sha2_128s | Shake_128s | Sha2_128f | Shake_128f | Sha2_192s | Shake_192s | Sha2_192f | Shake_192f | Sha2_256s | Shake_256s | Sha2_256f | Shake_256f"
)]
pub enum ParameterSet {
    Sha2_128s,
    Shake_128s,
    Sha2_128f,
    Shake_128f,
    Sha2_192s,
    Shake_192s,
    Sha2_192f,
    Shake_192f,
    Sha2_256s,
    Shake_256s,
    Sha2_256f,
    Shake_256f,
}

/// Evaluate `$body` with `$P` bound to the `slh-dsa` type of parameter set `$p`.
macro_rules! with_parameter_set {
    ($p:expr, $P:ident => $body:expr) => {
        match $p {
            ParameterSet::Sha2_128s => {
                type $P = slh_dsa::Sha2_128s;
                $body
            }
            ParameterSet::Shake_128s => {
                type $P = slh_dsa::Shake128s;
                $body
            }
            ParameterSet::Sha2_128f => {
                type $P = slh_dsa::Sha2_128f;
                $body
            }
            ParameterSet::Shake_128f => {
                type $P = slh_dsa::Shake128f;
                $body
            }
            ParameterSet::Sha2_192s => {
                type $P = slh_dsa::Sha2_192s;
                $body
            }
            ParameterSet::Shake_192s => {
                type $P = slh_dsa::Shake192s;
                $body
            }
            ParameterSet::Sha2_192f => {
                type $P = slh_dsa::Sha2_192f;
                $body
            }
            ParameterSet::Shake_192f => {
                type $P = slh_dsa::Shake192f;
                $body
            }
            ParameterSet::Sha2_256s => {
                type $P = slh_dsa::Sha2_256s;
                $body
            }
            ParameterSet::Shake_256s => {
                type $P = slh_dsa::Shake256s;
                $body
            }
            ParameterSet::Sha2_256f => {
                type $P = slh_dsa::Sha2_256f;
                $body
            }
            ParameterSet::Shake_256f => {
                type $P = slh_dsa::Shake256f;
                $body
            }
        }
    };
}

/// A byte buffer returned to OCaml as `bytes`, zeroised when dropped as it
/// may hold a secret key.
pub struct Bytes(Vec<u8>);

impl Drop for Bytes {
    fn drop(&mut self) {
        self.0.zeroize()
    }
}

unsafe impl ToValue for Bytes {
    fn to_value(&self, _rt: &Runtime) -> Value {
        unsafe { Value::bytes(&self.0) }
    }
}

/// A secret key of a parameter set, in its FIPS 205 encoding. It is zeroised
/// when dropped, and held outside the OCaml heap, where the GC could copy it.
#[ocaml::sig]
pub struct SecretKey {
    parameter_set: ParameterSet,
    bytes: Zeroizing<Vec<u8>>,
}

ocaml::custom!(SecretKey);

/// The FIPS 205 name of `p`, e.g. `SLH-DSA-SHA2-128s`.
#[ocaml::func]
#[ocaml::sig("parameter_set -> string")]
pub fn octez_slh_dsa_name(p: ParameterSet) -> &'static str {
    with_parameter_set!(p, P => P::NAME)
}

/// The security parameter `n` of `p`: the size of each of the three seeds of
/// key generation, in bytes.
#[ocaml::func]
#[ocaml::sig("parameter_set -> int")]
pub fn octez_slh_dsa_seed_size(p: ParameterSet) -> ocaml::Int {
    with_parameter_set!(p, P => <P as VerifyingKeyLen>::VkLen::ISIZE / 2)
}

/// The size of a public key of `p`, in bytes.
#[ocaml::func]
#[ocaml::sig("parameter_set -> int")]
pub fn octez_slh_dsa_public_key_size(p: ParameterSet) -> ocaml::Int {
    with_parameter_set!(p, P => <P as VerifyingKeyLen>::VkLen::ISIZE)
}

/// The size of a secret key of `p`, in bytes.
#[ocaml::func]
#[ocaml::sig("parameter_set -> int")]
pub fn octez_slh_dsa_secret_key_size(p: ParameterSet) -> ocaml::Int {
    with_parameter_set!(p, P => <P as SigningKeyLen>::SkLen::ISIZE)
}

/// The size of a signature of `p`, in bytes.
#[ocaml::func]
#[ocaml::sig("parameter_set -> int")]
pub fn octez_slh_dsa_signature_size(p: ParameterSet) -> ocaml::Int {
    with_parameter_set!(p, P => <P as SignatureLen>::SigLen::ISIZE)
}

/// Implements `slh_keygen_internal` of FIPS 205: derive the secret and the
/// public key of `p` from its three seeds.
///
/// Returns [`None`] if a seed is not `n` bytes long.
#[ocaml::func]
#[ocaml::sig("parameter_set -> bytes -> bytes -> bytes -> (secret_key * bytes) option")]
pub fn octez_slh_dsa_keygen_internal(
    p: ParameterSet,
    sk_seed: &[u8],
    sk_prf: &[u8],
    pk_seed: &[u8],
) -> Option<(Pointer<SecretKey>, Bytes)> {
    with_parameter_set!(p, P => {
        let n = <P as VerifyingKeyLen>::VkLen::USIZE / 2;
        if sk_seed.len() != n || sk_prf.len() != n || pk_seed.len() != n {
            return None;
        }
        let sk = SigningKey::<P>::slh_keygen_internal(sk_seed, sk_prf, pk_seed);
        let pk = sk.as_ref().to_bytes().to_vec();
        let mut sk_bytes = sk.to_bytes();
        let sk = SecretKey {
            parameter_set: p,
            bytes: Zeroizing::new(sk_bytes.to_vec()),
        };
        sk_bytes.zeroize();
        Some((sk.into(), Bytes(pk)))
    })
}

/// The secret key of `p` encoded by `bytes`.
///
/// Returns [`None`] if `bytes` does not have the size of a secret key of `p`.
#[ocaml::func]
#[ocaml::sig("parameter_set -> bytes -> secret_key option")]
pub fn octez_slh_dsa_secret_key_of_bytes(
    p: ParameterSet,
    bytes: &[u8],
) -> Option<Pointer<SecretKey>> {
    let size = with_parameter_set!(p, P => <P as SigningKeyLen>::SkLen::USIZE);
    if bytes.len() != size {
        return None;
    }
    let sk = SecretKey {
        parameter_set: p,
        bytes: Zeroizing::new(bytes.to_vec()),
    };
    Some(sk.into())
}

/// The FIPS 205 encoding of `secret_key`.
///
/// # Security
///
/// This function exposes sensitive key material. Callers are responsible for
/// securely handling the returned bytes.
#[ocaml::func]
#[ocaml::sig("secret_key -> bytes")]
pub fn octez_slh_dsa_secret_key_to_bytes(secret_key: Pointer<SecretKey>) -> Bytes {
    Bytes(secret_key.as_ref().bytes.to_vec())
}

/// The parameter set of `secret_key`.
#[ocaml::func]
#[ocaml::sig("secret_key -> parameter_set")]
pub fn octez_slh_dsa_secret_key_parameter_set(secret_key: Pointer<SecretKey>) -> ParameterSet {
    secret_key.as_ref().parameter_set
}

/// The public key of `secret_key`: the second half of its encoding.
#[ocaml::func]
#[ocaml::sig("secret_key -> bytes")]
pub fn octez_slh_dsa_secret_key_to_public_key(secret_key: Pointer<SecretKey>) -> Bytes {
    let bytes = &secret_key.as_ref().bytes;
    Bytes(bytes[bytes.len() / 2..].to_vec())
}

/// Sign `msg` with `secret_key`: pure FIPS 205 signing, with an empty context,
/// hedged with `randomness` (`opt_rand` in FIPS 205).
///
/// The OCaml runtime lock is released while signing.
///
/// Returns [`None`] if `randomness` is not `n` bytes long.
///
/// # Security
///
/// `randomness` should be fresh, cryptographically secure random bytes.
#[ocaml::func]
#[ocaml::sig("secret_key -> bytes -> bytes -> bytes option")]
pub fn octez_slh_dsa_sign(
    secret_key: Pointer<SecretKey>,
    randomness: &[u8],
    msg: &[u8],
) -> Option<Bytes> {
    let secret_key = secret_key.as_ref();
    with_parameter_set!(secret_key.parameter_set, P => {
        // Signing panics on randomness of another size.
        if randomness.len() != <P as VerifyingKeyLen>::VkLen::USIZE / 2 {
            return None;
        }
        // Without the runtime lock, the GC may move or collect the arguments:
        // sign from copies of them.
        let sk = SigningKey::<P>::try_from(secret_key.bytes.as_slice()).ok()?;
        let randomness = randomness.to_vec();
        let msg = msg.to_vec();
        ocaml::enter_blocking_section();
        let signature = sk
            .try_sign_with_context(&msg, &[], Some(&randomness))
            .map(|signature| signature.to_bytes().to_vec());
        ocaml::leave_blocking_section();
        Some(Bytes(signature.ok()?))
    })
}

/// Verify the signature `signature` of `msg` under the public key
/// `public_key` of `p`, with an empty context.
///
/// Returns false if the key or the signature does not have the size of `p`.
#[ocaml::func]
#[ocaml::sig("parameter_set -> bytes -> bytes -> bytes -> bool")]
pub fn octez_slh_dsa_verify(
    p: ParameterSet,
    public_key: &[u8],
    msg: &[u8],
    signature: &[u8],
) -> bool {
    with_parameter_set!(p, P => {
        let Ok(pk) = VerifyingKey::<P>::try_from(public_key) else {
            return false;
        };
        let Ok(signature) = Signature::<P>::try_from(signature) else {
            return false;
        };
        pk.verify(msg, &signature).is_ok()
    })
}
