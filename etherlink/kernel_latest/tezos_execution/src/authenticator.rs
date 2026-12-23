// SPDX-FileCopyrightText: 2026 Trilitech <contact@trili.tech>
// SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>
//
// SPDX-License-Identifier: MIT

//! The view `%authenticate_manager` of stateful accounts, as on L1.
//!
//! It checks a signature against the current keyring of the account. The
//! signature comes in an envelope, which names the key that made it:
//!
//! - `0x01 ‖ PACK(signature)`: the key `default`;
//! - `0x02 ‖ PACK(Pair name signature)`: the key `name`.

use mir::ast::{Micheline, Type, TypedValue};
use mir::gas::{interpret_cost, tc_cost, Gas};
use mir::interpreter::InterpretError;
use mir::lexer::Prim;
use mir::serializer::DecodeError;
use tezos_crypto_rs::signature::Signature;
use tezos_crypto_rs::PublicKeySignatureVerifier;
use tezos_tezlink::key_name::{DEFAULT_KEY_NAME, RESCUE_KEY_NAME};
use tezos_tezlink::operation_result::keyring_failwith;
use typed_arena::Arena;

use crate::stateful_account::Keyring;

/// The name of the view.
pub const AUTHENTICATE_MANAGER: &str = "authenticate_manager";

const DEFAULT_KEY_TAG: u8 = 0x01;
const NAMED_KEY_TAG: u8 = 0x02;

/// The input type of the view (the signed bytes and the envelope) and its
/// output type.
pub fn authenticate_manager_type() -> (Type, Type) {
    (Type::new_pair(Type::Bytes, Type::Bytes), Type::Unit)
}

/// The input and output types of the view `name` of implicit accounts, if
/// they have one.
pub fn implicit_view_type(name: &str) -> Option<(Type, Type)> {
    match name {
        AUTHENTICATE_MANAGER => Some(authenticate_manager_type()),
        _ => None,
    }
}

/// The signature of `node`, in binary or readable form. It costs its
/// typechecking.
fn read_signature(
    node: &Micheline,
    gas: &mut Gas,
    reason: &str,
) -> Result<Signature, InterpretError> {
    let signature = match node {
        Micheline::Bytes(bytes) => {
            gas.consume(tc_cost::signature_optimized(bytes))?;
            Signature::try_from(bytes.as_slice()).ok()
        }
        Micheline::String(b58) => {
            gas.consume(tc_cost::signature_readable(b58))?;
            Signature::from_base58_check(b58).ok()
        }
        Micheline::Int(_) | Micheline::Seq(_) | Micheline::App(..) => None,
    };
    signature
        .filter(|signature| signature.check_validity().is_ok())
        .ok_or_else(|| keyring_failwith(reason))
}

/// The key name and the signature of `envelope`.
fn read_envelope(
    envelope: &[u8],
    gas: &mut Gas,
) -> Result<(String, Signature), InterpretError> {
    let (tag, packed) = envelope
        .split_first()
        .ok_or_else(|| keyring_failwith("empty_envelope"))?;
    let arena = Arena::new();
    match *tag {
        DEFAULT_KEY_TAG => {
            let reason = "bad_sig_unpack";
            let node = Micheline::decode_packed(&arena, packed, gas)?
                .map_err(|_| keyring_failwith(reason))?;
            let signature = read_signature(&node, gas, reason)?;
            Ok((DEFAULT_KEY_NAME.to_string(), signature))
        }
        NAMED_KEY_TAG => {
            let reason = "bad_for_auth_unpack";
            let node = Micheline::decode_packed(&arena, packed, gas)?.map_err(|e| {
                // The decoder refuses the strings that Michelson refuses.
                keyring_failwith(match e {
                    DecodeError::ForbiddenStringCharacter => "invalid_key_name",
                    _ => reason,
                })
            })?;
            // As on L1, the annotations of the pair are ignored.
            let Micheline::App(Prim::Pair, [Micheline::String(name), signature], _) =
                &node
            else {
                return Err(keyring_failwith(reason));
            };
            let signature = read_signature(signature, gas, reason)?;
            Ok((name.clone(), signature))
        }
        _ => Err(keyring_failwith("unknown_scheme")),
    }
}

/// Runs the view: succeeds when `envelope` holds a signature of
/// `signed_bytes` by the key of `keyring` that it names. The rescue key
/// authenticates nothing.
///
/// Each step is charged before it is made. The caller charges the read of
/// the keyring.
pub fn authenticate_manager(
    keyring: &Keyring,
    signed_bytes: &[u8],
    envelope: &[u8],
    gas: &mut Gas,
) -> Result<(), InterpretError> {
    let (name, signature) = read_envelope(envelope, gas)?;
    if name == RESCUE_KEY_NAME {
        return Err(keyring_failwith("rescue_key_cannot_sign"));
    }
    // Paid for every name, wherever the key is in the keyring.
    let wanted = TypedValue::String(name.clone());
    keyring.keys().try_for_each(|(key_name, _)| {
        interpret_cost::compare(gas, &wanted, &TypedValue::String(key_name.to_string()))
    })?;
    let key = keyring
        .find(&name)
        .ok_or_else(|| keyring_failwith("unknown_key_name"))?;
    gas.consume(interpret_cost::check_signature(key, signed_bytes)?)?;
    if key
        .verify_signature(&signature, signed_bytes)
        .unwrap_or(false)
    {
        Ok(())
    } else {
        Err(keyring_failwith("bad_signature"))
    }
}

#[cfg(test)]
pub(crate) mod tests {
    use super::*;
    use std::collections::HashMap;
    use tezos_crypto_rs::public_key::PublicKey;

    /// The bytes signed by the [`VECTORS`]: `PACK "lin4"`.
    pub(crate) const SIGNED_BYTES: &str = "0501000000046c696e34";

    /// A key, its name, and its signature of [`SIGNED_BYTES`] in the two
    /// envelopes, all made with the client of L1.
    pub(crate) struct Vector {
        pub(crate) name: &'static str,
        pub(crate) key: &'static str,
        readable: &'static str,
        pub(crate) default: &'static str,
        pub(crate) named: &'static str,
    }

    pub(crate) const VECTORS: [Vector; 3] = [
        Vector {
            name: "k_ed",
            key: "edpkuBknW28nW72KG6RoHtYW7p12T6GKc7nAbwYX5m8Wd9sDVC9yav",
            readable: "edsigty4crp7q7EjZZxbTPJctZNQEwCTx6r5RWSQ1MYb8GgAnh7P3vwjTXqNqqeuEbfUq1MrNbSEcPAYrbwy6txt4W5CUNoz8Pg",
            default: "01050a00000040c10c3c267d502b3ea2763c713164dc07d1ac80621f249aea3aec2d96ad3f58161823d7bbda6902bdc9cb19646067fa949aaf71157ac559131e68755e504f4d02",
            named: "0205070701000000046b5f65640a00000040c10c3c267d502b3ea2763c713164dc07d1ac80621f249aea3aec2d96ad3f58161823d7bbda6902bdc9cb19646067fa949aaf71157ac559131e68755e504f4d02",
        },
        Vector {
            name: "k_sp",
            key: "sppk7cDtNQYgyN1bgD72ApyqS8mqDUJQnZSD2EUQSNNVoAEvyvLxMpU",
            readable: "spsig16WUBd4zrZiYF3K7dva6FEd6v3NtK4tFqbdwx2Ku14dSZbDbRBhnau19T7NkyKLXY1cppx4ERkauA83WuJZT5SE3LLGjw3",
            default: "01050a0000004005563dc52a1a521bcf1de63fff6d62eb1aac7bf6d71db733013ce5af9bf1cd6b0585573b9a5fde8f23ba68657220cfedad4a24245241eba9fc498d4fe07434ad",
            named: "0205070701000000046b5f73700a0000004005563dc52a1a521bcf1de63fff6d62eb1aac7bf6d71db733013ce5af9bf1cd6b0585573b9a5fde8f23ba68657220cfedad4a24245241eba9fc498d4fe07434ad",
        },
        Vector {
            name: "k_p2",
            key: "p2pk66R55QzZbPWBWZ6USJGivyhuy9DpT9sT1xQtC8vkLpJsxTUboXk",
            readable: "p2sigh6FrubPgB9LNPGMzQLg98XAjNGhKTCLkq5DHRZjsErJAnQCSrsV47o9jWHPDs3Bda9vpbF5z2ScgYLUtYFPEigPsn6sdj",
            default: "01050a0000004097419d8ef26d48ddf0d5b5b68dfda267facfe338e7ec322d04603b879552096837d0888711b7584af0b08030a24da65806fad169d763931e0ec742c0e2cc22bd",
            named: "0205070701000000046b5f70320a0000004097419d8ef26d48ddf0d5b5b68dfda267facfe338e7ec322d04603b879552096837d0888711b7584af0b08030a24da65806fad169d763931e0ec742c0e2cc22bd",
        },
    ];

    const RESCUE_KEY: &str = "SLpk1s8JAG7bvj8qEETpaRk9VnZ4n7F3U6dht9rLaJE73TSUeVbunb";

    pub(crate) fn key(b58: &str) -> PublicKey {
        PublicKey::from_b58check(b58).unwrap()
    }

    /// The keyring of `keys` and of a rescue key.
    pub(crate) fn keyring(keys: &[(&str, &str)]) -> Keyring {
        let mut keys: Vec<_> = keys
            .iter()
            .map(|(name, b58)| (name.to_string(), key(b58)))
            .collect();
        keys.push((RESCUE_KEY_NAME.to_string(), key(RESCUE_KEY)));
        Keyring::new(keys).unwrap()
    }

    /// `{default: k_ed, k_sp, k_p2, rescue_key}`.
    pub(crate) fn full_keyring() -> Keyring {
        let [ed, sp, p2] = &VECTORS;
        keyring(&[
            (DEFAULT_KEY_NAME, ed.key),
            (sp.name, sp.key),
            (p2.name, p2.key),
        ])
    }

    fn run(keyring: &Keyring, envelope: &str) -> Result<(), InterpretError> {
        authenticate_manager(
            keyring,
            &hex::decode(SIGNED_BYTES).unwrap(),
            &hex::decode(envelope).unwrap(),
            &mut Gas::default(),
        )
    }

    /// The envelope of tag `tag` of `node`.
    fn envelope(tag: u8, node: &Micheline) -> String {
        let packed = node.encode_for_pack().unwrap().unwrap();
        hex::encode([&[tag], packed.as_slice()].concat())
    }

    const SLH_DSA_NAME: &str = "k_slh";

    /// A keyring with the SLH-DSA key of the vector shared with the SDK, named
    /// [`SLH_DSA_NAME`], the bytes that it signed and the envelope.
    fn slh_dsa_case() -> (Keyring, Vec<u8>, Vec<u8>) {
        let vector: HashMap<&str, &str> = serde_json::from_str(include_str!(
            "../../../../sdk/rust/crypto/tests/data/slh_dsa_l1_vectors.json"
        ))
        .unwrap();
        let keyring = keyring(&[
            (DEFAULT_KEY_NAME, VECTORS[0].key),
            (SLH_DSA_NAME, vector["public_key"]),
        ]);
        let signed_bytes =
            hex::decode([vector["watermark"], vector["message"]].concat()).unwrap();
        let args = [
            Micheline::String(SLH_DSA_NAME.to_string()),
            Micheline::Bytes(hex::decode(vector["signature_bytes"]).unwrap()),
        ];
        let pair = Micheline::App(Prim::Pair, &args, mir::ast::annotations::NO_ANNS);
        let envelope = hex::decode(envelope(0x02, &pair)).unwrap();
        (keyring, signed_bytes, envelope)
    }

    #[test]
    fn the_signatures_of_the_l1_client_are_valid() {
        let keyring = full_keyring();
        let [ed, sp, p2] = &VECTORS;
        assert_eq!(run(&keyring, ed.default), Ok(()));
        assert_eq!(run(&keyring, sp.named), Ok(()));
        assert_eq!(run(&keyring, p2.named), Ok(()));
        // A signature may be in readable form.
        let readable = Micheline::String(ed.readable.to_string());
        assert_eq!(run(&keyring, &envelope(0x01, &readable)), Ok(()));
    }

    #[test]
    fn the_annotations_of_the_pair_are_ignored() {
        let named = VECTORS[1].named;
        // `07 07` is a pair without annotations, `08 07` one with them, which
        // follow its arguments.
        let annotated = format!("020508{}{}", &named[6..], "000000022561");
        assert_eq!(run(&full_keyring(), &annotated), Ok(()));
    }

    #[test]
    fn the_refusals_are_those_of_l1() {
        let keyring = full_keyring();
        let [ed, sp, _] = &VECTORS;
        let cases = [
            (String::new(), "empty_envelope"),
            (format!("03{}", &ed.default[2..]), "unknown_scheme"),
            ("01".to_string(), "bad_sig_unpack"),
            ("0105".to_string(), "bad_sig_unpack"),
            (format!("{}ff", ed.default), "bad_sig_unpack"),
            (
                envelope(0x01, &Micheline::Bytes(vec![0; 63])),
                "bad_sig_unpack",
            ),
            (envelope(0x01, &Micheline::from(1)), "bad_sig_unpack"),
            (format!("02{}", &ed.default[2..]), "bad_for_auth_unpack"),
            (format!("{}ff", sp.named), "bad_for_auth_unpack"),
            // The name "k\x01".
            (
                sp.named.replacen("046b5f7370", "026b01", 1),
                "invalid_key_name",
            ),
            // `k_ed` is the key `default` of this keyring.
            (ed.named.to_string(), "unknown_key_name"),
            (sp.default.to_string(), "bad_signature"),
        ];
        for (envelope, reason) in cases {
            assert_eq!(
                run(&keyring, &envelope),
                Err(keyring_failwith(reason)),
                "{envelope}"
            );
        }
    }

    #[test]
    fn the_rescue_key_authenticates_nothing() {
        let signature = Micheline::Bytes(vec![0; 64]);
        let args = [Micheline::String(RESCUE_KEY_NAME.to_string()), signature];
        let pair = Micheline::App(Prim::Pair, &args, mir::ast::annotations::NO_ANNS);
        assert_eq!(
            run(&full_keyring(), &envelope(0x02, &pair)),
            Err(keyring_failwith("rescue_key_cannot_sign"))
        );
    }

    #[test]
    fn only_the_current_keys_authenticate() {
        let [ed, sp, p2] = &VECTORS;
        let current = full_keyring().remove_key(sp.name).unwrap();
        assert_eq!(
            run(&current, sp.named),
            Err(keyring_failwith("unknown_key_name"))
        );
        assert_eq!(run(&current, p2.named), Ok(()));
        // The default key changes.
        let rotated = keyring(&[(DEFAULT_KEY_NAME, sp.key)]);
        assert_eq!(
            run(&rotated, ed.default),
            Err(keyring_failwith("bad_signature"))
        );
        assert_eq!(run(&rotated, sp.default), Ok(()));
    }

    #[test]
    fn a_named_slh_dsa_key_authenticates() {
        let (keyring, signed_bytes, envelope) = slh_dsa_case();
        let run = |signed_bytes: &[u8]| {
            authenticate_manager(&keyring, signed_bytes, &envelope, &mut Gas::default())
        };
        assert_eq!(run(&signed_bytes), Ok(()));
        assert_eq!(
            run(&[&signed_bytes[..], b"!"].concat()),
            Err(keyring_failwith("bad_signature"))
        );
    }

    #[test]
    fn each_step_is_charged_before_it_is_made() {
        let sp = &VECTORS[1];
        let (slh_keyring, slh_signed_bytes, slh_envelope) = slh_dsa_case();
        let cases = [
            (
                sp.name,
                full_keyring(),
                hex::decode(SIGNED_BYTES).unwrap(),
                hex::decode(sp.named).unwrap(),
                tc_cost::SIGNATURE_OPTIMIZED,
            ),
            (
                SLH_DSA_NAME,
                slh_keyring,
                slh_signed_bytes,
                slh_envelope,
                tc_cost::SLH_DSA_SIGNATURE_OPTIMIZED,
            ),
        ];
        for (name, keyring, signed_bytes, envelope, decoding) in cases {
            let mut names = Gas::new(1_000_000);
            for (key_name, _) in keyring.keys() {
                interpret_cost::compare(
                    &mut names,
                    &TypedValue::String(name.to_string()),
                    &TypedValue::String(key_name.to_string()),
                )
                .unwrap();
            }
            let key = keyring.find(name).unwrap();
            let cost = interpret_cost::micheline_decoding_bytes(envelope.len() - 1)
                .unwrap()
                + decoding
                + (1_000_000 - names.milligas().unwrap())
                + interpret_cost::check_signature(key, &signed_bytes).unwrap();
            let mut gas = Gas::new(cost);
            assert_eq!(
                authenticate_manager(&keyring, &signed_bytes, &envelope, &mut gas),
                Ok(()),
                "{name}"
            );
            assert_eq!(gas.milligas(), Some(0), "{name}");
            assert_eq!(
                authenticate_manager(
                    &keyring,
                    &signed_bytes,
                    &envelope,
                    &mut Gas::new(cost - 1)
                ),
                Err(InterpretError::OutOfGas),
                "{name}"
            );
        }
    }
}
