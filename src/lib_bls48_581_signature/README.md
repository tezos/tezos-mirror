# BLS48-581 signatures

## Overview

`octez-libs.bls48-581-signature` implements BLS signatures over the
BLS48-581 pairing-friendly curve, the 256-bit security level curve of
[draft-irtf-cfrg-pairing-friendly-curves](https://datatracker.ietf.org/doc/draft-irtf-cfrg-pairing-friendly-curves/).
It is the cryptographic backend intended for `tz7` accounts and consensus keys.

The interface mirrors `octez-libs.bls12-381-signature`, restricted to the
`MinPk` arrangement Octez uses: public keys in G1 (73 bytes), signatures in G2
(584 bytes), secret keys of 65 bytes. The `Basic`, `Aug` and `Pop` schemes
follow [draft-irtf-cfrg-bls-signature-05](https://datatracker.ietf.org/doc/html/draft-irtf-cfrg-bls-signature-05).

The curve arithmetic and the pairing come from
[MIRACL Core](https://github.com/miracl/core) (Apache-2.0), vendored in
`miracl/`. Point encodings, hashing to G2, KeyGen, the signature schemes and
all validation are in `bls48_581_stubs.c` and `bls48_581_signature.ml`.

## API Documentation

See `bls48_581_signature.mli`.

## Ciphersuite

No standard ciphersuite exists for BLS48-581: RFC 9380 and the BLS draft only
define BLS12-381 suites. The choices below are ours and need an external
review before mainnet use.

### Curve

- p has 581 bits, r has 518 bits (u = -1 + 2^7 - 2^10 - 2^30 - 2^32).
- G1 = E(Fp)[r], E: y^2 = x^3 + 1. G2 = E'(Fp8)[r] on the D-type sextic twist.
- Fp8 is the tower Fp2 = Fp[i], Fp4 = Fp2[v], Fp8 = Fp4[w] of MIRACL Core.
- Generators are MIRACL Core's, equal to the draft's (all coordinates
  checked; the tests pin the x coordinates).

### Point encoding

The "ZCash" compressed format of the pairing-friendly curves draft, generalised
to BLS48-581:

- G1: the x coordinate, big-endian, on 73 bytes. G2: the eight Fp coefficients
  of x, each big-endian on 73 bytes, highest tower coefficient first: the order
  of MIRACL's `FP8_toBytes` (coefficients of `w`, then within each Fp4 the
  coefficients of `v`, then within each Fp2 the coefficients of `i`, most
  significant first).
- p has 581 bits, so the top 3 bits of the first byte are free and hold flags:
  `0x80` compressed (always set), `0x40` point at infinity, `0x20` the
  y coordinate is the lexicographically larger of its two roots (MIRACL's
  `islarger`, which compares the highest tower coefficient first).
- The point at infinity is `0xc0` followed by zeroes, and nothing else.
- Decoding rejects coefficients that are not reduced modulo p, wrong flags and
  points not on the curve, and re-encodes the point to check that the input
  was its unique encoding. Membership in the subgroup is a separate check,
  done by default.

### Hashing to G2

`hash_to_curve` of RFC 9380 (random oracle variant):

- `expand_message_xmd` with SHA-512, k = 256, L = ceil((581 + 256) / 8) = 105.
- `hash_to_field` to Fp8 with m = 8 and count = 2. The j-th 105-byte chunk of
  an element is the coefficient of the j-th element of the basis
  (1, i, v, iv, w, iw, vw, ivw).
- `map_to_curve` is Shallue-van de Woestijne (MIRACL's `ECP8_map2point`).
  Simplified SWU does not apply: the twist of BLS48-581 has no suitable
  isogeny.
- `clear_cofactor` is MIRACL's `ECP8_cfp` (fast cofactor clearing with the
  Frobenius endomorphism).

### Domain separation tags

| Use | DST |
|---|---|
| Basic | `BLS_SIG_BLS48581G2_XMD:SHA-512_SVDW_RO_NUL_` |
| Message augmentation | `BLS_SIG_BLS48581G2_XMD:SHA-512_SVDW_RO_AUG_` |
| Proof of possession, signatures | `BLS_SIG_BLS48581G2_XMD:SHA-512_SVDW_RO_POP_` |
| Proof of possession, proofs | `BLS_POP_BLS48581G2_XMD:SHA-512_SVDW_RO_POP_` |

### Secret keys

- Integers modulo r, 65 bytes, little-endian (as BLS12-381 keys in Octez).
- KeyGen as in the BLS draft, section 2.3, with SHA-512 and
  L = ceil(3 * 518 / 16) = 98. IKM must have at least 32 bytes.

### Validation and verification

- As with blst, hence `octez-libs.bls12-381-signature`, the identity is a
  valid encoding of a group element: decoding and aggregation accept it.
- CoreVerify and CoreAggregateVerify check every public key is in G1 and not
  the identity (KeyValidate), and the signature is in G2.
- A message whose hash to G2 is the identity (negligible probability) can be
  neither signed nor verified: the check fails closed rather than skip the
  pair, which would let the identity signature verify under any key.
- The length of messages, tags and IKM must fit in an `int` of C (with a
  margin): longer ones raise `Invalid_argument` rather than be truncated.
- One multi-pairing: e(-G1, signature) times the e(pk_i, H(m_i)), then one
  final exponentiation.
- Subgroup checks are MIRACL's, by endomorphisms rather than a multiplication
  by r: φ(P) = −[u⁸]P (and P ≠ [u]P) in G1, ψ(Q) = [u]Q in G2, u being the
  curve parameter. The first implies [r]P = 0; the second does too, since the
  part of the twist's order it does not exclude is coprime with its cofactor
  (checked during the review). The tests compare both with [r]P = 0 on random
  points and on points of small order.

### Hash cache

Hashing to G2 is about 40% of a signature check and 70% of signing, and
many signatures are on the same message: every attestation of a block signs
the same bytes. The library keeps the hashes of the last 8 messages (of at
most 4 KiB each), keyed by tag and message. A hit moves its entry to the
front, and the least recently used entry goes. A message stays only if it is
used again before 8 other messages are hashed: one aggregate check over 8
distinct messages or keys (each proof of possession is over its own key), or
8 new messages from a peer, flush it. The gains are a best case. Gas and
timing models must assume a miss: a peer can always send a message never seen
before.

- The keys are copies, taken before hashing, and the copy is what is hashed:
  a caller changing its bytes during the hash (another domain) cannot store
  the hash of one message under another. The cached points are computed by
  the library and never returned: no caller can change what the cache
  answers.
- The points are kept uncompressed, so a hit costs a curve equation check
  rather than a square root.
- The cache is an immutable list in an `Atomic.t`: domains can share it,
  and a lost insertion only costs a recomputation.
- Results do not depend on the cache; only the time does. Timing reveals at
  most whether a public message was hashed recently.

### Runtime lock

The long computations (decoding with a subgroup check, hashing to G2,
scalar multiplications, pairings: up to tens of milliseconds) run without the
OCaml runtime lock, except the derivation of a public key and KeyGen, which
take under a millisecond: the stubs copy their inputs into C buffers first, and write
their outputs once they hold the lock again. Other threads and domains keep
running meanwhile; without this, a domain would stop every other one at its next
minor collection for as long as the call lasts.

MIRACL keeps a mask in a function-level `static` variable of `BIG_cmove`,
`BIG_cswap` and `BIG_dcmove` (`miracl/big_584_60.c`), which every call
updates. Concurrent calls race on it, which C leaves undefined, but the
results do not depend on it: each call copies the mask before using it, and
any even mask gives the same result. Every update adds an even constant to
the previous value, so the mask stays even.

## Testing

`dune exec src/lib_bls48_581_signature/test/main.exe`:

- `test_api.ml`: the cases of the BLS12-381 signature tests, for `MinPk`,
  ported and run on random inputs.
- `test_vectors.ml`: RFC 9380 `expand_message_xmd(SHA-512)` vectors, and
  vectors from the independent reference implementation below.
- `test_group_laws.ml`: group laws of G1 and G2 and bilinearity, on random
  elements.
- `test_bls48_581_signature.ml`: curve parameters and generators against the
  IETF draft, strict decoding, MIRACL's fast subgroup tests against
  r * P = 0, pinned known answers.

`dune exec src/lib_bls48_581_signature/test/domains/test_domains.exe`: the
hash cache shared by domains, the runtime lock released, and the outputs of
the stubs while another domain allocates. These tests spawn domains, after
which a process cannot fork: they are not in the main Tezt executable.

`test/reference/bls48_581_reference.py` is an independent implementation of
this ciphersuite in plain Python, written from the specifications only (the
draft's curve, tower and twist, RFC 9380, the BLS draft, Budroni-Pintore
cofactor clearing with psi rebuilt from the Frobenius). It checks itself
against the RFC 9380 vectors and checks one signature with a reduced Tate
pairing of its own, then writes `test/reference_vectors.ml`:

    python3 -I src/lib_bls48_581_signature/test/reference/bls48_581_reference.py \
      src/lib_bls48_581_signature/test/reference_vectors.ml

It takes about two minutes. MIRACL Core and the reference agree on hash to
G2, KeyGen, public keys, all signature schemes and proofs of possession.

## Vendored MIRACL Core

The files in `miracl/` are generated by MIRACL Core's `c/config64.py`, unmodified:

- MIRACL Core commit `a6df6733c1ad1ad0918306abd0c3983b4cd4a58c` (2026-06-09).
- `python3 config64.py -o 39` (curve 39 is BLS48581), with the deletion of the
  generated files at the end of the script disabled.
- Only the files needed for the pairing are kept: `big`, `fp` to `fp48`,
  `ecp`, `ecp8`, `pair8`, the curve and field constants, `hash`, `hmac`, `oct`
  and `rand` (the last one only for symbols referenced by unused code).

`miracl/regenerate.sh` reproduces them from a MIRACL Core checkout.

MIRACL Core gives its functions generic names (`HMAC`, `RAND_seed`,
`OCT_copy`, `SHA3_init`, ...), some of which OpenSSL also defines. Every C file
of the library is compiled with `-include bls48_581_prefix.h`, which prefixes
all the global symbols of MIRACL Core with `bls48_581_`, so that the vendored
files stay unmodified. The `runtest` rule of the library (`check_symbols.sh`)
fails if the archive exports any other global symbol than these and the OCaml
stubs: after regenerating the files, regenerate the header with the command
it documents.

## Status

Not reviewed. Before any use outside tests, the ciphersuite above needs an
external review, and MIRACL's BLS48-581 field, tower and pairing code an audit:
no public audit of it is known.

Constant time: not achieved, and not measured. Secret keys go through
KeyGen (HKDF, then the constant-time reduction `BIG_ctdmod`), signing
(`PAIR_G2mul`), `derive_pk` (`PAIR_G1mul`), secret sharing (`BIG_modmul`,
`BIG_modadd`) and their decoding, and nowhere else. Known variable-time steps
on them:

- `PAIR_G1mul` (GLV, two parts) and `PAIR_G2mul` (Galbraith-Scott, 16 parts)
  reduce the key with `BIG_mod`, whose number of iterations depends on its bit
  length, and choose the sign of each part by comparing bit lengths, with a
  branch. The multi-scalar multiplications that follow (`mul2`, `mul16`) are
  written to be constant time;
- `sk_of_bytes_opt` compares the key with r with Zarith;
- `Aug.sign` derives the public key, hence runs `PAIR_G1mul`, on every
  signature.

The stubs clear the buffers they hold secrets in; MIRACL's own temporaries are
not cleared. The GLV path of `PAIR_G1mul` carries the upstream comment "Note
this method is patented": it is compiled in.
