(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Trilitech <contact@trili.tech>               *)
(*                                                                           *)
(*****************************************************************************)

(** Tezos - SLH-DSA-SHA2-128s (FIPS 205) cryptography.

    SLH-DSA is the stateless hash-based signature scheme of FIPS 205; Tezos
    only uses its SLH-DSA-SHA2-128s parameter set. See
    {!Octez_slh_dsa.Slh_dsa} for the implementation (the RustCrypto
    [slh-dsa] crate).

    - Public keys (32 bytes), secret keys (64 bytes) and signatures (7856
      bytes) are those of FIPS 205.
    - Public key hashes are [tz6] addresses.
    - Keys are Base58Check-encoded with the prefixes [SLpk], [SLsk] and
      [SLesk] (encrypted), signatures with the multipart prefix [SLsig].
    - Keys are derived deterministically from a seed of at least 32 bytes
      when one is given.
    - Secret keys are held outside the OCaml heap and zeroised when
      collected.
    - A secret key is decoded only if its public key is the one of its
      seeds, which FIPS 205 does not check: this takes a key generation.

    Messages are hashed with Blake2b (together with the optional watermark)
    before being signed, as for {!Mldsa44}, and signed with the pure FIPS 205
    interface and an empty context. Signing is hedged: each signature takes
    fresh randomness, so two signatures of a message differ.

    A signature takes in the order of a tenth of a second, during which the
    calling thread, and so its Lwt event loop, is blocked. Other threads and
    domains are not: the runtime lock is released.

    The implementation has not been independently audited. *)

include S.SIGNATURE with type watermark = Bytes.t

include S.RAW_DATA with type t := t

(** Size of public keys, in bytes. *)
val public_key_size : int

(** Size of secret keys, in bytes. *)
val secret_key_size : int

(** [with_bytes s f] is [f b], where [b] is the buffer of [s] (of {!size}
    bytes), not a copy: for comparisons of large signatures without
    allocation. [f] must only read [b], and not retain it. *)
val with_bytes : t -> (Bytes.t -> 'a) -> 'a
