(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>      *)
(*                                                                           *)
(*****************************************************************************)

(** SLH-DSA (FIPS 205) signatures, for its twelve parameter sets, over the
    RustCrypto [slh-dsa] crate (not independently audited).

    Public keys and signatures are bytes, in their FIPS 205 encodings.
    Signing uses the pure FIPS 205 interface, with an empty context, and is
    hedged: it takes fresh randomness.

    {b Stack.} The implementation keeps whole signatures on the system stack:
    {!sign} needs under 64 KB of it for the 128s parameter sets, and between
    256 and 512 KB for the 256f ones; {!verify} needs about half of that
    (measured on arm64). The large parameter sets overflow the stack of
    threads with a small one (the default of musl, used by the static
    executables, is 128 KB): call them from the main thread, or from a thread
    with a large enough stack. *)

(** The parameter sets, in the order of FIPS 205, Table 2. *)
type parameter_set = Octez_rust_slh_dsa.parameter_set =
  | Sha2_128s
  | Shake_128s
  | Sha2_128f
  | Shake_128f
  | Sha2_192s
  | Shake_192s
  | Sha2_192f
  | Shake_192f
  | Sha2_256s
  | Shake_256s
  | Sha2_256f
  | Shake_256f

(** All the parameter sets, in the order of FIPS 205, Table 2. *)
val all : parameter_set list

(** [name p] is the FIPS 205 name of [p], e.g. ["SLH-DSA-SHA2-128s"]. *)
val name : parameter_set -> string

(** [seed_size p] is the security parameter [n] of [p]: the size of each of
    the three seeds of {!keygen_internal} and of the randomness of {!sign}, in
    bytes. *)
val seed_size : parameter_set -> int

(** Sizes of the public keys ([2n]), secret keys ([4n]) and signatures of a
    parameter set, in bytes. *)
val public_key_size : parameter_set -> int

val secret_key_size : parameter_set -> int

val signature_size : parameter_set -> int

(** A secret key of a parameter set. It is held outside the OCaml heap and
    zeroised when collected. *)
type secret_key

(** [secret_key_of_bytes_opt p bytes] is the secret key of [p] of FIPS 205
    encoding [bytes], or [None] if [bytes] is not [secret_key_size p] bytes
    long. The public key in [bytes] is not checked against its seeds. *)
val secret_key_of_bytes_opt : parameter_set -> bytes -> secret_key option

(** [secret_key_to_bytes secret_key] is the FIPS 205 encoding of
    [secret_key]. The caller is responsible for these bytes, which are not
    zeroised. *)
val secret_key_to_bytes : secret_key -> bytes

(** [secret_key_parameter_set secret_key] is the parameter set of
    [secret_key]. *)
val secret_key_parameter_set : secret_key -> parameter_set

(** [secret_key_to_public_key secret_key] is the public key held by
    [secret_key]. *)
val secret_key_to_public_key : secret_key -> bytes

(** [keygen_internal p ~sk_seed ~sk_prf ~pk_seed] is the pair of the secret
    and the public key of [p] derived from the three seeds ([slh_keygen_internal]
    of FIPS 205).

    @raise Invalid_argument if a seed is not [seed_size p] bytes long. *)
val keygen_internal :
  parameter_set ->
  sk_seed:bytes ->
  sk_prf:bytes ->
  pk_seed:bytes ->
  secret_key * bytes

(** [sign ~randomness ~secret_key msg] is the signature of [msg] with
    [secret_key], hedged with [randomness] ([opt_rand] in FIPS 205), which
    should be fresh random bytes.

    The runtime lock is released while signing, which takes from
    milliseconds to about a second depending on the parameter set: other
    threads and domains are not held up, but the calling thread is, and with
    it its Lwt event loop.

    @raise Invalid_argument if [randomness] is not [seed_size p] bytes long,
    for [p] the parameter set of [secret_key]. *)
val sign : randomness:bytes -> secret_key:secret_key -> bytes -> bytes

(** [verify p ~public_key ~msg signature] checks [signature] of [msg] under
    [public_key]. It is [false] if the key or the signature does not have the
    size of [p]. *)
val verify : parameter_set -> public_key:bytes -> msg:bytes -> bytes -> bool
