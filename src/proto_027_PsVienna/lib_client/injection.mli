(*****************************************************************************)
(*                                                                           *)
(* Open Source License                                                       *)
(* Copyright (c) 2018 Dynamic Ledger Solutions, Inc. <contact@tezos.com>     *)
(*                                                                           *)
(* Permission is hereby granted, free of charge, to any person obtaining a   *)
(* copy of this software and associated documentation files (the "Software"),*)
(* to deal in the Software without restriction, including without limitation *)
(* the rights to use, copy, modify, merge, publish, distribute, sublicense,  *)
(* and/or sell copies of the Software, and to permit persons to whom the     *)
(* Software is furnished to do so, subject to the following conditions:      *)
(*                                                                           *)
(* The above copyright notice and this permission notice shall be included   *)
(* in all copies or substantial portions of the Software.                    *)
(*                                                                           *)
(* THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR*)
(* IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,  *)
(* FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL   *)
(* THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER*)
(* LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING   *)
(* FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER       *)
(* DEALINGS IN THE SOFTWARE.                                                 *)
(*                                                                           *)
(*****************************************************************************)

open Protocol
open Alpha_context
open Apply_results

type 'kind preapply_result =
  Operation_hash.t * 'kind operation * 'kind operation_metadata

type fee_parameter = {
  minimal_fees : Tez.t;
  minimal_nanotez_per_byte : Q.t option;
  minimal_nanotez_per_gas_unit : Q.t option;
  force_low_fee : bool;
  fee_cap : Tez.t;
  burn_cap : Tez.t;
}

(** [batch_authenticator_hash ~source ~stored ~init_account_storage] is
    the authenticator hash which the operations of a batch of [source]
    carry: [stored], the hash read from the chain, or, for a tza account
    which is not initialized, the hash of the keyring committed by the
    [Init_account] heading the batch, whose initial storage is
    [init_account_storage]. [None] for an implicit account which is not
    stateful. *)
val batch_authenticator_hash :
  source:Implicit_account_repr.t ->
  stored:Authenticator_repr.Hash.t option ->
  init_account_storage:Script.lazy_expr option ->
  Authenticator_repr.Hash.t option tzresult

(** [check_key_name ~source ~key_name ~authenticator_hash] fails if an
    operation of [source] is to be signed by a named key ([key_name])
    although its batch carries no authenticator hash
    ([authenticator_hash], see {!batch_authenticator_hash}): [source] is
    not a stateful account, nor a tza account initialized by the batch. *)
val check_key_name :
  source:Implicit_account_repr.t ->
  key_name:string option ->
  authenticator_hash:Authenticator_repr.Hash.t option ->
  unit tzresult

(** [op_signature_size ?authenticator_hash ?for_auth_key_name algo] is the
    size in bytes of the signature of an operation by a key of scheme
    [algo]: a plain signature, or a named-key signature (carrying the key
    name, default [default], and [authenticator_hash]) for a stateful
    account. *)
val op_signature_size :
  ?authenticator_hash:Authenticator_repr.Hash.t ->
  ?for_auth_key_name:string ->
  Signature.algo ->
  int

(** [wrap_signature ?authenticator_hash ?key_name signature] is the
    signature of an operation as injected: plain without
    [authenticator_hash], a named-key signature carrying it (by the key
    [key_name], default [default]) otherwise. [key_name] is ignored
    without [authenticator_hash] (see {!check_key_name}). *)
val wrap_signature :
  ?authenticator_hash:Authenticator_repr.Hash.t ->
  ?key_name:string ->
  Signature.t ->
  op_signature

(** [simulation_signature_of ~authenticator_hash ?key_name ()] is the
    dummy signature with which an operation whose batch carries
    [authenticator_hash] (see {!batch_authenticator_hash}) is simulated: of
    the form of the signature which is injected ({!wrap_signature}) if
    there is a hash, none otherwise. *)
val simulation_signature_of :
  authenticator_hash:Authenticator_repr.Hash.t option ->
  ?key_name:string ->
  unit ->
  op_signature option

(** [signing_key_of_keyring ?key_name source keys] is the key named
    [key_name] (default [default]) of the keyring [keys] of [source]. *)
val signing_key_of_keyring :
  ?key_name:string ->
  Implicit_account_repr.t ->
  (string * Signature.public_key) list ->
  Signature.public_key tzresult

(** [signed_bytes_of_manager_operation ~chain_id ?authenticator_hash
    ?key_name bytes] is what the signature of the unsigned operation
    [bytes] signs, after its watermark: [bytes] for a plain signature
    (neither [authenticator_hash] nor [key_name]), and otherwise [bytes]
    followed by the suffix of a named-key signature (see
    [Operation.for_auth_signed_suffix]), [key_name] defaulting to
    [default]. *)
val signed_bytes_of_manager_operation :
  chain_id:Chain_id.t ->
  ?authenticator_hash:Authenticator_repr.Hash.t ->
  ?key_name:string ->
  bytes ->
  bytes

(** The size in bytes of the largest signature of an operation which can
    fit in an operation: a named-key signature with an authenticator hash
    and the longest key name, by the scheme (and SLH-DSA parameter set) with
    the largest such signatures: SLH-DSA-256f, as every signature fits in
    an operation of the maximal size (64 KiB). *)
val max_op_signature_size : int

(** [signed_operation_fits ~unsigned_length ~signature_size] is [true] iff
    an operation of [unsigned_length] bytes with a signature of
    [signature_size] bytes does not exceed the maximal length of an
    operation. *)
val signed_operation_fits : unsigned_length:int -> signature_size:int -> bool

(** The scheme of the signatures of a public key (with its SLH-DSA parameter
    set). *)
val algo_of_public_key : Signature.public_key -> Signature.algo

(** [address_key_algo ~wallet_key ~revealed_key pkh] is the scheme of the
    signatures of the key of the address [pkh] (with its SLH-DSA parameter
    set). The hash of an SLH-DSA key does not tell its parameter set: it is
    that of [wallet_key ()] (the key in the wallet, which signs, also before
    it is revealed), or else of [revealed_key ()] (the key revealed on L1),
    or [None] if neither is known. The two functions are only called for an
    SLH-DSA key hash, and [revealed_key] only if [wallet_key ()] is
    [None]. *)
val address_key_algo :
  wallet_key:(unit -> Signature.public_key option tzresult Lwt.t) ->
  revealed_key:(unit -> Signature.public_key option tzresult Lwt.t) ->
  Signature.public_key_hash ->
  Signature.algo option tzresult Lwt.t

(** [signature_reserve ?authenticator_hash ?for_auth_key_name algo] is the
    room a daemon reserves for the signature of its operations, signed by a
    key of scheme [algo] (as {!op_signature_size}), or
    {!max_op_signature_size} if [algo] is [None] (unknown, e.g. the
    parameter set of an unrevealed SLH-DSA key). It is at most
    {!max_op_signature_size}: an operation signed by a key whose signatures
    would not fit is refused anyway (there is no such key with the maximal
    size of an operation of 64 KiB). *)
val signature_reserve :
  ?authenticator_hash:Authenticator_repr.Hash.t ->
  ?for_auth_key_name:string ->
  Signature.algo option ->
  int

(** [sign_operation cctxt ~chain ~block ?key_name ~sign ~branch contents] is
    the signature of the operation [contents] of [branch] by [sign], which
    signs bytes with the [Generic_operation] watermark. If the source is a
    stateful account, it is a named-key signature, by the key named
    [key_name] (default [default]) of its keyring, carrying and signing the
    authenticator hash and the chain: [sign] is then called with [~signer]
    that key (which may differ from the key of the address of the account,
    after a rotation), read from the same block as the hash; otherwise, a
    plain signature, as before stateful accounts, with [~signer:None]. For
    daemons, which sign operations themselves: it fails for a non-manager
    operation with a [key_name], for a tza account which is not initialized
    at the block (its keys are not known), and for a [key_name] if the
    source is not a stateful account at the block (e.g. after a
    reorganization). *)
val sign_operation :
  #Protocol_client_context.rpc_context ->
  chain:Shell_services.chain ->
  block:Shell_services.block ->
  ?key_name:string ->
  sign:
    (signer:Signature.public_key option -> bytes -> Signature.t tzresult Lwt.t) ->
  branch:Block_hash.t ->
  'kind contents_list ->
  op_signature tzresult Lwt.t

val preapply :
  #Protocol_client_context.full ->
  chain:Shell_services.chain ->
  block:Shell_services.block ->
  ?verbose_signing:bool ->
  ?fee_parameter:fee_parameter ->
  ?branch:int ->
  ?src_sk:Client_keys.sk_uri ->
  ?key_name:string ->
  ?authenticator_hash:Authenticator_repr.Hash.t ->
  'kind contents_list ->
  'kind preapply_result tzresult Lwt.t

(** [simulate cctxt ~chain ~block ?key_name contents] simulates
    [contents] with a dummy signature of the form of the real one: for a
    stateful source, a named-key signature by the key [key_name] (default:
    [default]) carrying the hash of its keyring, so that it is charged the
    gas of this key. *)
val simulate :
  #Protocol_client_context.full ->
  chain:Shell_services.chain ->
  block:Shell_services.block ->
  ?successor_level:bool ->
  ?branch:int ->
  ?key_name:string ->
  ?latency:int ->
  'kind contents_list ->
  'kind preapply_result tzresult Lwt.t

type 'kind result_list =
  Operation_hash.t * 'kind contents_list * 'kind contents_result_list

(** /!\ [inject_operation] does not perform automatic patching of
    gas, storage and fees; use [inject_manager_operation] to inject
    manager operations. *)
val inject_operation :
  #Protocol_client_context.full ->
  chain:Shell_services.chain ->
  block:Shell_services.block ->
  ?confirmations:int ->
  ?dry_run:bool ->
  ?simulation:bool ->
  ?successor_level:bool ->
  ?branch:int ->
  ?src_sk:Client_keys.sk_uri ->
  ?key_name:string ->
  ?authenticator_hash:Authenticator_repr.Hash.t ->
  ?verbose_signing:bool ->
  ?fee_parameter:fee_parameter ->
  'kind contents_list ->
  'kind result_list tzresult Lwt.t

type 'kind result = Operation_hash.t * 'kind contents * 'kind contents_result

val prepare_manager_operation :
  fee:Tez.t Limit.t ->
  gas_limit:Gas.Arith.integral Limit.t ->
  storage_limit:Z.t Limit.t ->
  'kind manager_operation ->
  'kind Annotated_manager_operation.t

(** [default_safety_guard_of_operation operation] is the gas added to the
    simulated gas of [operation] when its gas limit is computed (unless a
    safety guard is given): none for the operations whose gas is
    exactly-predictable (transfers and staking pseudo-operations on implicit
    accounts, reveals, delegations, ...), and 100 for the others, including
    the entrypoints of the keyring of a stateful account ([set_keys],
    [add_key], [remove_key]). *)
val default_safety_guard_of_operation :
  'kind manager_operation -> Gas.Arith.integral

(** [check_address_key ~source pk] fails unless [pk] is the key of the
    address of the implicit account [source] (never for a tza account): the
    key which signs the operations of an account which is not stateful. *)
val check_address_key :
  source:Implicit_account_repr.t -> Signature.public_key -> unit tzresult

(** [wallet_secret_key cctxt pk] is the secret key of [pk] in the wallet.
    It fails unless the wallet entry found by the hash of [pk] holds [pk]
    itself: a stale entry (e.g. an alias re-pointed to another address,
    keeping its former keys) must not sign. *)
val wallet_secret_key :
  #Client_context.wallet ->
  Signature.public_key ->
  Client_keys.sk_uri tzresult Lwt.t

(** [wallet_public_key cctxt pkh] is the public key of [pkh] in the wallet.
    It fails unless this key hashes to [pkh] (see {!wallet_secret_key}). *)
val wallet_public_key :
  #Client_context.wallet ->
  Signature.public_key_hash ->
  Signature.public_key tzresult Lwt.t

(** [Signed_operation_too_large {size; max}]: with [~check_signed_size:true],
    {!inject_manager_operation} fails with this error if the operation, once
    signed, would be [size] bytes long, more than [max]. The signature is
    that of the signing key: for a stateful source, the key of its keyring
    (see {!check_signed_operation_size}). If that key is rotated to a larger
    one before the operation is signed, the operation may not fit once
    signed and be refused by the node: daemons then check it again with the
    new key (the injector splits the operation which no longer fits). *)
type error += Signed_operation_too_large of {size : int; max : int}

(** [check_signed_operation_size ~unsigned_length ?authenticator_hash
    ?key_name algo] fails with {!Signed_operation_too_large} if an operation
    of [unsigned_length] bytes, once signed by a key of scheme [algo] (a
    named-key signature by the key [key_name] of a stateful account with
    [authenticator_hash], see {!op_signature_size}), exceeds the maximal
    size of an operation. *)
val check_signed_operation_size :
  unsigned_length:int ->
  ?authenticator_hash:Authenticator_repr.Hash.t ->
  ?key_name:string ->
  Signature.algo ->
  unit tzresult

val inject_manager_operation :
  #Protocol_client_context.full ->
  chain:Shell_services.chain ->
  block:Shell_services.block ->
  ?successor_level:bool ->
  ?branch:int ->
  ?confirmations:int ->
  ?dry_run:bool ->
  ?verbose_signing:bool ->
  ?simulation:bool ->
  ?check_signed_size:bool ->
  ?force:bool ->
  ?safety_guard:Gas.Arith.integral ->
  source:Implicit_account_repr.t ->
  ?key_name:string ->
  src_pk:Signature.public_key ->
  src_sk:Client_keys.sk_uri ->
  fee:Tez.t Limit.t ->
  gas_limit:Gas.Arith.integral Limit.t ->
  storage_limit:Z.t Limit.t ->
  ?counter:Manager_counter.t ->
  ?replace_by_fees:bool ->
  fee_parameter:fee_parameter ->
  'kind Annotated_manager_operation.annotated_list ->
  (Operation_hash.t
  * packed_operation
  * 'kind Kind.manager contents_list
  * 'kind Kind.manager contents_result_list)
  tzresult
  Lwt.t

(** Collects the addresses of all contracts originated by a batch of operations
    by looking at the operation results. Fails if an operation in the batch is
    failed unless [force] is given. *)
val originated_contracts :
  force:bool -> 'kind contents_result_list -> Contract_hash.t list tzresult
