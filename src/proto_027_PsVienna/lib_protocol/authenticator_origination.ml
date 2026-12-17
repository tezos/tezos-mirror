(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Nomadic Labs, <contact@nomadic-labs.com>     *)
(*                                                                           *)
(*****************************************************************************)

(* Length of the paths of the data of an authenticator:
   /authenticator/index/<index>/<name>. *)
let path_length = 2 + Implicit_account_repr.Index.path_length + 1

let read_cost ~read_bytes = Storage_costs.read_access ~path_length ~read_bytes

let hash_read_cost hash =
  read_cost
    ~read_bytes:
      (match hash with None -> 0 | Some _ -> Authenticator_repr.Hash.size)

let space_size space = Data_encoding.Binary.length Data_encoding.z space

(* The writes of the data which come with the storage of an authenticator
   (its hash, and its used and paid space), charged as storage writes. The
   write of the storage itself is carbonated. *)
let hash_write_cost =
  Storage_costs.write_access ~written_bytes:Authenticator_repr.Hash.size

let space_write_cost space =
  Storage_costs.write_access ~written_bytes:(space_size space)

(* Read a [Z.t] of the paid or used space, charged as a storage read. *)
let find_space_carbonated find ctxt source =
  let open Lwt_result_syntax in
  let* space = find ctxt source in
  let read_bytes =
    match space with None -> 0 | Some space -> space_size space
  in
  let*? ctxt = Raw_context.consume_gas ctxt (read_cost ~read_bytes) in
  return (ctxt, space)

(* Record the hash of the authenticator of [source]: from then on, the
   manager operations of [source] must carry it. *)
let set_hash ctxt source ~storage =
  let open Lwt_result_syntax in
  let*? storage = Script_repr.force_decode storage in
  let*! ctxt =
    Storage.Authenticator.Hash.add
      ctxt
      source
      (Authenticator_repr.Hash.of_keyring ~storage)
  in
  return ctxt

let install_at_implicit ctxt source ~initial_storage =
  let open Lwt_result_syntax in
  (* An upgraded implicit account: its keyring supersedes its manager
     key. *)
  let* ctxt =
    if Implicit_account_repr.is_tza source then return ctxt
    else
      Contract_manager_storage.remove_existing
        ctxt
        (Contract_repr.Implicit source)
  in
  let* ctxt = set_hash ctxt source ~storage:initial_storage in
  let* ctxt, storage_size =
    Storage.Authenticator.Storage.init ctxt source initial_storage
  in
  let total_size = Z.of_int storage_size in
  let*? ctxt =
    Raw_context.consume_gas
      ctxt
      Saturation_repr.(
        add
          hash_write_cost
          (add (space_write_cost total_size) (space_write_cost total_size)))
  in
  (* Record the paid/used space so the install burn has an auditable
     baseline (and a future admin-mutation growth accounting has
     something to diff against). *)
  let*! ctxt =
    Storage.Authenticator.Paid_storage_space.add ctxt source total_size
  in
  let*! ctxt =
    Storage.Authenticator.Used_storage_space.add ctxt source total_size
  in
  return (ctxt, total_size)

(** [update_storage ctxt source storage] replaces the storage of the
    authenticator of [source], and returns the new used space and the
    space which must be paid: the growth beyond the paid space. *)
let update_storage ctxt source storage =
  let open Lwt_result_syntax in
  let* ctxt, size_diff =
    Storage.Authenticator.Storage.update ctxt source storage
  in
  (* The new hash: the Blake2b hash (as charged by Michelson) of the code
     reference and of the bytes of the storage, which its write above
     serialized (and charged). *)
  let*? bytes = Script_repr.force_bytes storage in
  let*? ctxt =
    Raw_context.consume_gas
      ctxt
      (Gas_limit_repr.atomic_step_cost
         (Michelson_v1_gas_costs_generated.cost_N_IBlake2b
            (Script_expr_hash.size + Bytes.length bytes)))
  in
  let*! ctxt =
    Storage.Authenticator.Hash.add
      ctxt
      source
      (Authenticator_repr.Hash.of_keyring_bytes bytes)
  in
  let* ctxt, used =
    find_space_carbonated
      Storage.Authenticator.Used_storage_space.find
      ctxt
      source
  in
  let used_opt = used in
  let used = Option.value used ~default:Z.zero in
  let* ctxt, paid =
    find_space_carbonated
      Storage.Authenticator.Paid_storage_space.find
      ctxt
      source
  in
  let paid_opt = paid in
  let paid = Option.value paid ~default:used in
  let new_used = Z.add used (Z.of_int size_diff) in
  let new_paid = Z.max new_used paid in
  let to_pay = Z.max Z.zero (Z.sub new_used paid) in
  (* The hash is written, and charged, at each update; the used and paid
     space only when they change (or were absent). *)
  let*? ctxt = Raw_context.consume_gas ctxt hash_write_cost in
  let* ctxt =
    if Option.is_some used_opt && Z.equal new_used used then return ctxt
    else
      let*? ctxt = Raw_context.consume_gas ctxt (space_write_cost new_used) in
      let*! ctxt =
        Storage.Authenticator.Used_storage_space.add ctxt source new_used
      in
      return ctxt
  in
  let* ctxt =
    if Option.is_some paid_opt && Z.equal new_paid paid then return ctxt
    else
      let*? ctxt = Raw_context.consume_gas ctxt (space_write_cost new_paid) in
      let*! ctxt =
        Storage.Authenticator.Paid_storage_space.add ctxt source new_paid
      in
      return ctxt
  in
  return (ctxt, new_used, to_pay)

(** [is_installed_carbonated ctxt source] is [is_installed ctxt source],
    charged as a storage read: for callers which may repeat it at will, such
    as the [VIEW] instruction. *)
let is_installed_carbonated ctxt source =
  let open Lwt_result_syntax in
  let*? ctxt = Raw_context.consume_gas ctxt (read_cost ~read_bytes:0) in
  let*! present = Storage.Authenticator.Hash.mem ctxt source in
  return (ctxt, present)

(** [is_installed ctxt source] returns [true] iff [source] has an
    authenticator entry at the implicit-address namespace. *)
let is_installed ctxt source =
  let open Lwt_result_syntax in
  (* Every installed authenticator has a hash, whose presence is read
     without gas: callers ignore the context (hence the gas) of the read. *)
  let*! present = Storage.Authenticator.Hash.mem ctxt source in
  return present
