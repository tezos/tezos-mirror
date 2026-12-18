(*****************************************************************************)
(*                                                                           *)
(* Open Source License                                                       *)
(* Copyright (c) 2023 Functori, <contact@functori.com>                       *)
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

let message_size_limit = Protocol.Constants_repr.sc_rollup_message_size_limit

let protocol_max_batch_size =
  let open Protocol in
  let open Alpha_context in
  let empty_message_op : _ Operation.t =
    let open Operation in
    {
      shell = {branch = Block_hash.zero};
      protocol_data =
        {
          signature = Some (Signature_alone Signature.zero);
          contents =
            Single
              (Manager_operation
                 {
                   (* FIXME-PA *)
                   source = Protocol.Implicit_account_repr.zero;
                   fee = Tez.of_mutez_exn Int64.max_int;
                   counter = Manager_counter.Internal_for_tests.of_int max_int;
                   gas_limit =
                     Gas.Arith.integral_of_int_exn ((max_int - 1) / 1000);
                   storage_limit = Z.of_int max_int;
                   operation = Sc_rollup_add_messages {messages = [""]};
                 });
        };
    }
  in
  Protocol.Constants_repr.max_operation_data_length
  - Data_encoding.Binary.length
      Operation.encoding
      (Operation.pack empty_message_op)

(* The operations of a stateful operator carry a named-key signature by the
   default key of its keyring, which may be much larger than the 64 bytes
   reserved (e.g. SLH-DSA): the room for it is that of the signatures of
   this key, read from the keyring. The batcher reads it again at every
   head, as the key may be rotated at any time. An operator which is not
   stateful signs with the key of its address: for an SLH-DSA key, of the
   parameter set of the key in the wallet, or else of its revealed key (see
   {!Injection.address_key_algo}). The room is at most that of the largest
   signatures which fit in an operation (see
   {!Injection.signature_reserve}). *)
let extra_signature_size (cctxt : Client_context.full) operators =
  let open Lwt_result_syntax in
  let wallet = cctxt in
  let cctxt = new Protocol_client_context.wrap_full cctxt in
  (* The keys of every operator are read in the same block. *)
  let* block_hash =
    Shell_services.Blocks.hash cctxt ~chain:cctxt#chain ~block:(`Head 0) ()
  in
  let block = (cctxt#chain, `Hash (block_hash, 0)) in
  let+ sizes =
    List.map_ep
      (fun operator ->
        let*? operator_v = Signature.Of_V_latest.get_public_key_hash operator in
        let contract = Protocol.Implicit_account_repr.of_pkh operator_v in
        let* authenticator_hash =
          Plugin.Alpha_services.Contract.authenticator_hash cctxt block contract
        in
        let+ signer =
          match authenticator_hash with
          | Some _ ->
              let+ keys =
                Plugin.Alpha_services.Contract.authenticator_keys
                  cctxt
                  block
                  contract
              in
              Option.bind
                keys
                (List.assoc_opt
                   ~equal:String.equal
                   Protocol.Authenticator_repr.default_key_name)
              |> Option.map Injection.algo_of_public_key
          | None ->
              Injection.address_key_algo
                ~wallet_key:(fun () ->
                  let*! key = Client_keys.get_public_key wallet operator in
                  return
                    (match key with
                    | Ok (_alias, pk) ->
                        Result.to_option
                          (Signature.Of_V_latest.get_public_key pk)
                    | Error _ -> None))
                ~revealed_key:(fun () ->
                  Plugin.Alpha_services.Contract.manager_key
                    cctxt
                    block
                    contract)
                operator_v
        in
        Injection.signature_reserve ?authenticator_hash signer)
      operators
  in
  List.fold_left (fun extra size -> max extra (size - 64)) 0 sizes

let max_extra_signature_size = Injection.max_op_signature_size - 64
