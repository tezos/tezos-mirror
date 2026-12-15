(*****************************************************************************)
(*                                                                           *)
(* Open Source License                                                       *)
(* Copyright (c) 2022 G.B. Fefe, <gb.fefe@protonmail.com>                    *)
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

(** Testing
    -------
    Component:  Protocol (delegate_consensus_key)
    Invocation: dune exec src/proto_alpha/lib_protocol/test/unit/main.exe \
                  -- --file test_consensus_key.ml
    Subject:    Functions from the module `Delegate_consensus_key`
*)

open Protocol

let create () =
  let open Lwt_result_syntax in
  let*? accounts = Account.generate_accounts 2 in
  let a1, a2 = match accounts with [a1; a2] -> (a1, a2) | _ -> assert false in
  let* ctxt =
    Block.alpha_context
    (* TODO: https://gitlab.com/tezos/tezos/-/issues/7072
       Adapt the tests to work with the default value of
       [consensus_rights_delay]. *)
      ~consensus_rights_delay:3
      (Account.make_bootstrap_accounts accounts)
  in
  return (Alpha_context.Internal_for_tests.to_raw ctxt, a1, a2)

module Consensus_key = struct
  let active_key ctxt pkh =
    let open Lwt_result_wrap_syntax in
    (* FIXME-PA *)
    let*@ result =
      Delegate_consensus_key.active_key
        ctxt
        (Implicit_account_repr.Forbidden.of_pkh pkh)
    in
    return result

  let active_pubkey ctxt pkh =
    let open Lwt_result_wrap_syntax in
    (* FIXME-PA *)
    let*@ result =
      Delegate_consensus_key.active_pubkey
        ctxt
        (Implicit_account_repr.Forbidden.of_pkh pkh)
    in
    return result

  let active_pubkey_for_cycle ctxt pkh cycle =
    let open Lwt_result_wrap_syntax in
    (* FIXME-PA *)
    let*@ result =
      Delegate_consensus_key.active_pubkey_for_cycle
        ctxt
        (Implicit_account_repr.Forbidden.of_pkh pkh)
        (Cycle_repr.of_int32_exn (Int32.of_int cycle))
    in
    return result

  let pending_updates ctxt pkh =
    let open Lwt_result_wrap_syntax in
    (* FIXME-PA *)
    let*@ result =
      Delegate_consensus_key.pending_updates
        ctxt
        (Implicit_account_repr.Forbidden.of_pkh pkh)
    in
    return result

  let register_update ctxt pkh pk =
    let open Lwt_result_wrap_syntax in
    (* FIXME-PA *)
    let*@ result =
      Delegate_consensus_key.register_update
        ctxt
        (Implicit_account_repr.Forbidden.of_pkh pkh)
        pk
    in
    return result

  let activate ctxt ~new_cycle = Delegate_consensus_key.activate ctxt ~new_cycle
end

module Assert = struct
  include Assert

  let equal_pkh ~__LOC__ a b =
    Assert.equal
      ~loc:__LOC__
      Signature.Public_key_hash.equal
      "pkh"
      Signature.Public_key_hash.pp
      a
      b

  let equal_pk ~__LOC__ a b =
    Assert.equal
      ~loc:__LOC__
      Signature.Public_key.equal
      "pk"
      Signature.Public_key.pp
      a
      b

  let active_keys ~__LOC__ ctxt delegate l =
    List.iter_es
      (fun (c, pk) ->
        let open Lwt_result_syntax in
        let* active_pk =
          Consensus_key.active_pubkey_for_cycle ctxt delegate c
        in
        equal_pk ~__LOC__ active_pk.consensus_pk pk)
      l
end

let rec add_cycles ctxt n =
  let open Lwt_result_syntax in
  if n <= 0 then return ctxt
  else
    let current_level = Raw_context.current_level ctxt in
    let new_cycle = Cycle_repr.succ current_level.cycle in
    let*! ctxt = Consensus_key.activate ctxt ~new_cycle in
    let ctxt = Raw_context.Internal_for_tests.add_cycles ctxt 1 in
    add_cycles ctxt (n - 1)

let test_consensus_key_storage () =
  let open Lwt_result_syntax in
  let* ctxt, del1, del2 = create () in
  let a1 = Account.new_account () in
  let a2 = Account.new_account () in
  let consensus_key_activation_delay =
    Constants_storage.consensus_key_activation_delay ctxt
  in
  let* () = Assert.equal_int ~loc:__LOC__ consensus_key_activation_delay 3 in
  let* () =
    let* active_pkh = Consensus_key.active_key ctxt del1.pkh in
    Assert.equal_pkh ~__LOC__ active_pkh.consensus_pkh del1.pkh
  in
  let* () =
    let* active_pk = Consensus_key.active_pubkey ctxt del1.pkh in
    Assert.equal_pk ~__LOC__ active_pk.consensus_pk del1.pk
  in
  let* () =
    let* active_pk = Consensus_key.active_pubkey_for_cycle ctxt del1.pkh 3 in
    Assert.equal_pk ~__LOC__ active_pk.consensus_pk del1.pk
  in
  let* () =
    let*! err = Consensus_key.register_update ctxt del1.pkh del2.pk in
    Assert.proto_error ~loc:__LOC__ err (function
      | Delegate_consensus_key.Invalid_consensus_key_update_active
          (pkh, Consensus)
        when Signature.Public_key_hash.equal del2.pkh pkh ->
          true
      | _ -> false)
  in
  let* ctxt = Consensus_key.register_update ctxt del1.pkh a1.pk in
  let* () =
    let*! err = Consensus_key.register_update ctxt del1.pkh a1.pk in
    Assert.proto_error ~loc:__LOC__ err (function
      | Delegate_consensus_key.Invalid_consensus_key_update_noop c ->
          c = (Cycle_repr.of_int32_exn 4l, Consensus)
      | _ -> false)
  in
  let* () =
    let*! err = Consensus_key.register_update ctxt del2.pkh a1.pk in
    Assert.proto_error ~loc:__LOC__ err (function
      | Delegate_consensus_key.Invalid_consensus_key_update_active
          (pkh, Consensus)
        when Signature.Public_key_hash.equal a1.pkh pkh ->
          true
      | _ -> false)
  in
  let* () =
    let*! err = Consensus_key.register_update ctxt del2.pkh del1.pk in
    Assert.proto_error ~loc:__LOC__ err (function
      | Delegate_consensus_key.Invalid_consensus_key_update_another_delegate
          (pkh, Consensus)
        when Signature.Public_key_hash.equal del1.pkh pkh ->
          true
      | _ -> false)
  in
  let* () =
    Assert.active_keys
      ~__LOC__
      ctxt
      del1.pkh
      [
        (0, del1.pk);
        (1, del1.pk);
        (2, del1.pk);
        (3, del1.pk);
        (4, a1.pk);
        (5, a1.pk);
      ]
  in
  let* ctxt = add_cycles ctxt 1 in
  let* () =
    let* active_pkh = Consensus_key.active_key ctxt del1.pkh in
    Assert.equal_pkh ~__LOC__ active_pkh.consensus_pkh del1.pkh
  in
  let* () =
    let*! err = Consensus_key.register_update ctxt del1.pkh a1.pk in
    Assert.proto_error ~loc:__LOC__ err (function
      | Delegate_consensus_key.Invalid_consensus_key_update_noop c ->
          c = (Cycle_repr.of_int32_exn 4l, Consensus)
      | _ -> false)
  in
  let* ctxt = Consensus_key.register_update ctxt del1.pkh a2.pk in
  let* ctxt = Consensus_key.register_update ctxt del2.pkh a1.pk in
  let* ctxt = Consensus_key.register_update ctxt del2.pkh del2.pk in
  let* () =
    Assert.active_keys
      ~__LOC__
      ctxt
      del1.pkh
      [
        (1, del1.pk);
        (2, del1.pk);
        (3, del1.pk);
        (4, a1.pk);
        (5, a2.pk);
        (6, a2.pk);
      ]
  in
  let* ctxt = add_cycles ctxt 2 in
  let* () =
    let* active_pkh = Consensus_key.active_key ctxt del1.pkh in
    Assert.equal_pkh ~__LOC__ active_pkh.consensus_pkh del1.pkh
  in
  let* () =
    let*! err = Consensus_key.register_update ctxt del1.pkh a2.pk in
    Assert.proto_error ~loc:__LOC__ err (function
      | Delegate_consensus_key.Invalid_consensus_key_update_noop c ->
          c = (Cycle_repr.of_int32_exn 5l, Consensus)
      | _ -> false)
  in
  let* ctxt = Consensus_key.register_update ctxt del1.pkh a1.pk in
  let* () =
    Assert.active_keys
      ~__LOC__
      ctxt
      del1.pkh
      [(3, del1.pk); (4, a1.pk); (5, a2.pk); (6, a2.pk); (7, a1.pk); (8, a1.pk)]
  in
  let* ctxt = add_cycles ctxt 1 in
  let* () =
    let* active_pkh = Consensus_key.active_key ctxt del1.pkh in
    Assert.equal_pkh ~__LOC__ active_pkh.consensus_pkh a1.pkh
  in
  let* ctxt = add_cycles ctxt 1 in
  let* () =
    let* active_pkh = Consensus_key.active_key ctxt del1.pkh in
    Assert.equal_pkh ~__LOC__ active_pkh.consensus_pkh a2.pkh
  in
  let* ctxt = add_cycles ctxt 1 in
  let* () =
    let* active_pkh = Consensus_key.active_key ctxt del1.pkh in
    Assert.equal_pkh ~__LOC__ active_pkh.consensus_pkh a2.pkh
  in
  let* ctxt = add_cycles ctxt 1 in
  let* () =
    let* active_pkh = Consensus_key.active_key ctxt del1.pkh in
    Assert.equal_pkh ~__LOC__ active_pkh.consensus_pkh a1.pkh
  in
  return_unit

(* The companion key of a consensus key is a tz4 or a tz7 key. The
   encoding of [Raw_context.consensus_pk] (in the delegate sampler states)
   keeps, for no companion key and for a tz4 one, the binary and JSON
   encodings of the former [opt "companion_pk" Bls.Public_key.encoding], so
   that stored sampler states need no migration and RPC outputs do not
   change. A tz7 companion key has tag 8. *)
let test_consensus_pk_encoding_compatibility () =
  let open Lwt_result_syntax in
  let former_encoding =
    let open Data_encoding in
    obj3
      (req "consensus_pk" Signature.Public_key.encoding)
      (opt "delegate" Implicit_account_repr.encoding)
      (opt "companion_pk" Signature.Bls.Public_key.encoding)
  in
  let consensus = Account.new_account ~algo:Bls () in
  let delegate = Account.new_account () in
  let make companion_pk : Raw_context.consensus_pk =
    {
      delegate = Implicit_account_repr.Forbidden.of_pkh delegate.pkh;
      consensus_pk = consensus.pk;
      consensus_pkh = consensus.pkh;
      companion_pk;
      companion_pkh = Option.map Signature.Public_key.hash companion_pk;
    }
  in
  let check_like_former ~loc companion_pk former_companion =
    let v = make companion_pk in
    let former =
      ( consensus.pk,
        Some (Implicit_account_repr.Forbidden.of_pkh delegate.pkh),
        former_companion )
    in
    let* () =
      Assert.equal
        ~loc
        Bytes.equal
        "binary encoding"
        (fun ppf b -> Hex.pp ppf (Hex.of_bytes b))
        (Data_encoding.Binary.to_bytes_exn Raw_context.consensus_pk_encoding v)
        (Data_encoding.Binary.to_bytes_exn former_encoding former)
    in
    Assert.equal
      ~loc
      String.equal
      "JSON encoding"
      Format.pp_print_string
      (Data_encoding.Json.to_string
         (Data_encoding.Json.construct Raw_context.consensus_pk_encoding v))
      (Data_encoding.Json.to_string
         (Data_encoding.Json.construct former_encoding former))
  in
  let* () = check_like_former ~loc:__LOC__ None None in
  let tz4 = Account.new_account ~algo:Bls () in
  let tz4_pk = match tz4.pk with Bls pk -> pk | _ -> assert false in
  let* () = check_like_former ~loc:__LOC__ (Some tz4.pk) (Some tz4_pk) in
  let tz7 = Account.new_account ~algo:Bls48 () in
  let bytes =
    Data_encoding.Binary.to_bytes_exn
      Raw_context.consensus_pk_encoding
      (make (Some tz7.pk))
  in
  let decoded =
    Data_encoding.Binary.of_bytes_exn Raw_context.consensus_pk_encoding bytes
  in
  let json_decoded =
    Data_encoding.Json.destruct
      Raw_context.consensus_pk_encoding
      (Data_encoding.Json.construct
         Raw_context.consensus_pk_encoding
         (make (Some tz7.pk)))
  in
  let* () =
    Assert.equal
      ~loc:__LOC__
      (Option.equal Signature.Public_key.equal)
      "tz7 companion key, binary"
      (Format.pp_print_option Signature.Public_key.pp)
      decoded.companion_pk
      (Some tz7.pk)
  in
  Assert.equal
    ~loc:__LOC__
    (Option.equal Signature.Public_key.equal)
    "tz7 companion key, JSON"
    (Format.pp_print_option Signature.Public_key.pp)
    json_decoded.companion_pk
    (Some tz7.pk)

let tests =
  [
    Tztest.tztest "consensus_key_storage" `Quick test_consensus_key_storage;
    Tztest.tztest
      "consensus_pk encoding compatibility"
      `Quick
      test_consensus_pk_encoding_compatibility;
  ]

let () =
  Alcotest_lwt.run ~__FILE__ Protocol.name [("Delegate consensus key", tests)]
  |> Lwt_main.run
