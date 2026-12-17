(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>      *)
(*                                                                           *)
(*****************************************************************************)

(** Testing
    -------
    Component:    Stateful accounts — intra-batch ordering
    Invocation:   dune exec src/proto_027_PsVienna/lib_protocol/test/integration/operations/main.exe \
                  -- --file test_authenticator_same_block.ml
    Subject:      The signature of a batch is checked once, against the
                  keyring of its source before the batch. A source emits
                  at most one manager operation per block, so the case to
                  pin is a single batch with two contents:
                  - Content 1: a self-call to [%remove_key] of the
                    source's keyring, dropping a key K;
                  - Content 2: a self-transfer.
                  The batch is signed by K ([For_auth]). K is in the
                  keyring when the batch is validated, so the batch is
                  accepted; K is removed by Content 1, and Content 2
                  still applies.
*)

open Protocol
open Alpha_context

let test_intra_batch_remove_key_does_not_invalidate () =
  let open Lwt_result_wrap_syntax in
  let* blk, src_contract = Context.init1 ~consensus_threshold_size:0 () in
  let src_pkh =
    match src_contract with
    | Contract.Implicit pkh -> pkh
    | _ -> Stdlib.failwith "expected implicit bootstrap account"
  in
  (* Make bootstrap1 a stateful account: its authenticator lives at its
     address, and admin entrypoints target it directly. *)
  let* blk = Authenticator_helpers.upgrade blk src_contract in
  let* alpha_ctxt = Context.get_alpha_ctxt (B blk) in
  let*@ installed =
    Internal_for_authenticator_contract.is_installed alpha_ctxt src_pkh
  in
  let () =
    if not installed then
      Stdlib.failwith "expected bootstrap1 to have an installed authenticator"
  in
  (* Add a fresh sub-key K to bootstrap1's authenticator. *)
  let kK = Account.new_account ~algo:Signature.Ed25519 () in
  let add_param =
    Expr.from_string
      (Format.asprintf
         {|Pair "%s" "%s" "%s"|}
         "K"
         (Signature.Public_key.to_b58check kK.pk)
         (Signature.to_b58check
            (Authenticator_helpers.keyring_proof ~source:src_pkh kK)))
    |> Script.lazy_expr
  in
  let* op_add =
    Op.transaction
      ~entrypoint:(Entrypoint.of_string_strict_exn "add_key")
      ~parameters:add_param
      (B blk)
      src_contract
      src_contract
      Tez.zero
  in
  let* blk = Block.bake ~operation:op_add blk in
  (* [Op.transaction ~counter] takes the *current* on-chain counter;
     the helper bumps it via [Manager_counter.succ] internally to
     produce the operation's counter. So [counter_b = counter_start]
     yields op_b with counter [succ counter_start], and
     [counter_a = succ counter_start] yields op_a with counter [succ
     (succ counter_start)] — i.e. the two counters are sequential. *)
  let* counter_start = Context.Contract.counter (B blk) src_contract in
  let counter_b = counter_start in
  let counter_a = Manager_counter.succ counter_start in
  (* Build the two contents. Each [Op.transaction] returns a packed,
     default-signed op; we strip and recombine the contents below.
     The [counter] arguments must be sequential in the final batch. *)
  let remove_param = Expr.from_string {|"K"|} |> Script.lazy_expr in
  let* op_b =
    Op.transaction
      ~counter:counter_b
      ~entrypoint:(Entrypoint.of_string_strict_exn "remove_key")
      ~parameters:remove_param
      (B blk)
      src_contract
      src_contract
      Tez.zero
  in
  let* op_a =
    Op.transaction
      ~counter:counter_a
      (B blk)
      src_contract
      src_contract (* self-transfer *)
      Tez.one_mutez
  in
  (* Flatten the two single-content operations into a single
     [packed_contents_list] holding both contents. The default
     signatures from [Op.transaction] are about to be replaced. *)
  let to_contents
      {Alpha_context.protocol_data = Operation_data {contents; _}; _} =
    Operation.to_list (Contents_list contents)
  in
  let contents_pieces = to_contents op_b @ to_contents op_a in
  let*?@ combined_contents = Operation.of_list contents_pieces in
  (* Sign the combined two-content batch with [kK], as the key named "K"
     of the keyring, so that the protocol checks it against the "K" entry
     of the authenticator's pre-batch storage. *)
  let* final_op =
    Op.sign
      ~key_name:"K"
      (B blk)
      kK.sk
      (Context.branch (B blk))
      combined_contents
  in
  (* Bake including the single batch. Its [For_auth ("K", _)] signature
     is checked against the keyring before the batch, where K is
     registered: the batch is accepted. Apply runs Content 1 then
     Content 2: K is removed
     during Content 1, but the batch's signature was already validated
     for the whole batch, so Content 2 still applies. *)
  let* blk_after = Block.bake ~operation:final_op blk in
  (* Soundness: the authenticator's storage no longer contains the "K"
     entry (Content 1 applied), and bootstrap1's counter advanced by
     exactly two (Content 2 also applied). The keyring is stored at the
     address of the source ([Storage.Authenticator.Storage]). *)
  let* keyring =
    Authenticator_helpers.read_keyring (B blk_after) src_contract
  in
  let* () =
    if List.exists (fun (n, _pk) -> String.equal n "K") keyring then
      Stdlib.failwith
        (Format.asprintf
           "Expected \"K\" to be removed from the keyring but it is still \
            enrolled (keyring has %d entries)"
           (List.length keyring))
    else return_unit
  in
  let* counter_after = Context.Contract.counter (B blk_after) src_contract in
  let expected = Manager_counter.succ counter_a in
  Assert.equal
    ~loc:__LOC__
    Manager_counter.( = )
    "Expected counter to advance by exactly two"
    Manager_counter.pp
    counter_after
    expected

let tests =
  [
    Tztest.tztest
      "snapshot rule: intra-batch %remove_key does not invalidate the \
       For_auth-signed batch"
      `Quick
      test_intra_batch_remove_key_does_not_invalidate;
  ]

let () =
  Alcotest_lwt.run
    ~__FILE__
    Protocol.name
    [("stateful accounts: intra-batch ordering", tests)]
  |> Lwt_main.run
