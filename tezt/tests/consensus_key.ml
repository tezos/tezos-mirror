(*****************************************************************************)
(*                                                                           *)
(* Open Source License                                                       *)
(* Copyright (c) 2022 G.B. Fefe <g.b.fefe@protonmail.com>                    *)
(* Copyright (c) 2022 Nomadic Labs <contact@nomadic-labs.com>                *)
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

(* Testing
   -------
   Component:    Baker
   Invocation:   dune exec tezt/tests/main.exe -- --file consensus_key.ml
   Subject:      Test the operation `Update_consensus_key` and its effects
                 on the baker.
*)

let team = Tag.layer1

let hooks =
  let replacements =
    ("edsig\\w{94}", "[SIGNATURE]")
    :: ("BLsig\\w{137}", "[BLS_SIGNATURE]")
    :: ("BLpk\\w{72}", "[BLS_PUBLIC_KEY]")
    :: Tezos_regression.replacements
  in
  Tezos_regression.hooks_custom
    ~replace_variables:(fun s ->
      Tezos_regression.replace_variables ~replacements s)
    ()

let blocks_per_cycle = 4

let consensus_rights_delay = 1

module Helpers = struct
  let level_type : RPC.level Check.typ =
    Check.convert
      (fun RPC.
             {level; level_position; cycle; cycle_position; expected_commitment}
         -> (level, level_position, cycle, cycle_position, expected_commitment))
      Check.(tuple5 int int int int bool)

  let get_current_level client =
    Client.RPC.call client @@ RPC.get_chain_block_helper_current_level ()

  let check_current_level client expected_level =
    let* level = get_current_level client in
    Check.((level = expected_level) level_type)
      ~error_msg:"expected current_period = %R, got %L" ;
    unit

  let bake_n_cycles ?keys n client =
    let rec loop n =
      if n = 0 then unit
      else
        let* () = Client.bake_for_and_wait ?keys client in
        loop (n - 1)
    in
    let* current_level = get_current_level client in
    let current_level = current_level.level in
    let nb_baked_blocks_in_cycle = current_level mod blocks_per_cycle in
    let nb_blocks_to_bake = (n * blocks_per_cycle) - nb_baked_blocks_in_cycle in
    Log.info
      "Bake past %d cycles (from level %d to %d)"
      n
      current_level
      (current_level + nb_blocks_to_bake) ;
    loop nb_blocks_to_bake
end

open Helpers

(* FIXME: https://gitlab.com/tezos/tezos/-/issues/4243
   Instead of [~expect_failure:true], the helpers should take a
   function that identifies which error should happen, to avoid the
   tests succeeding for wrong reasons. *)

(* The [Drain_delegate] operation only exists up to protocol 026. *)
let drain_delegate_max_protocol = 026

let drain_delegate_supported protocol =
  Protocol.number protocol <= drain_delegate_max_protocol

(* [when_drain_delegate_supported protocol f] runs [f] if [protocol] has
   the [Drain_delegate] operation, and does nothing otherwise. *)
let when_drain_delegate_supported protocol f =
  if drain_delegate_supported protocol then f () else unit

let test_update_consensus_key =
  Protocol.register_regression_test
    ~__FILE__
    ~title:"update consensus key"
    ~tags:[team; "consensus_key"]
  @@ fun protocol ->
  let parameters =
    (* we update paramaters for faster testing: no need to wait
       5 cycles for the consensus key to activate. *)
    [
      (["blocks_per_cycle"], `Int blocks_per_cycle);
      (["nonce_revelation_threshold"], `Int 2);
    ]
    |> Protocol.parameters_with_custom_consensus_rights_delay
         ~protocol
         ~consensus_rights_delay
  in
  let* parameter_file =
    Protocol.write_parameter_file ~base:(Right (protocol, None)) parameters
  in
  let* _, client =
    Client.init_with_protocol ~parameter_file ~protocol `Client ()
  in
  let* key_a = Client.gen_and_show_keys ~alias:"tezt_1" client in
  let* key_b = Client.gen_and_show_keys ~alias:"tezt_2" client in
  let* key_c = Client.gen_and_show_keys ~alias:"tezt_3" client in
  let* key_bls =
    Client.gen_and_show_keys ~alias:"tezt_4" ~sig_alg:"bls" client
  in
  let* destination = Client.gen_and_show_keys client ~alias:"tezt_5" in

  let* () =
    Client.transfer
      ~burn_cap:Tez.one
      ~amount:(Tez.of_int 1_000_000)
      ~giver:Constant.bootstrap1.alias
      ~receiver:key_b.alias
      client
  in
  let* () =
    Client.transfer
      ~burn_cap:Tez.one
      ~amount:(Tez.of_int 1_000_000)
      ~giver:Constant.bootstrap2.alias
      ~receiver:key_c.alias
      client
  in
  let* () =
    Client.transfer
      ~burn_cap:Tez.one
      ~amount:(Tez.of_int 1)
      ~giver:Constant.bootstrap4.alias
      ~receiver:destination.alias
      client
  in
  let* () = Client.bake_for_and_wait client in

  Log.info
    "Invalid update: changing the consensus key of an unregistered delegate" ;
  let* () =
    Client.update_consensus_key
      ~expect_failure:true
      ~src:key_b.alias
      ~pk:Constant.bootstrap1.alias
      client
  in
  Log.info "Invalid update: changing the consensus key to its actual value" ;
  let* () =
    Client.update_consensus_key
      ~expect_failure:true
      ~src:Constant.bootstrap1.alias
      ~pk:Constant.bootstrap1.alias
      client
  in
  Log.info
    "Invalid update: changing the consensus key to an active consensus key \
     (bootstrap)" ;
  let* () =
    Client.update_consensus_key
      ~expect_failure:true
      ~src:Constant.bootstrap2.alias
      ~pk:Constant.bootstrap1.alias
      client
  in
  let* () =
    Log.info "Valid update: changing the consensus key to a BLS key." ;
    Client.update_consensus_key
      ~hooks
      ~expect_failure:false
      ~src:Constant.bootstrap5.alias
      ~pk:key_bls.alias
      client
  in

  Log.info "Trying a valid consensus key update." ;
  let* () =
    Client.update_consensus_key
      ~hooks
      ~src:Constant.bootstrap1.alias
      ~pk:key_a.alias
      client
  in
  let* () = Client.bake_for_and_wait client in

  Log.info
    "Invalid update: changing the consensus key to an active consensus key \
     (set)" ;
  let* () =
    Client.update_consensus_key
      ~expect_failure:true
      ~src:Constant.bootstrap2.alias
      ~pk:key_a.alias
      client
  in

  Log.info "Register a delegate with a consensus key." ;
  let* () = Client.register_key ~consensus:key_c.alias key_b.alias client in
  let* () = Client.bake_for_and_wait client in

  Log.info "Add stake for `key_b` so that `key_c` can bake later on." ;
  let* () =
    Client.transfer
      ~entrypoint:"stake"
      ~burn_cap:Tez.one
      ~amount:(Tez.of_int 500_000)
      ~giver:key_b.alias
      ~receiver:key_b.alias
      client
  in

  Log.info "Bake until the end of the next cycle with bootstrap1..." ;
  let* () =
    bake_n_cycles
      consensus_rights_delay
      ~keys:[Constant.bootstrap1.alias]
      client
  in

  Log.info "Bootstrap1 should not be able to bake anymore..." ;
  let* () =
    Client.bake_for
      ~expect_failure:true
      ~keys:[Constant.bootstrap1.alias]
      client
  in

  Log.info "`key_c` cannot bake yet." ;
  let* () = Client.bake_for ~expect_failure:true ~keys:[key_c.alias] client in

  Log.info "... while `key_a` is able to bake." ;
  let* () = Client.bake_for_and_wait ~keys:[key_a.alias] client in

  Log.info "Bake until the end of the next cycle, again." ;
  let* () =
    bake_n_cycles
      consensus_rights_delay
      ~keys:[Constant.bootstrap2.alias]
      client
  in

  Log.info "`key_c` is now able to bake as well." ;
  let* () = Client.bake_for_and_wait ~keys:[key_c.alias] client in

  Log.info "Switch back to the initial consensus key." ;
  let* () =
    Client.update_consensus_key
      ~hooks
      ~src:Constant.bootstrap1.alias
      ~pk:Constant.bootstrap1.alias
      client
  in
  let* () =
    Client.update_consensus_key ~src:key_b.alias ~pk:key_b.alias client
  in

  Log.info "Bake until the end of the next cycle..." ;
  let* () =
    bake_n_cycles (consensus_rights_delay + 1) ~keys:[key_a.alias] client
  in

  Log.info "We are not able to bake with `key_a` nor `key_c` anymore..." ;
  let* () = Client.bake_for ~expect_failure:true ~keys:[key_a.alias] client in
  let* () = Client.bake_for ~expect_failure:true ~keys:[key_c.alias] client in

  Log.info "... but are able to bake again with `bootstrap1` and `key_b`..." ;
  let* () = Client.bake_for_and_wait ~keys:[Constant.bootstrap1.alias] client in
  let* () = Client.bake_for_and_wait ~keys:[key_b.alias] client in

  Log.info
    "Update the consensus key of bootstrap3 and bootstrap4 to `key_a` and \
     `key_c`, respectively..." ;
  let* () =
    Client.update_consensus_key
      ~hooks
      ~src:Constant.bootstrap3.alias
      ~pk:key_a.alias
      client
  in
  let* () =
    Client.update_consensus_key
      ~hooks
      ~src:Constant.bootstrap4.alias
      ~pk:key_c.alias
      client
  in

  Log.info "Bake until the end of the next cycle..." ;
  let* () =
    bake_n_cycles
      (consensus_rights_delay + 1)
      ~keys:[Constant.bootstrap1.alias]
      client
  in

  when_drain_delegate_supported protocol @@ fun () ->
  Log.info "Invalid drain: unregistered delegate." ;
  let* () =
    Client.drain_delegate
      ~expect_failure:true
      ~delegate:destination.alias
      ~consensus_key:destination.alias
      ~destination:destination.alias
      client
  in

  Log.info "Invalid drain: bootstrap2 is has no custom consensus key." ;
  let* () =
    Client.drain_delegate
      ~expect_failure:true
      ~delegate:Constant.bootstrap2.alias
      ~consensus_key:Constant.bootstrap2.alias
      ~destination:destination.alias
      client
  in

  Log.info "Invalid drain: bootstrap2 is not the consensus key for bootstrap1." ;
  let* () =
    Client.drain_delegate
      ~expect_failure:true
      ~delegate:Constant.bootstrap1.alias
      ~consensus_key:Constant.bootstrap2.alias
      ~destination:destination.alias
      client
  in

  Log.info "Invalid drain: cannot drain to itself." ;
  let* () =
    Client.drain_delegate
      ~expect_failure:true
      ~delegate:Constant.bootstrap4.alias
      ~consensus_key:key_c.alias
      ~destination:Constant.bootstrap4.alias
      client
  in

  Log.info "Invalid drain: there is nothing drain to itself." ;
  let* () =
    let delegate = Constant.bootstrap4.alias in
    let* balance = Client.get_balance_for ~account:delegate client in
    let* () =
      Client.transfer
        ~fee:Tez.zero
        ~amount:balance
        ~giver:delegate
        ~receiver:key_c.alias
        client
    in
    let* () = Client.bake_for_and_wait client in
    Client.drain_delegate
      ~expect_failure:true
      ~delegate:Constant.bootstrap4.alias
      ~consensus_key:key_c.alias
      ~destination:Constant.bootstrap4.alias
      client
  in

  Log.info "Inject a valid drain..." ;
  let* () =
    Client.drain_delegate
      ~hooks
      ~delegate:Constant.bootstrap4.alias
      ~consensus_key:key_c.alias
      ~destination:destination.alias
      client
  in
  Log.info
    "Check that after a drain, the mempool rejects a manager operation from \
     the same manager (without a recommended fee to make the injection \
     succeed, since no possible fees would allow it)" ;
  let* (`OpHash _) =
    let* op =
      Operation.Manager.mk_single_transfer
        ~source:Constant.bootstrap4
        ~dest:Constant.bootstrap5
        client
    in
    Operation.inject ~error:Operation.conflict_error_no_possible_fee op client
  in
  Log.info "Bake and check the effects of the valid drain..." ;
  let* old_balance = Client.get_balance_for ~account:destination.alias client in
  let* () = Client.bake_for_and_wait ~keys:[Constant.bootstrap1.alias] client in
  let* new_balance4 =
    Client.get_balance_for ~account:Constant.bootstrap4.alias client
  in
  Check.(new_balance4 = Tez.zero)
    Tez.typ
    ~error_msg:"Drained account should be empty but its balance is %L." ;
  let* new_balance = Client.get_balance_for ~account:destination.alias client in
  Check.(old_balance < new_balance)
    Tez.typ
    ~error_msg:"Destination account of the drain has not been credited." ;

  Log.info
    "Check that a drain replaces a manager operation from the same delegate..." ;
  let* () =
    Client.transfer
      ~burn_cap:Tez.one
      ~amount:(Tez.of_int 1)
      ~giver:Constant.bootstrap3.alias
      ~receiver:Constant.bootstrap5.alias
      client
  in
  let* () =
    Client.drain_delegate
      ~hooks
      ~delegate:Constant.bootstrap3.alias
      ~consensus_key:key_a.alias
      ~destination:destination.alias
      client
  in
  let* () =
    let* json =
      RPC.get_chain_mempool_pending_operations () |> Client.RPC.call client
    in
    let replaced_op = JSON.(json |-> "branch_delayed" |> geti 0) in
    let replaced_op_kind =
      JSON.(replaced_op |-> "contents" |> geti 0 |-> "kind" |> as_string)
    in
    Check.((replaced_op_kind = "transaction") string)
      ~error_msg:
        "Expected the replaced transaction to be in the branch_delayed pool, \
         but instead found %L." ;
    let replaced_op_err =
      JSON.(replaced_op |-> "error" |> geti 0 |-> "id" |> as_string)
    in
    Check.((replaced_op_err = "prevalidation.operation_replacement") string)
      ~error_msg:
        "The replaced transaction has an unexpected error (expected %R, got \
         %L)." ;
    Lwt.return_unit
  in
  let* old_balance = Client.get_balance_for ~account:destination.alias client in
  let* old_balance5 =
    Client.get_balance_for ~account:Constant.bootstrap5.alias client
  in
  let* () = Client.bake_for_and_wait ~keys:[Constant.bootstrap1.alias] client in
  let* new_balance3 =
    Client.get_balance_for ~account:Constant.bootstrap3.alias client
  in
  Check.(new_balance3 = Tez.zero)
    Tez.typ
    ~error_msg:"Drained account should be empty but its balance is %L." ;
  let* new_balance = Client.get_balance_for ~account:destination.alias client in
  Check.(old_balance < new_balance)
    Tez.typ
    ~error_msg:"Destination account of the drain has not been credited." ;
  let* new_balance5 =
    Client.get_balance_for ~account:Constant.bootstrap5.alias client
  in
  Check.(old_balance5 = new_balance5)
    Tez.typ
    ~error_msg:"Destination of the transaction has been credited." ;

  unit

let update_consensus_key ?(expect_failure = false)
    ?(baker = Constant.bootstrap1.alias) ~(src : Account.key)
    ~(consensus_key : Account.key) client =
  Log.info "Set consensus_key of %s to %s" src.alias consensus_key.alias ;
  let* () =
    Client.update_consensus_key
      ~hooks
      ~expect_failure
      ~src:src.alias
      ~pk:consensus_key.alias
      client
  in
  let* _ =
    Client.RPC.call ~hooks client
    @@ RPC.get_chain_block_context_delegate src.public_key_hash
  in
  let* () = Client.bake_for_and_wait ~keys:[baker] client in
  let* _ =
    Client.RPC.call ~hooks client
    @@ RPC.get_chain_block_context_delegate src.public_key_hash
  in
  let* () = bake_n_cycles (consensus_rights_delay + 1) client in
  let* _ =
    Client.RPC.call ~hooks client
    @@ RPC.get_chain_block_context_delegate src.public_key_hash
  in
  unit

let test_consensus_key_update ?(expect_failure = false)
    ?(baker = Constant.bootstrap1.alias) ~(src : Account.key)
    ~(consensus_key : Account.key) client =
  (* Update the consensus key and go past [consensus_rights_delay + 1] *)
  let* () =
    update_consensus_key ~expect_failure ~baker ~src ~consensus_key client
  in
  (* Check that one can bake with the updated consensus key *)
  let* () = Client.bake_for_and_wait ~keys:[consensus_key.alias] client in
  unit

let drain_delegate ~delegate ~consensus_key ~destination
    ?(expect_failure = false) ?(baker = Constant.bootstrap1.alias) client =
  let* () =
    Client.drain_delegate
      ~hooks
      ~expect_failure
      ~delegate
      ~consensus_key
      ~destination
      client
  in
  Client.bake_for_and_wait ~keys:[baker] client

type consensus_key = {
  active_consensus_key : string;
  (* Pending consensus keys per cycle *)
  pending_consensus_keys : (int * string) list;
}

let consensus_key_typ : consensus_key Check.typ =
  Check.(
    convert
      (fun {active_consensus_key; pending_consensus_keys} ->
        (active_consensus_key, pending_consensus_keys))
      (tuple2 string (list (tuple2 int string))))

let get_consensus_key client (delegate : Account.key) : consensus_key Lwt.t =
  let* json =
    Client.RPC.call client
    @@ RPC.get_chain_block_context_delegate_consensus_key
         delegate.public_key_hash
  in
  return
    JSON.
      {
        active_consensus_key = json |-> "active" |-> "pkh" |> as_string;
        pending_consensus_keys =
          json |-> "pendings" |> as_list
          |> List.map (fun pending_key ->
                 ( pending_key |-> "cycle" |> as_int,
                   pending_key |-> "pkh" |> as_string ));
      }

let check_consensus_key ~__LOC__ delegate ?(expected_active = delegate)
    ?(expected_pending = []) client =
  let* consensus_key = get_consensus_key client delegate in
  let expected_consensus_key =
    {
      active_consensus_key = expected_active.public_key_hash;
      pending_consensus_keys =
        List.map
          (fun (cycle, (account : Account.key)) ->
            (cycle, account.public_key_hash))
          expected_pending;
    }
  in
  Check.(
    (consensus_key = expected_consensus_key)
      consensus_key_typ
      ~__LOC__
      ~error_msg:"Expected %R, got %L") ;
  unit

let register_key_as_delegate ?(expect_failure = false)
    ?(baker = Constant.bootstrap1.alias) ~(owner : Account.key)
    ~(consensus_key : Account.key) ~(companion_key : Account.key) ~protocol
    client =
  let* _ =
    Client.RPC.call ~hooks client
    @@ RPC.get_chain_block_context_contract ~id:consensus_key.public_key_hash ()
  in
  let* () =
    if Protocol.(number protocol >= 023) then
      Client.register_key
        ~hooks
        ~expect_failure
        ~consensus:consensus_key.alias
        ~companion:companion_key.alias
        owner.alias
        client
    else
      Client.register_key
        ~hooks
        ~expect_failure
        ~consensus:consensus_key.alias
        owner.alias
        client
  in
  let* () = Client.bake_for_and_wait ~keys:[baker] client in
  let* _ =
    Client.RPC.call ~hooks client
    @@ RPC.get_chain_block_context_delegate owner.public_key_hash
  in
  let* _ =
    Client.RPC.call ~hooks client
    @@ RPC.get_chain_block_context_contract ~id:consensus_key.public_key_hash ()
  in

  Log.info "Add stake for `owner` so that `consensus_key` can bake later on." ;
  let* () =
    Client.transfer
      ~entrypoint:"stake"
      ~burn_cap:Tez.one
      ~amount:(Tez.of_int 500_000)
      ~giver:owner.alias
      ~receiver:owner.alias
      client
  in

  (* Wait for consensus key to be active *)
  let* () = bake_n_cycles (consensus_rights_delay + 1) client in
  let* _ =
    Client.RPC.call ~hooks client
    @@ RPC.get_chain_block_context_delegate owner.public_key_hash
  in
  (* Wait for consensus key to have rights *)
  let* () = bake_n_cycles 1 client in
  unit

let transfer ?hooks ?(expect_failure = false)
    ?(baker = Constant.bootstrap1.alias) ~source ~destination ~amount client =
  let* () =
    Client.transfer
      ?hooks
      ~expect_failure
      ~burn_cap:Tez.one
      ~giver:source
      ~receiver:destination
      ~amount
      client
  in
  Client.bake_for_and_wait ~keys:[baker] client

let register ?(regression = true) ?supports title test =
  Protocol.(if regression then register_regression_test else register_test)
    ~__FILE__
    ~title
    ~tags:[team; "consensus_key"]
    ?supports
  @@ fun protocol ->
  let parameters =
    (* we update paramaters for faster testing: no need to wait
       5 cycles for the consensus key to activate. *)
    [
      (["blocks_per_cycle"], `Int blocks_per_cycle);
      (["nonce_revelation_threshold"], `Int 2);
    ]
    |> Protocol.parameters_with_custom_consensus_rights_delay
         ~protocol
         ~consensus_rights_delay
  in
  let* parameter_file =
    Protocol.write_parameter_file ~base:(Right (protocol, None)) parameters
  in
  let* _, client =
    Client.init_with_protocol ~parameter_file ~protocol `Client ()
  in
  let baker_0 = Constant.bootstrap1 in
  let baker_1 = Constant.bootstrap2 in
  let* account_0 = Client.gen_and_show_keys ~alias:"dummy_account_0" client in
  let* account_1 = Client.gen_and_show_keys ~alias:"dummy_account_1" client in
  let* account_2 =
    Client.gen_and_show_keys ~alias:"dummy_account_2" ~sig_alg:"bls" client
  in
  test protocol client baker_0 baker_1 account_0 account_1 account_2

let test_register_delegate_with_consensus_key ?(expect_failure = false)
    ?(baker = Constant.bootstrap1.alias) ~(new_delegate : Account.key)
    ~(new_consensus_key : Account.key) ~(new_companion_key : Account.key)
    ~protocol client =
  let* () =
    transfer
      ~source:baker
      ~destination:new_delegate.alias
      ~amount:(Tez.of_int 1_000_000)
      ~baker
      client
  in
  let* () =
    register_key_as_delegate
      ~expect_failure
      ~owner:new_delegate
      ~consensus_key:new_consensus_key
      ~companion_key:new_companion_key
      ~baker
      ~protocol
      client
  in

  (* Check that one can bake with the consensus key *)
  let* () = Client.bake_for_and_wait ~keys:[new_consensus_key.alias] client in
  unit

(* Like [register_key_as_delegate] this function registers [owner] as a delegate,
   sets its consensus key to [consensus_key] and bakes until the
   consensus_key takes effect. Unlike [register_key_as_delegate], this
   does not store a regression trace. Instead, it [Check]s that the new
   consensus key is as expected. *)
let register_key_as_delegate_no_reg ?(baker = Constant.bootstrap1.alias)
    ~(owner : Account.key) ~(consensus_key : Account.key)
    ~(companion_key : Account.key) ~protocol client =
  let* () =
    if Protocol.(number protocol >= 023) then
      Client.register_key
        ~consensus:consensus_key.alias
        ~companion:companion_key.alias
        owner.alias
        client
    else Client.register_key ~consensus:consensus_key.alias owner.alias client
  in
  let* level_information = Helpers.get_current_level client in
  let* () = Client.bake_for_and_wait ~keys:[baker] client in
  let* () =
    check_consensus_key
      ~__LOC__
      owner
      ~expected_pending:
        [(level_information.cycle + consensus_rights_delay + 1, consensus_key)]
      client
  in

  Log.info "Add stake for `owner` so that `consensus_key` can bake later on." ;
  let* () =
    Client.transfer
      ~entrypoint:"stake"
      ~burn_cap:Tez.one
      ~amount:(Tez.of_int 500_000)
      ~giver:owner.alias
      ~receiver:owner.alias
      client
  in

  (* Wait for consensus key to be active *)
  let* () = bake_n_cycles (consensus_rights_delay + 1) client in
  let* () =
    check_consensus_key ~__LOC__ owner ~expected_active:consensus_key client
  in
  unit

(* Like [update_consensus_key] this function updates the consensus key
   of [src] to [consensus_key] and bakes until the new [consensus_key]
   takes effect. Unlike [update_consensus_key] this does does not
   store a regression trace. Instead, it [Check]s that the new
   consensus key is as expected. *)
let update_consensus_key_no_reg ?(baker = Constant.bootstrap1.alias)
    ~(src : Account.key) ~(consensus_key : Account.key) ~expected_active client
    =
  let* () =
    Client.update_consensus_key ~src:src.alias ~pk:consensus_key.alias client
  in
  let* level_information = Helpers.get_current_level client in
  let* () = Client.bake_for_and_wait ~keys:[baker] client in
  let* () =
    check_consensus_key
      ~__LOC__
      src
      ~expected_active
      ~expected_pending:
        [(level_information.cycle + consensus_rights_delay + 1, consensus_key)]
      client
  in
  let* () = bake_n_cycles (consensus_rights_delay + 1) client in
  check_consensus_key
    ~__LOC__
    consensus_key
    ~expected_active:consensus_key
    client

let test_revert_to_unique_consensus_key ?(baker = Constant.bootstrap1.alias)
    ~(new_delegate : Account.key) ~(new_consensus_key : Account.key)
    ~(new_companion_key : Account.key) ~protocol client =
  (* Set a new consensus key *)
  Log.info "Transfer 1_000_000 tez from baker to new_delegate" ;
  let* () =
    transfer
      ~source:baker
      ~destination:new_delegate.alias
      ~amount:(Tez.of_int 1_000_000)
      ~baker
      client
  in
  let* () =
    Log.info "Register as delegate with consensus key" ;
    register_key_as_delegate_no_reg
      ~owner:new_delegate
      ~consensus_key:new_consensus_key
      ~companion_key:new_companion_key
      ~baker
      ~protocol
      client
  in
  let* () = Client.bake_for_and_wait client in

  let* () =
    Log.info "Check that the new consensus key can bake" ;
    Client.bake_for_and_wait ~keys:[new_consensus_key.alias] client
  in
  let* () =
    Log.info "Revert the consensus key" ;
    update_consensus_key_no_reg
      ~src:new_delegate
      ~consensus_key:new_delegate
      ~expected_active:new_consensus_key
      client
  in
  let* () =
    Log.info "Check that the new delegate can bake" ;
    Client.bake_for_and_wait ~keys:[new_delegate.alias] client
  in
  unit

let test_drain_delegate_1 ?(baker = Constant.bootstrap1.alias)
    ~(delegate : Account.key) ~(consensus : Account.key)
    ~(destination : Account.key) ~protocol client =
  let* () =
    update_consensus_key ~baker ~src:delegate ~consensus_key:consensus client
  in
  let* _ =
    Client.RPC.call ~hooks client
    @@ RPC.get_chain_block_context_delegate delegate.public_key_hash
  in
  let* _ =
    Client.RPC.call ~hooks client
    @@ RPC.get_chain_block_context_contract_balance
         ~id:delegate.public_key_hash
         ()
  in
  let* _ =
    Client.RPC.call ~hooks client
    @@ RPC.get_chain_block_context_contract_balance
         ~id:consensus.public_key_hash
         ()
  in
  let* _ =
    Client.RPC.call ~hooks client
    @@ RPC.get_chain_block_context_contract_balance
         ~id:destination.public_key_hash
         ()
  in
  (* Goto beginning of cycle to ensure a baking slot is available *)
  let* () =
    drain_delegate
      ~delegate:delegate.alias
      ~consensus_key:consensus.alias
      ~destination:destination.alias
      ~baker:consensus.alias
        (* In case delegate = baker, use the consensus key updated above *)
      client
  in
  let* _ =
    if Protocol.number protocol >= 024 then
      Lwt.map ignore
      @@ Client.RPC.call ~hooks client
      @@ RPC.get_baking_power_distribution_for_current_cycle ()
    else return ()
  in
  let* _ =
    Client.RPC.call ~hooks client
    @@ RPC.get_chain_block_context_delegate delegate.public_key_hash
  in
  let* _ =
    Client.RPC.call ~hooks client
    @@ RPC.get_chain_block_context_contract_balance
         ~id:delegate.public_key_hash
         ()
  in
  let* _ =
    Client.RPC.call ~hooks client
    @@ RPC.get_chain_block_context_contract_balance
         ~id:consensus.public_key_hash
         ()
  in
  let* _ =
    Client.RPC.call ~hooks client
    @@ RPC.get_chain_block_context_contract_balance
         ~id:destination.public_key_hash
         ()
  in
  unit

let test_update_consensus_key_with_external_pop =
  Protocol.register_regression_test
    ~__FILE__
    ~title:"update consensus key with external pop"
    ~tags:[team; "consensus_key"; "pop"]
    ~supports:(Protocol.From_protocol 023)
  @@ fun protocol ->
  let* node, client = Client.init_with_protocol ~protocol `Client () in
  let delegate = Constant.bootstrap1 in
  (* gen keys consensus_key -s bls *)
  (* set consensus key for delegate to consensus_key *)
  Log.info
    "Init second client, generate a BLS consensus key and its proof of \
     possession" ;
  let* client2 = Client.init ~endpoint:(Node node) () in
  let* consensus_key_bls =
    Client.gen_and_show_keys ~alias:"consensus_key" ~sig_alg:"bls" client2
  in
  let* consensus_key_pop =
    Client.create_consensus_key_pop
      ~protocol
      ~signer:consensus_key_bls.alias
      ~delegate:delegate.public_key_hash
      client2
  in

  Log.info "Import the key on the first client" ;
  let* () =
    Client.import_public_key
      ~alias:"consensus_key"
      ~public_key:consensus_key_bls.public_key
      client
  in
  Log.info "Updating consensus key without secret key nor proof of possession" ;
  let* () =
    Client.update_consensus_key
      ~hooks
      ~src:delegate.alias
      ~pk:consensus_key_bls.alias
      ~expect_failure:true
      client
  in
  Log.info "Updating consensus key with BLS proof of possession" ;
  let* () =
    Client.update_consensus_key
      ~hooks
      ~src:delegate.alias
      ~pk:consensus_key_bls.alias
      ~consensus_key_pop
      client
  in
  unit

(* A node and a client for the tests of proofs of possession of consensus
   keys, with an activation delay of [consensus_rights_delay]. *)
let init_for_consensus_key_proofs protocol =
  let parameters =
    [
      (["blocks_per_cycle"], `Int blocks_per_cycle);
      (["nonce_revelation_threshold"], `Int 2);
    ]
    |> Protocol.parameters_with_custom_consensus_rights_delay
         ~protocol
         ~consensus_rights_delay
  in
  let* parameter_file =
    Protocol.write_parameter_file ~base:(Right (protocol, None)) parameters
  in
  let* _node, client =
    Client.init_with_protocol ~parameter_file ~protocol `Client ()
  in
  return client

(* Check that the head was baked by [delegate] with its consensus key
   [key]. *)
let check_baker ~__LOC__ client ~(delegate : Account.key) ~(key : Account.key) =
  let* metadata =
    Client.RPC.call client @@ RPC.get_chain_block_metadata_raw ()
  in
  Check.(
    (JSON.(metadata |-> "baker" |> as_string) = delegate.public_key_hash)
      string
      ~__LOC__)
    ~error_msg:"Expected the block to be baked by %R, got %L" ;
  Check.(
    (JSON.(metadata |-> "baker_consensus_key" |> as_string)
    = key.public_key_hash)
      string
      ~__LOC__)
    ~error_msg:"Expected the block to be signed by %R, got %L" ;
  unit

(* The error of an update of the key of the given [kind] ("consensus" or
   "companion") of [src] to [public_key] with an incorrect proof. *)
let incorrect_proof_error ~kind ~public_key ~(src : Account.key) =
  rex
    (String.concat
       "\\s+"
       (String.split_on_char
          ' '
          (sf
             "Update to the %s key %s from %s contains an incorrect proof of \
              possession"
             kind
             public_key
             src.public_key_hash)))

(* A delegate cannot take the public key of another account as its consensus
   or companion key, since it cannot prove that it owns the key; the owners
   of the keys then register as delegates with them. The protocol tests cover
   the other wrong proofs. *)
let test_consensus_key_squat_is_refused =
  Protocol.register_test
    ~__FILE__
    ~title:"consensus key squat is refused"
    ~tags:[team; "consensus_key"; "pop"; "squat"]
    ~supports:
      (Protocol.Between_protocols
         ( Client.consensus_key_proof_protocol,
           Client.consensus_key_proof_protocol ))
  @@ fun protocol ->
  let* client = init_for_consensus_key_proofs protocol in
  let mallory = Constant.bootstrap2 in
  let* alice = Client.gen_and_show_keys ~alias:"alice" client in
  let* bob = Client.gen_and_show_keys ~alias:"bob" ~sig_alg:"bls" client in
  let* () =
    Lwt_list.iter_s
      (fun ((giver : Account.key), (receiver : Account.key)) ->
        Client.transfer
          ~burn_cap:Tez.one
          ~amount:(Tez.of_int 1_000_000)
          ~giver:giver.alias
          ~receiver:receiver.alias
          client)
      [(Constant.bootstrap3, alice); (Constant.bootstrap4, bob)]
  in
  let* () = Client.bake_for_and_wait client in
  let* () = Client.reveal ~src:bob.alias client |> Runnable.run in
  let* () = Client.bake_for_and_wait client in

  Log.info "Squat without proof: the operation is refused at injection." ;
  let* (`OpHash _) =
    Operation.Manager.(
      inject
        ~error:(rex "should contain a proof of\\s+possession")
        [
          make ~source:mallory
          @@ update_consensus_key ~public_key:alice.public_key ();
        ]
        client)
  in

  Log.info
    "Squat of the tz4 key of Bob with the proof of possession of his Reveal." ;
  (* The proof of a Reveal is a deterministic BLS proof over the public key
     alone: this is the proof that the Reveal of Bob above carried. *)
  let reveal_pop =
    match Operation.Manager.create_proof_of_possession ~signer:bob with
    | Some pop -> pop
    | None -> Test.fail "Expected a proof of possession for a tz4 key"
  in
  let* () =
    Client.spawn_update_consensus_key
      ~src:mallory.alias
      ~pk:bob.alias
      ~consensus_key_pop:reveal_pop
      client
    |> Process.check_error
         ~msg:
           (incorrect_proof_error
              ~kind:"consensus"
              ~public_key:bob.public_key
              ~src:mallory)
  in
  let* () =
    Client.spawn_update_companion_key
      ~src:mallory.alias
      ~pk:bob.alias
      ~companion_key_pop:reveal_pop
      client
    |> Process.check_error
         ~msg:
           (incorrect_proof_error
              ~kind:"companion"
              ~public_key:bob.public_key
              ~src:mallory)
  in

  Log.info
    "A squat with a proof made by Mallory can be included in a block, but it \
     fails and does not register the key." ;
  let* chain_id = Client.RPC.call client @@ RPC.get_chain_chain_id () in
  let pop_by_mallory =
    Operation.Manager.create_consensus_key_proof_of_possession
      ~chain_id
      ~delegate:mallory
      ~public_key:alice.public_key
      ~signer:mallory
      ()
  in
  let* (`OpHash oph) =
    Operation.Manager.(
      inject
        [
          make ~source:mallory
          @@ update_consensus_key
               ~public_key:alice.public_key
               ~proof:pop_by_mallory
               ();
        ]
        client)
  in
  let* () = Client.bake_for_and_wait client in
  let* operation =
    Client.RPC.call client
    @@ RPC.get_chain_block_operations_validation_pass
         ~validation_pass:3
         ~operation_offset:0
         ()
  in
  Check.((JSON.(operation |-> "hash" |> as_string) = oph) string ~__LOC__)
    ~error_msg:"Expected the operation %R in the head, got %L" ;
  let result =
    JSON.(operation |-> "contents" |=> 0 |-> "metadata" |-> "operation_result")
  in
  let failure =
    let first_error = JSON.(result |-> "errors" |=> 0) in
    List.map
      (fun field -> JSON.(first_error |-> field |> as_string))
      ["id"; "source"; "public_key"]
  in
  Check.(
    (failure
    = [
        sf
          "proto.%s.validate.operation.incorrect_consensus_key_proof"
          (Protocol.encoding_prefix protocol);
        mallory.public_key_hash;
        alice.public_key;
      ])
      (list string)
      ~__LOC__)
    ~error_msg:"Expected the failure %R, got %L" ;
  let* () = check_consensus_key ~__LOC__ mallory client in

  Log.info "Alice and Bob register as delegates with their keys." ;
  let* () = Client.register_key alice.alias client in
  let* () = Client.register_key bob.alias client in
  let* () = Client.bake_for_and_wait client in
  let* () = check_consensus_key ~__LOC__ alice client in
  check_consensus_key ~__LOC__ bob client

(* Delegates rotate their consensus keys with the proofs made by the client,
   from the wallet or beforehand, and with a proof built independently from
   the documented bytes ([Operation.Manager.create_consensus_key_proof_of_possession]);
   after the activation delay, they bake with the new keys only. *)
let test_consensus_key_rotation_with_proofs =
  Protocol.register_test
    ~__FILE__
    ~title:"consensus key rotation with proofs of possession"
    ~tags:[team; "consensus_key"; "pop"; "rotation"]
    ~supports:
      (Protocol.Between_protocols
         ( Client.consensus_key_proof_protocol,
           Client.consensus_key_proof_protocol ))
  @@ fun protocol ->
  let* client = init_for_consensus_key_proofs protocol in
  let baker = Constant.bootstrap5 in

  Log.info "Rotation to a key of the wallet: the client makes the proof." ;
  let delegate_1 = Constant.bootstrap1 in
  let* key_1 = Client.gen_and_show_keys ~alias:"consensus_1" client in
  let* () =
    Client.update_consensus_key ~src:delegate_1.alias ~pk:key_1.alias client
  in

  Log.info "Rotation with a proof made beforehand by the client." ;
  let delegate_2 = Constant.bootstrap4 in
  let* key_2 =
    Client.gen_and_show_keys ~alias:"consensus_2" ~sig_alg:"p256" client
  in
  let* pop =
    Client.create_consensus_key_proof
      ~signer:key_2.alias
      ~delegate:delegate_2.alias
      client
  in
  let* () =
    Client.update_consensus_key
      ~src:delegate_2.alias
      ~pk:key_2.alias
      ~consensus_key_pop:pop
      client
  in

  Log.info "Rotation with a proof built from the documented bytes." ;
  let delegate_3 = Constant.bootstrap3 in
  let* key_3 =
    Client.gen_and_show_keys ~alias:"consensus_3" ~sig_alg:"secp256k1" client
  in
  let* chain_id = Client.RPC.call client @@ RPC.get_chain_chain_id () in
  let pop =
    Operation.Manager.create_consensus_key_proof_of_possession
      ~chain_id
      ~delegate:delegate_3
      ~public_key:key_3.public_key
      ~signer:key_3
      ()
  in
  let* () =
    Client.update_consensus_key
      ~src:delegate_3.alias
      ~pk:key_3.alias
      ~consensus_key_pop:pop
      client
  in
  let* () = Client.bake_for_and_wait ~keys:[baker.alias] client in
  let rotations =
    [(delegate_1, key_1); (delegate_2, key_2); (delegate_3, key_3)]
  in
  let* () =
    Lwt_list.iter_s
      (fun (delegate, (key : Account.key)) ->
        check_consensus_key
          ~__LOC__
          delegate
          ~expected_pending:[(consensus_rights_delay + 1, key)]
          client)
      rotations
  in

  Log.info "After the activation delay, the delegates bake with the new keys." ;
  let* () =
    bake_n_cycles (consensus_rights_delay + 1) ~keys:[baker.alias] client
  in
  Lwt_list.iter_s
    (fun ((delegate : Account.key), (key : Account.key)) ->
      let* () =
        Client.bake_for ~expect_failure:true ~keys:[delegate.alias] client
      in
      let* () = Client.bake_for_and_wait ~keys:[key.alias] client in
      check_baker ~__LOC__ client ~delegate ~key)
    rotations

(* Guards the removal of the [Drain_delegate] operation: protocols after
   [drain_delegate_max_protocol] must reject it, both as the JSON kind
   ["drain_delegate"] and as the binary tag 9 of the operation contents
   encoding. That tag is deliberately left unused (see [Operation_repr])
   and must not be reused: the unit test "the tag of Drain_delegate is
   unused" of [test_operation_repr.ml] checks that no case takes it. *)
let test_drain_delegate_is_rejected =
  Protocol.register_test
    ~__FILE__
    ~title:"drain delegate is rejected"
    ~tags:[team; "consensus_key"; "drain_delegate"]
    ~supports:(Protocol.From_protocol (drain_delegate_max_protocol + 1))
  @@ fun protocol ->
  let* _node, client = Client.init_with_protocol ~protocol `Client () in
  let consensus_key = Constant.bootstrap2 in
  let delegate = Constant.bootstrap1 in
  let destination = Constant.bootstrap3 in
  let* branch = Client.RPC.call client @@ RPC.get_chain_block_hash () in

  Log.info "The JSON kind \"drain_delegate\" matches no operation." ;
  let json =
    `O
      [
        ("branch", `String branch);
        ( "contents",
          `A
            [
              `O
                [
                  ("kind", `String "drain_delegate");
                  ("consensus_key", `String consensus_key.public_key_hash);
                  ("delegate", `String delegate.public_key_hash);
                  ("destination", `String destination.public_key_hash);
                ];
            ] );
      ]
  in
  let* () =
    let*? process =
      Client.RPC.spawn client
      @@ RPC.post_chain_block_helpers_forge_operations ~data:(Data json) ()
    in
    (* Every field is well-formed, so no case can match only because none
       has this kind. *)
    Process.check_error
      ~msg:(rex "Failed to parse the request body: No case matched")
      process
  in

  Log.info "An operation whose contents start with tag 9 does not parse." ;
  (* Binary layout of a signed drain in protocol 026: branch (32 bytes),
     tag 9, then the consensus key, the delegate and the destination
     (21 bytes each), then a 64-byte signature. The branch is the head, so
     the injection reaches the parsing of the protocol data; the signature
     is never checked since the parsing fails first. *)
  let pkh_bytes (key : Account.key) =
    Data_encoding.Binary.to_bytes_exn
      Tezos_crypto.Signature.Public_key_hash.encoding
      (Tezos_crypto.Signature.Public_key_hash.of_b58check_exn
         key.public_key_hash)
  in
  let raw =
    Bytes.concat
      Bytes.empty
      [
        Tezos_crypto.Hashed.Block_hash.(to_bytes (of_b58check_exn branch));
        Bytes.make 1 '\009';
        pkh_bytes consensus_key;
        pkh_bytes delegate;
        pkh_bytes destination;
        Bytes.make 64 '\000';
      ]
  in
  Check.((Bytes.length raw = 32 + 1 + (3 * 21) + 64) int)
    ~error_msg:"Unexpected size for a drain operation: got %L, expected %R." ;
  let (`Hex hex) = Hex.of_bytes raw in
  let* () =
    let*? process =
      Client.RPC.spawn client
      @@ RPC.post_injection_operation (Data (`String hex))
    in
    Process.check_error
      ~msg:(rex "Operation parsing error in prevalidation")
      process
  in

  Log.info "The client has no drain delegate command." ;
  Client.spawn_command
    client
    ["drain"; "delegate"; delegate.alias; "to"; consensus_key.alias]
  |> Process.check_error ~msg:(rex "Unrecognized command")

let register ~protocols =
  let () =
    test_update_consensus_key protocols ;
    test_update_consensus_key_with_external_pop protocols ;
    test_consensus_key_squat_is_refused protocols ;
    test_consensus_key_rotation_with_proofs protocols ;
    test_drain_delegate_is_rejected protocols
  in
  let () =
    register
      "Test set consensus key - baker is not delegate"
      (fun _protocol client baker_0 baker_1 account_0 _account_1 _account_2 ->
        let baker_0_consensus_key = account_0 in
        let* () =
          test_consensus_key_update
            ~src:baker_0
            ~consensus_key:baker_0_consensus_key
            ~baker:baker_1.alias
            client
        in
        unit)
      protocols
  in
  let () =
    register
      "Test set consensus key - baker is delegate"
      (fun _protocol client baker_0 _baker_1 account_0 _account_1 _account_2 ->
        let baker_0_consensus_key = account_0 in
        let* () =
          test_consensus_key_update
            ~src:baker_0
            ~consensus_key:baker_0_consensus_key
            ~baker:baker_0.alias
            client
        in
        unit)
      protocols
  in
  let () =
    register
      "Test register with consensus key"
      (fun protocol client baker_0 _baker_1 account_0 account_1 account_2 ->
        let new_delegate = account_0 in
        let new_consensus_key = account_1 in
        let new_companion_key = account_2 in
        test_register_delegate_with_consensus_key
          ~baker:baker_0.alias
          ~new_delegate
          ~new_consensus_key
          ~new_companion_key
          ~protocol
          client)
      protocols
  in
  let () =
    register
      "Test revert to unique consensus key"
      ~regression:false
      (fun protocol client baker_0 _baker_1 account_0 account_1 account_2 ->
        let new_delegate = account_0 in
        let new_consensus_key = account_1 in
        let new_companion_key = account_2 in
        test_revert_to_unique_consensus_key
          ~baker:baker_0.alias
          ~new_delegate
          ~new_consensus_key
          ~new_companion_key
          ~protocol
          client)
      protocols
  in
  let () =
    register
      ~supports:(Protocol.Until_protocol drain_delegate_max_protocol)
      "Test drain delegate with (baker = delegate & consensus = destination)"
      (fun protocol client baker_0 _baker_1 account_0 _account_1 _account_2 ->
        let delegate = baker_0 in
        let consensus = account_0 in
        let destination = account_0 in
        test_drain_delegate_1
          ~baker:baker_0.alias
          ~delegate
          ~consensus
          ~destination
          ~protocol
          client)
      protocols
  in
  let () =
    register
      ~supports:(Protocol.Until_protocol drain_delegate_max_protocol)
      "Test drain delegate with (baker = delegate & consensus <> destination)"
      (fun protocol client baker_0 _baker_1 account_0 account_1 _account_2 ->
        let delegate = baker_0 in
        let consensus = account_0 in
        let destination = account_1 in
        test_drain_delegate_1
          ~baker:baker_0.alias
          ~delegate
          ~consensus
          ~destination
          ~protocol
          client)
      protocols
  in
  let () =
    register
      ~supports:(Protocol.Until_protocol drain_delegate_max_protocol)
      "Test drain delegate with (baker <> delegate & consensus = destination)"
      (fun protocol client baker_0 baker_1 account_0 _account_1 _account_2 ->
        let delegate = baker_0 in
        let consensus = account_0 in
        let destination = account_0 in
        test_drain_delegate_1
          ~baker:baker_1.alias
          ~delegate
          ~consensus
          ~destination
          ~protocol
          client)
      protocols
  in
  let () =
    register
      ~supports:(Protocol.Until_protocol drain_delegate_max_protocol)
      "Test drain delegate with (baker <> delegate & consensus <> destination)"
      (fun protocol client baker_0 baker_1 account_0 account_1 _account_2 ->
        let delegate = baker_0 in
        let consensus = account_0 in
        let destination = account_1 in
        test_drain_delegate_1
          ~baker:baker_1.alias
          ~delegate
          ~consensus
          ~destination
          ~protocol
          client)
      protocols
  in
  ()
