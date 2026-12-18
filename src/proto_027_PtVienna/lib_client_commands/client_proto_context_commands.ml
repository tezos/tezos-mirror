(*****************************************************************************)
(*                                                                           *)
(* Open Source License                                                       *)
(* Copyright (c) 2018 Dynamic Ledger Solutions, Inc. <contact@tezos.com>     *)
(* Copyright (c) 2019-2022 Nomadic Labs <contact@nomadic-labs.com>           *)
(* Copyright (c) 2022-2024 TriliTech <contact@trili.tech>                    *)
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
open Client_proto_context
open Client_proto_contracts
open Client_proto_rollups
open Client_keys
open Client_proto_args

let get_timelock_filename path prefix enc obj =
  let add_path r n = r ^ "/" ^ n in
  let bin = Data_encoding.Binary.to_bytes_exn enc obj in
  let hex = Tezos_crypto.Blake2B.(hash_bytes [bin] |> to_hex) |> Hex.show in
  let name = prefix ^ "_" ^ hex in
  add_path path name

let write_encoding filepath enc data =
  let str = Data_encoding.Binary.to_string_exn enc data in
  Lwt_utils_unix.create_file filepath str

let read_encoding ?(buffer_size = 32768) path enc =
  let open Lwt_result_syntax in
  let*! file = Lwt_unix.(openfile path [O_RDONLY; O_NONBLOCK; O_CLOEXEC] 0) in
  let buffer = Bytes.create buffer_size in
  let*! nb_bytes_read = Lwt_unix.read file buffer 0 buffer_size in
  let*! () = Lwt_unix.close file in
  let buffer =
    if nb_bytes_read = 0 then buffer else Bytes.sub buffer 0 nb_bytes_read
  in
  Data_encoding.Binary.of_bytes_exn enc buffer |> return

let save_zk_rollup ~force (cctxt : #Client_context.full) alias_name rollup =
  let open Lwt_result_syntax in
  let* () = Epoxy_alias.add ~force cctxt alias_name rollup in
  let*! () = cctxt#message "Epoxy rollup memorized as %s" alias_name in
  return_unit

let encrypted_switch : (_, Protocol_client_context.full) Tezos_clic.arg =
  Tezos_clic.switch ~long:"encrypted" ~doc:"encrypt the key on-disk" ()

let normalize_types_switch =
  Tezos_clic.switch
    ~long:"normalize-types"
    ~doc:
      "Whether types should be normalized (annotations removed, combs \
       flattened) or kept as they appeared in the original script."
    ()

let report_michelson_errors ?(no_print_source = false) ~msg
    (cctxt : #Client_context.full) =
  let open Lwt_syntax in
  function
  | Error errs ->
      let* errs =
        Michelson_v1_error_reporter.enrich_runtime_errors
          cctxt
          ~chain:cctxt#chain
          ~block:cctxt#block
          ~parsed:None
          errs
      in
      let* () =
        cctxt#warning
          "%a"
          (Michelson_v1_error_reporter.report_errors
             ~details:(not no_print_source)
             ~show_source:(not no_print_source)
             ?parsed:None)
          errs
      in
      let* () = cctxt#error "%s" msg in
      return_none
  | Ok data -> return_some data

let block_hash_param =
  Tezos_clic.parameter (fun (cctxt : #Client_context.full) s ->
      try Lwt_result_syntax.return (Block_hash.of_b58check_exn s)
      with _ -> cctxt#error "Parameter '%s' is an invalid block hash" s)

let group =
  {
    Tezos_clic.name = "context";
    title = "Block contextual commands (see option -block)";
  }

let alphanet = {Tezos_clic.name = "alphanet"; title = "Alphanet only commands"}

let binary_description =
  {Tezos_clic.name = "description"; title = "Binary Description"}

let tez_of_string_exn (cctxt : #Client_context.full) index field s =
  let open Lwt_result_syntax in
  match Tez.of_string s with
  | Some t -> return t
  | None ->
      cctxt#error
        "Invalid \xEA\x9C\xA9 notation at entry %i, field \"%s\": %s"
        index
        field
        s

let tez_of_opt_string_exn (cctxt : #Client_context.full) index field s =
  Option.map_es (tez_of_string_exn cctxt index field) s

let check_smart_contract = Managed_contract.check_smart_contract

let commands_ro () =
  let open Tezos_clic in
  [
    command
      ~group
      ~desc:"Access the timestamp of the block."
      (args1
         (switch ~doc:"output time in seconds" ~short:'s' ~long:"seconds" ()))
      (fixed ["get"; "timestamp"])
      (fun seconds (cctxt : Protocol_client_context.full) ->
        let open Lwt_result_syntax in
        let* {timestamp = v; _} =
          Shell_services.Blocks.Header.shell_header
            cctxt
            ~chain:cctxt#chain
            ~block:cctxt#block
            ()
        in
        let*! () =
          if seconds then cctxt#message "%Ld" (Time.Protocol.to_seconds v)
          else cctxt#message "%s" (Time.Protocol.to_notation v)
        in
        return_unit);
    command
      ~group
      ~desc:"Lists all non empty contracts of the block."
      no_options
      (fixed ["list"; "contracts"])
      (fun () (cctxt : Protocol_client_context.full) ->
        let open Lwt_result_syntax in
        let* contracts =
          list_contract_labels cctxt ~chain:cctxt#chain ~block:cctxt#block
        in
        let*! () =
          List.iter_s
            (fun (alias, hash, kind) -> cctxt#message "%s%s%s" hash kind alias)
            contracts
        in
        return_unit);
    command
      ~group
      ~desc:"Lists cached contracts and their age in LRU ordering."
      no_options
      (prefixes ["list"; "cached"; "contracts"] @@ stop)
      (fun () (cctxt : Protocol_client_context.full) ->
        let open Lwt_result_syntax in
        let* keys =
          cached_contracts cctxt ~chain:cctxt#chain ~block:cctxt#block
        in
        let*! () =
          List.iter_s
            (fun (key, size) -> cctxt#message "%a %d" Contract_hash.pp key size)
            keys
        in
        return_unit);
    command
      ~group
      ~desc:"Get the key rank of a cache key."
      no_options
      (prefixes ["get"; "cached"; "contract"; "rank"; "for"]
      @@ Originated_contract_alias.destination_param
           ~name:"src"
           ~desc:"contract"
      @@ stop)
      (fun () contract (cctxt : Protocol_client_context.full) ->
        let open Lwt_result_syntax in
        let* rank =
          contract_rank cctxt ~chain:cctxt#chain ~block:cctxt#block contract
        in
        let*! () =
          match rank with
          | None -> cctxt#error "Invalid contract: %a" Contract_hash.pp contract
          | Some rank -> cctxt#message "%d" rank
        in
        return_unit);
    command
      ~group
      ~desc:"Get cache contract size."
      no_options
      (prefixes ["get"; "cache"; "contract"; "size"] @@ stop)
      (fun () (cctxt : Protocol_client_context.full) ->
        let open Lwt_result_syntax in
        let* t =
          contract_cache_size cctxt ~chain:cctxt#chain ~block:cctxt#block
        in
        let*! () = cctxt#message "%d" t in
        return_unit);
    command
      ~group
      ~desc:"Get cache contract size limit."
      no_options
      (prefixes ["get"; "cache"; "contract"; "size"; "limit"] @@ stop)
      (fun () (cctxt : Protocol_client_context.full) ->
        let open Lwt_result_syntax in
        let* t =
          contract_cache_size_limit cctxt ~chain:cctxt#chain ~block:cctxt#block
        in
        let*! () = cctxt#message "%d" t in
        return_unit);
    command
      ~group
      ~desc:"Get the liquid balance of a contract."
      no_options
      (prefixes ["get"; "balance"; "for"]
      @@ Contract_alias.destination_param ~name:"src" ~desc:"source contract"
      @@ stop)
      (fun () contract (cctxt : Protocol_client_context.full) ->
        let open Lwt_result_syntax in
        let* amount =
          get_balance cctxt ~chain:cctxt#chain ~block:cctxt#block contract
        in
        let*! () =
          cctxt#answer "%a %s" Tez.pp amount Operation_result.tez_sym
        in
        return_unit);
    command
      ~group
      ~desc:"Get the staked balance of a contract."
      no_options
      (prefixes ["get"; "staked"; "balance"; "for"]
      @@ Contract_alias.destination_param ~name:"src" ~desc:"source contract"
      @@ stop)
      (fun () contract (cctxt : Protocol_client_context.full) ->
        let open Lwt_result_syntax in
        let* amount =
          get_staked_balance
            cctxt
            ~chain:cctxt#chain
            ~block:cctxt#block
            contract
        in
        let amount = Option.value ~default:Tez.zero amount in
        let*! () =
          cctxt#answer "%a %s" Tez.pp amount Operation_result.tez_sym
        in
        return_unit);
    command
      ~group
      ~desc:"Get the full balance of a contract."
      no_options
      (prefixes ["get"; "full"; "balance"; "for"]
      @@ Contract_alias.destination_param ~name:"src" ~desc:"source contract"
      @@ stop)
      (fun () contract (cctxt : Protocol_client_context.full) ->
        let open Lwt_result_syntax in
        let* amount =
          get_full_balance cctxt ~chain:cctxt#chain ~block:cctxt#block contract
        in
        let*! () =
          cctxt#answer "%a %s" Tez.pp amount Operation_result.tez_sym
        in
        return_unit);
    command
      ~group
      ~desc:"Get the storage of a contract."
      (args1 (unparsing_mode_arg ~default:"Readable"))
      (prefixes ["get"; "contract"; "storage"; "for"]
      @@ Originated_contract_alias.destination_param
           ~name:"src"
           ~desc:"source contract"
      @@ stop)
      (fun unparsing_mode contract (cctxt : Protocol_client_context.full) ->
        let open Lwt_result_syntax in
        let* v =
          get_storage
            cctxt
            ~chain:cctxt#chain
            ~block:cctxt#block
            ~unparsing_mode
            contract
        in
        check_smart_contract cctxt v @@ fun storage ->
        let*! () =
          cctxt#answer "%a" Michelson_v1_printer.print_expr_unwrapped storage
        in
        return_unit);
    command
      ~group
      ~desc:"Get the used storage space of a contract."
      no_options
      (prefixes ["get"; "contract"; "used"; "storage"; "space"; "for"]
      @@ Originated_contract_alias.destination_param
           ~name:"src"
           ~desc:"source contract"
      @@ stop)
      (fun () contract (cctxt : Protocol_client_context.full) ->
        let open Lwt_result_syntax in
        let* used_space =
          get_used_storage_space
            cctxt
            ~chain:cctxt#chain
            ~block:cctxt#block
            contract
        in
        check_smart_contract cctxt used_space @@ fun used_space ->
        let*! () = cctxt#answer "%a" Z.pp_print used_space in
        return_unit);
    command
      ~group
      ~desc:"Get the paid storage space of a contract."
      no_options
      (prefixes ["get"; "contract"; "paid"; "storage"; "space"; "for"]
      @@ Originated_contract_alias.destination_param
           ~name:"src"
           ~desc:"source contract"
      @@ stop)
      (fun () contract (cctxt : Protocol_client_context.full) ->
        let open Lwt_result_syntax in
        let* paid_space =
          get_paid_storage_space
            cctxt
            ~chain:cctxt#chain
            ~block:cctxt#block
            contract
        in
        check_smart_contract cctxt paid_space @@ fun paid_space ->
        let*! () = cctxt#answer "%a" Z.pp_print paid_space in
        return_unit);
    command
      ~group
      ~desc:
        "Get the value associated to a key in the big map storage of a \
         contract (deprecated)."
      no_options
      (prefixes ["get"; "big"; "map"; "value"; "for"]
      @@ Tezos_clic.param ~name:"key" ~desc:"the key to look for" data_parameter
      @@ prefixes ["of"; "type"]
      @@ Tezos_clic.param ~name:"type" ~desc:"type of the key" data_parameter
      @@ prefix "in"
      @@ Originated_contract_alias.destination_param
           ~name:"src"
           ~desc:"source contract"
      @@ stop)
      (fun () key key_type contract (cctxt : Protocol_client_context.full) ->
        let open Lwt_result_syntax in
        let* v =
          get_contract_big_map_value
            cctxt
            ~chain:cctxt#chain
            ~block:cctxt#block
            contract
            (key.expanded, key_type.expanded)
        in
        match v with
        | None -> cctxt#error "No value associated to this key."
        | Some value ->
            let*! () =
              cctxt#answer "%a" Michelson_v1_printer.print_expr_unwrapped value
            in
            return_unit);
    command
      ~group
      ~desc:"Get a value in a big map."
      (args1 (unparsing_mode_arg ~default:"Readable"))
      (prefixes ["get"; "element"]
      @@ Tezos_clic.param
           ~name:"key"
           ~desc:"the key to look for"
           (Tezos_clic.parameter (fun _ s ->
                Lwt_result_syntax.return (Script_expr_hash.of_b58check_exn s)))
      @@ prefixes ["of"; "big"; "map"]
      @@ Tezos_clic.param
           ~name:"big_map"
           ~desc:"identifier of the big_map"
           int_parameter
      @@ stop)
      (fun unparsing_mode key id (cctxt : Protocol_client_context.full) ->
        let open Lwt_result_syntax in
        let* value =
          get_big_map_value
            cctxt
            ~chain:cctxt#chain
            ~block:cctxt#block
            ~unparsing_mode
            (Big_map.Id.parse_z (Z.of_int id))
            key
        in
        let*! () =
          cctxt#answer "%a" Michelson_v1_printer.print_expr_unwrapped value
        in
        return_unit);
    command
      ~group
      ~desc:"Get the code of a contract."
      (args2 (unparsing_mode_arg ~default:"Readable") normalize_types_switch)
      (prefixes ["get"; "contract"; "code"; "for"]
      @@ Originated_contract_alias.destination_param
           ~name:"src"
           ~desc:"source contract"
      @@ stop)
      (fun (unparsing_mode, normalize_types)
           contract
           (cctxt : Protocol_client_context.full)
         ->
        let open Lwt_result_syntax in
        let* v =
          get_script
            cctxt
            ~chain:cctxt#chain
            ~block:cctxt#block
            ~unparsing_mode
            ~normalize_types
            contract
        in
        check_smart_contract cctxt v @@ fun {code; storage = _} ->
        match Script_repr.force_decode code with
        | Error errs -> cctxt#error "%a" Environment.Error_monad.pp_trace errs
        | Ok code ->
            let {Michelson_v1_parser.source; _} =
              Michelson_v1_printer.unparse_toplevel code
            in
            let*! () = cctxt#answer "%s" source in
            return_unit);
    command
      ~group
      ~desc:"Get the `BLAKE2B` script hash of a contract."
      no_options
      (prefixes ["get"; "contract"; "script"; "hash"; "for"]
      @@ Originated_contract_alias.destination_param
           ~name:"src"
           ~desc:"source contract"
      @@ stop)
      (fun () contract (cctxt : Protocol_client_context.full) ->
        let open Lwt_syntax in
        let* r =
          get_script_hash cctxt ~chain:cctxt#chain ~block:cctxt#block contract
        in
        match r with
        | Error errs -> cctxt#error "%a" pp_print_trace errs
        | Ok hash ->
            check_smart_contract cctxt hash @@ fun hash ->
            let* () = cctxt#answer "%a" Script_expr_hash.pp hash in
            return_ok_unit);
    command
      ~group
      ~desc:"Get the type of an entrypoint of a contract."
      (args1 normalize_types_switch)
      (prefixes ["get"; "contract"; "entrypoint"; "type"; "of"]
      @@ Tezos_clic.param
           ~name:"entrypoint"
           ~desc:"the entrypoint to describe"
           entrypoint_parameter
      @@ prefixes ["for"]
      @@ Originated_contract_alias.destination_param
           ~name:"src"
           ~desc:"source contract"
      @@ stop)
      (fun normalize_types
           entrypoint
           contract
           (cctxt : Protocol_client_context.full)
         ->
        let open Lwt_syntax in
        let* t =
          Michelson_v1_entrypoints.contract_entrypoint_type
            cctxt
            ~chain:cctxt#chain
            ~block:cctxt#block
            ~contract
            ~entrypoint
            ~normalize_types
        in
        Michelson_v1_entrypoints.print_entrypoint_type
          cctxt
          ~emacs:false
          ~contract
          ~entrypoint
          t);
    command
      ~group
      ~desc:"Get the entrypoint list of a contract."
      (args1 normalize_types_switch)
      (prefixes ["get"; "contract"; "entrypoints"; "for"]
      @@ Originated_contract_alias.destination_param
           ~name:"src"
           ~desc:"source contract"
      @@ stop)
      (fun normalize_types contract (cctxt : Protocol_client_context.full) ->
        let open Lwt_syntax in
        let* es =
          Michelson_v1_entrypoints.list_contract_entrypoints
            cctxt
            ~chain:cctxt#chain
            ~block:cctxt#block
            ~contract
            ~normalize_types
        in
        Michelson_v1_entrypoints.print_entrypoints_list
          cctxt
          ~emacs:false
          ~contract
          es);
    command
      ~group
      ~desc:"Get the list of unreachable paths in a contract's parameter type."
      no_options
      (prefixes ["get"; "contract"; "unreachable"; "paths"; "for"]
      @@ Originated_contract_alias.destination_param
           ~name:"src"
           ~desc:"source contract"
      @@ stop)
      (fun () contract (cctxt : Protocol_client_context.full) ->
        let open Lwt_syntax in
        let* u =
          Michelson_v1_entrypoints.list_contract_unreachables
            cctxt
            ~chain:cctxt#chain
            ~block:cctxt#block
            ~contract
        in
        Michelson_v1_entrypoints.print_unreachables
          cctxt
          ~emacs:false
          ~contract
          u);
    command
      ~group
      ~desc:"Get the delegate of a contract."
      no_options
      (prefixes ["get"; "delegate"; "for"]
      @@ Contract_alias.destination_param ~name:"src" ~desc:"source contract"
      @@ stop)
      (fun () contract (cctxt : Protocol_client_context.full) ->
        let open Lwt_result_syntax in
        let* v =
          Client_proto_contracts.get_delegate
            cctxt
            ~chain:cctxt#chain
            ~block:cctxt#block
            contract
        in
        match v with
        | None ->
            let*! () = cctxt#message "none" in
            return_unit
        | Some delegate ->
            let delegate_pkh = delegate in
            let* mn = Public_key_hash.rev_find cctxt delegate_pkh in
            let* m = Public_key_hash.to_source delegate_pkh in
            let*! () =
              cctxt#message
                "%s (%s)"
                m
                (match mn with None -> "unknown" | Some n -> "known as " ^ n)
            in
            return_unit);
    command
      ~group
      ~desc:
        "Get contract's balance of ticket with specified ticketer, content \
         type, and content."
      no_options
      (prefixes ["get"; "ticket"; "balance"; "for"]
      @@ Destination_alias.destination_param ~name:"src" ~desc:"Source address."
      @@ prefixes ["with"; "ticketer"]
      @@ Contract_alias.destination_param
           ~name:"ticketer"
           ~desc:"Ticketer contract of the ticket."
      @@ prefixes ["and"; "type"]
      @@ Tezos_clic.param
           ~name:"ticket content type"
           ~desc:"Type of the content of the ticket."
           data_parameter
      @@ prefixes ["and"; "content"]
      @@ Tezos_clic.param
           ~name:"ticket content"
           ~desc:"Content of the ticket."
           data_parameter
      @@ stop)
      (fun () destination ticketer content_type content cctxt ->
        let open Lwt_result_syntax in
        let* balance =
          match destination with
          | Contract contract ->
              get_contract_ticket_balance
                cctxt
                ~chain:cctxt#chain
                ~block:cctxt#block
                contract
                Ticket_token.
                  {
                    ticketer;
                    contents_type = content_type.expanded;
                    contents = content.expanded;
                  }
          | Sc_rollup smart_rollup ->
              get_smart_rollup_ticket_balance
                cctxt
                ~chain:cctxt#chain
                ~block:cctxt#block
                smart_rollup
                Ticket_token.
                  {
                    ticketer;
                    contents_type = content_type.expanded;
                    contents = content.expanded;
                  }
          | _ ->
              cctxt#error
                "Invalid address, must be a contract or smart rollup address"
        in
        let*! () = cctxt#answer "%a" Z.pp_print balance in
        return_unit);
    command
      ~group
      ~desc:"Get the complete list of tickets owned by a given contract."
      no_options
      (prefixes ["get"; "all"; "ticket"; "balances"; "for"]
      @@ Originated_contract_alias.destination_param
           ~name:"src"
           ~desc:"Source contract."
      @@ stop)
      (fun () contract (cctxt : Protocol_client_context.full) ->
        let open Lwt_result_syntax in
        let* ticket_balances =
          get_contract_all_ticket_balances
            cctxt
            ~chain:cctxt#chain
            ~block:cctxt#block
            contract
        in
        let pp_ticket_balance ppf
            (Ticket_token.{ticketer; contents_type; contents}, amount) =
          Format.fprintf
            ppf
            "@[<v 0>Ticketer: %a@,Content type: %a@,Content: %a@,Amount: %a@]"
            Contract.pp
            ticketer
            Michelson_v1_printer.print_expr
            contents_type
            Michelson_v1_printer.print_expr
            contents
            Z.pp_print
            amount
        in
        let*! () =
          cctxt#answer
            "%a"
            (Format.pp_print_list
               ~pp_sep:(fun fmt () -> Format.fprintf fmt "@.@.")
               pp_ticket_balance)
            ticket_balances
        in
        return_unit);
    command
      ~desc:"Get receipt for past operation"
      (args1
         (default_arg
            ~long:"check-previous"
            ~placeholder:"num_blocks"
            ~doc:"number of previous blocks to check"
            ~default:"10"
            (non_negative_parameter ())))
      (prefixes ["get"; "receipt"; "for"]
      @@ param
           ~name:"operation"
           ~desc:"Operation to be looked up"
           (parameter (fun (cctxt : #Client_context.full) x ->
                match Operation_hash.of_b58check_opt x with
                | None -> cctxt#error "Invalid operation hash: '%s'" x
                | Some hash -> Lwt_result_syntax.return hash))
      @@ stop)
      (fun predecessors operation_hash (ctxt : Protocol_client_context.full) ->
        display_receipt_for_operation
          ctxt
          ~chain:ctxt#chain
          ~predecessors
          operation_hash);
    command
      ~group
      ~desc:"Summarize the current voting period"
      no_options
      (fixed ["show"; "voting"; "period"])
      (fun () (cctxt : Protocol_client_context.full) ->
        let open Lwt_result_syntax in
        let* info =
          get_period_info ~chain:cctxt#chain ~block:cctxt#block cctxt
        in
        let*! () =
          cctxt#message
            "Current period: %a\nBlocks remaining until end of period: %ld"
            Data_encoding.Json.pp
            (Data_encoding.Json.construct
               Alpha_context.Voting_period.kind_encoding
               info.current_period_kind)
            info.remaining
        in
        let* known_protos = Shell_services.Protocol.list cctxt in
        let* props =
          get_proposals ~chain:cctxt#chain ~block:cctxt#block cctxt
        in
        let ranks =
          Environment.Protocol_hash.Map.bindings props
          |> List.sort (fun (_, v1) (_, v2) -> Int64.(compare v2 v1))
        in
        let print_proposal = function
          | None ->
              cctxt#message "The current proposal has already been cleared."
          (* The proposal is cleared on the last block of adoption period, and
             also on the last block of the exploration and promotion
             periods when the proposal is not approved *)
          | Some proposal ->
              cctxt#message "Current proposal: %a" Protocol_hash.pp proposal
        in
        match info.current_period_kind with
        | Proposal ->
            (* the current proposals are cleared on the last block of the
               proposal period *)
            let*! () =
              if info.remaining <> 0l then
                cctxt#answer
                  "Current proposals:%t"
                  Format.(
                    fun ppf ->
                      pp_print_cut ppf () ;
                      pp_open_vbox ppf 0 ;
                      List.iter
                        (fun (p, w) ->
                          fprintf
                            ppf
                            "* %a %a %s (%sknown by the node)@."
                            Protocol_hash.pp
                            p
                            Tez.pp
                            (Tez.of_mutez_exn w)
                            Operation_result.tez_sym
                            (if
                               List.mem
                                 ~equal:Protocol_hash.equal
                                 p
                                 known_protos
                             then ""
                             else "not "))
                        ranks ;
                      pp_close_box ppf ())
              else cctxt#message "The proposals have already been cleared."
            in
            return_unit
        | Exploration | Promotion ->
            let*! () = print_proposal info.current_proposal in
            (* the ballots are cleared on the last block of these periods *)
            if info.remaining <> 0l then
              let* ballots_info =
                get_ballots_info ~chain:cctxt#chain ~block:cctxt#block cctxt
              in
              let*! () =
                cctxt#answer
                  "@[<v>Ballots:@,\
                  \  Yay: %a %s@,\
                  \  Nay: %a %s@,\
                  \  Pass: %a %s@,\
                   Current participation %.2f%%, necessary quorum %.2f%%@,\
                   Current in favor %a %s, needed supermajority %a %s@]"
                  Tez.pp
                  (Tez.of_mutez_exn ballots_info.ballots.yay)
                  Operation_result.tez_sym
                  Tez.pp
                  (Tez.of_mutez_exn ballots_info.ballots.nay)
                  Operation_result.tez_sym
                  Tez.pp
                  (Tez.of_mutez_exn ballots_info.ballots.pass)
                  Operation_result.tez_sym
                  (Int32.to_float ballots_info.participation /. 100.)
                  (Int32.to_float ballots_info.current_quorum /. 100.)
                  Tez.pp
                  (Tez.of_mutez_exn ballots_info.ballots.yay)
                  Operation_result.tez_sym
                  Tez.pp
                  (Tez.of_mutez_exn ballots_info.supermajority)
                  Operation_result.tez_sym
              in
              return_unit
            else
              let*! () =
                cctxt#message "The ballots have already been cleared."
              in
              return_unit
        | Cooldown ->
            let*! () = print_proposal info.current_proposal in
            return_unit
        | Adoption ->
            let*! () = print_proposal info.current_proposal in
            return_unit);
    command
      ~group:binary_description
      ~desc:"Describe unsigned block header"
      no_options
      (fixed ["describe"; "unsigned"; "block"; "header"])
      (fun () (cctxt : Protocol_client_context.full) ->
        let open Lwt_result_syntax in
        let*! () =
          cctxt#message
            "%a"
            Data_encoding.Binary_schema.pp
            (Data_encoding.Binary.describe
               Alpha_context.Block_header.unsigned_encoding)
        in
        return_unit);
    command
      ~group:binary_description
      ~desc:"Describe unsigned operation"
      no_options
      (fixed ["describe"; "unsigned"; "operation"])
      (fun () (cctxt : Protocol_client_context.full) ->
        let open Lwt_result_syntax in
        let*! () =
          cctxt#message
            "%a"
            Data_encoding.Binary_schema.pp
            (Data_encoding.Binary.describe
               Alpha_context.Operation.unsigned_encoding)
        in
        return_unit);
    command
      ~group
      ~desc:"Get the frozen deposits limit of a delegate."
      no_options
      (prefixes ["get"; "deposits"; "limit"; "for"]
      @@ Client_keys.Public_key_hash.source_param
           ~name:"src"
           ~desc:"source delegate"
      @@ stop)
      (fun () delegate (cctxt : Protocol_client_context.full) ->
        let open Lwt_result_syntax in
        let* deposit =
          get_frozen_deposits_limit
            cctxt
            ~chain:cctxt#chain
            ~block:cctxt#block
            delegate
        in
        let*! () =
          match deposit with
          | None -> cctxt#answer "unlimited"
          | Some limit ->
              cctxt#answer "%a %s" Tez.pp limit Operation_result.tez_sym
        in
        return_unit);
  ]

let dry_run_switch : (_, Protocol_client_context.full) Tezos_clic.arg =
  Tezos_clic.switch
    ~long:"dry-run"
    ~short:'D'
    ~doc:"don't inject the operation, just display it"
    ()

let verbose_signing_switch : (_, Protocol_client_context.full) Tezos_clic.arg =
  Tezos_clic.switch
    ~long:"verbose-signing"
    ~doc:"display extra information before signing the operation"
    ()

(* ----------------------------------------------------------------------------*)
(* After the activation of a new version of the protocol, the older protocols
   are only kept in the code base to replay the history of the chain and to query
   old states.

   The commands that are not useful anymore in the old protocols are removed,
   this is called protocol freezing. The commands below are those that can be
   removed during protocol freezing.

   The rule of thumb to know if a command should be kept at freezing is that all
   commands that modify the state of the chain should be removed and conversely
   all commands that are used to query the context should be kept. For this
   reason, we call read-only (or RO for short) the commands that are kept and
   read-write (or RW for short) the commands that are removed.

   There are some exceptions to this rule however, for example the command
   "octez-client wait for <op> to be included" is classified as RW despite having
   no effect on the context because it has no use case once all RW commands are
   removed.

   Keeping this in mind, the developer should decide where to add a new command.
   At the end of the file, RO and RW commands are concatenated into one list that
   is then exported in the mli file. *)
(* ----------------------------------------------------------------------------*)

let simulate_switch =
  Tezos_clic.switch
    ~long:"simulation"
    ~doc:
      "Simulate the execution of the command, without needing any signatures."
    ()

let force_switch =
  Tezos_clic.switch
    ~long:"force"
    ~doc:
      "Inject the operation even if the simulation results in a failure. This \
       switch requires --gas-limit, --storage-limit, and --fee."
    ()

let transfer_command amount (source : Contract.t) destination
    (cctxt : #Client_context.printer)
    ( fee,
      dry_run,
      verbose_signing,
      simulation,
      force,
      gas_limit,
      safety_guard,
      storage_limit,
      counter,
      arg,
      no_print_source,
      fee_parameter,
      entrypoint,
      replace_by_fees,
      successor_level,
      key_name ) =
  let open Lwt_result_syntax in
  (* When --force is used we want to inject the transfer even if it fails.
     In that case we cannot rely on simulation to compute limits and fees
     so we require the corresponding options to be set. *)
  let check_force_dependency name = function
    | None ->
        cctxt#error
          "When the --force switch is used, the %s option is required."
          name
    | _ -> Lwt.return_unit
  in
  let*! () =
    if force && not simulation then
      let*! () = check_force_dependency "--gas-limit" gas_limit in
      let*! () = check_force_dependency "--storage-limit" storage_limit in
      check_force_dependency "--fee" fee
    else Lwt.return_unit
  in
  let*! r =
    match source with
    | Originated contract_hash ->
        (* A managed contract (manager.tz) is operated by its implicit
           manager, which signs (with the key named [--key-name] of its
           keyring when it is stateful); any other smart contract is
           refused by [get_contract_manager]. *)
        let contract = source in
        let* source =
          Managed_contract.get_contract_manager cctxt contract_hash
        in
        let* src_pk, src_sk =
          source_signing_key
            cctxt
            ~chain:cctxt#chain
            ~block:cctxt#block
            ?key_name
            source
        in
        Managed_contract.transfer
          cctxt
          ~chain:cctxt#chain
          ~block:cctxt#block
          ?confirmations:cctxt#confirmations
          ~dry_run
          ~verbose_signing
          ~simulation
          ~force
          ~fee_parameter
          ?fee
          ~contract
          ~source
          ?key_name
          ~src_pk
          ~src_sk
          ~destination
          ?entrypoint
          ?arg
          ~amount
          ?gas_limit
          ?safety_guard
          ?storage_limit
          ?counter
          ()
    | Implicit source ->
        (* [source_signing_key] resolves a pkh-backed account's
           own wallet entry as before, and a tza account's keyring
           entry (selected by [--key-name], default [default]). *)
        let* src_pk, src_sk =
          source_signing_key
            cctxt
            ~chain:cctxt#chain
            ~block:cctxt#block
            ?key_name
            source
        in
        transfer
          cctxt
          ~chain:cctxt#chain
          ~block:cctxt#block
          ?confirmations:cctxt#confirmations
          ~dry_run
          ~simulation
          ~force
          ~verbose_signing
          ~fee_parameter
          ~source
          ?key_name
          ?fee
          ~src_pk
          ~src_sk
          ~destination
          ?entrypoint
          ?arg
          ~amount
          ?gas_limit
          ?safety_guard
          ?storage_limit
          ?counter
          ~replace_by_fees
          ~successor_level
          ()
  in
  let*! (_ : (_ Injection.result * Contract_hash.t list) option) =
    report_michelson_errors
      ~no_print_source
      ~msg:"transfer simulation failed"
      cctxt
      r
  in
  return_unit

let prepare_batch_operation cctxt ?arg ?fee ?gas_limit ?storage_limit
    ?entrypoint (source : Contract.t) index batch =
  let open Lwt_result_syntax in
  let* destination =
    Client_proto_contracts.Contract_alias.find_destination
      cctxt
      batch.destination
  in
  let* amount = tez_of_string_exn cctxt index "amount" batch.amount in
  let* batch_fee = tez_of_opt_string_exn cctxt index "fee" batch.fee in
  let fee = Option.either batch_fee fee in
  let arg = Option.either batch.arg arg in
  let gas_limit = Option.either batch.gas_limit gas_limit in
  let storage_limit = Option.either batch.storage_limit storage_limit in
  let entrypoint = Option.either batch.entrypoint entrypoint in
  let* parameters = parse_arg_transfer arg in
  let* operation =
    match source with
    | Originated _ ->
        Managed_contract.build_transaction_operation
          cctxt
          ~chain:cctxt#chain
          ~block:cctxt#block
          ~contract:source
          ~destination
          ?entrypoint
          ?arg
          ~amount
          ?fee
          ?gas_limit
          ?storage_limit
          ()
    | Implicit _ ->
        return
          (build_transaction_operation
             ~amount
             ~parameters
             ?entrypoint
             ?fee
             ?gas_limit
             ?storage_limit
             destination)
  in
  return (Annotated_manager_operation.Annotated_manager_operation operation)

let commands_network network () =
  let open Tezos_clic in
  match network with
  | Some `Testnet | None ->
      [
        command
          ~group
          ~desc:"Register and activate an Alphanet/Zeronet faucet account."
          (args2 (Secret_key.force_switch ()) encrypted_switch)
          (prefixes ["activate"; "account"]
          @@ Secret_key.fresh_alias_param @@ prefixes ["with"]
          @@ Client_proto_args.json_encoded_param
               ~name:"activation_key"
               ~desc:
                 "Activate an Alphanet/Zeronet faucet account from the JSON \
                  (file or directly inlined)."
               Client_proto_context.activation_key_encoding
          @@ stop)
          (fun (force, encrypted) name activation_key cctxt ->
            let open Lwt_result_syntax in
            let* name = Secret_key.of_fresh cctxt force name in
            let* _res =
              activate_account
                cctxt
                ~chain:cctxt#chain
                ~block:cctxt#block
                ?confirmations:cctxt#confirmations
                ~encrypted
                ~force
                activation_key
                name
            in
            return_unit);
      ]
  | Some `Mainnet ->
      [
        command
          ~group
          ~desc:"Activate a fundraiser account."
          (args1 dry_run_switch)
          (prefixes ["activate"; "fundraiser"; "account"]
          @@ Public_key_hash.alias_param @@ prefixes ["with"]
          @@ param
               ~name:"code"
               (Tezos_clic.parameter (fun (cctxt : #Client_context.full) code ->
                    match
                      Blinded_public_key_hash.activation_code_of_hex code
                    with
                    | Some c -> Lwt_result_syntax.return c
                    | None -> cctxt#error "Hexadecimal parsing failure"))
               ~desc:"Activation code obtained from the Tezos foundation."
          @@ stop)
          (fun dry_run (name, _pkh) code cctxt ->
            let open Lwt_result_syntax in
            let* _res =
              activate_existing_account
                cctxt
                ~chain:cctxt#chain
                ~block:cctxt#block
                ?confirmations:cctxt#confirmations
                ~dry_run
                name
                code
            in
            return_unit);
      ]

(* The proof [pop] if it is given, the secret key of [public_key] otherwise. *)
let consensus_key_pop_material ~kind (cctxt : Protocol_client_context.full)
    (public_key : public_key) pop =
  let open Lwt_result_syntax in
  let needs_proof =
    match (kind : Operation_repr.consensus_key_kind) with
    | Consensus -> true
    | Companion -> (
        match public_key with
        | Bls _ | Bls48 _ -> true
        | Ed25519 _ | Secp256k1 _ | P256 _ | Mldsa44 _ | Slhdsa _ -> false)
  in
  match pop with
  | Some pop -> return_some @@ Either.left pop
  | None when not needs_proof -> return_none
  | None -> (
      let pkh = Signature.Public_key.hash public_key in
      let*! res = Client_keys.get_key cctxt pkh in
      match res with
      | Ok (_, _, secret_key_uri) -> return_some @@ Either.right secret_key_uri
      | Error [Exn (Failure s)]
        when String.equal
               s
               (Format.asprintf
                  "Unknown secret key for %a"
                  Signature.Public_key_hash.pp
                  pkh) ->
          cctxt#error
            "Unable to include a proof of possession for %a: the associated \
             private key must be available in your wallet, or a proof of \
             possession must be explicitly provided with %s (see the command \
             `create consensus key proof`)."
            Signature.Public_key_hash.pp
            pkh
            (match kind with
            | Consensus -> "--consensus-key-pop"
            | Companion -> "--companion-key-pop")
      | Error err -> fail err)

let parse_named_key cctxt input =
  let open Lwt_result_syntax in
  (* The CLI separator '=' is one of the characters
     [Authenticator.check_key_name_format] forbids in [key_name], so the
     [String.split ~limit:1 '='] split is unambiguous: the first [=] in
     the input is the [<key_name>=<key>] boundary, not part of
     [key_name]. The separator is not ':', which the client already uses
     after its prefixes ([alias:], [file:], [text:]...): with ':', a key
     given without a name, such as [alias:bob], would be read as the key
     [bob] under the name [alias]. *)
  match String.split ~limit:1 '=' input with
  | [_] -> failwith "keys must have a name"
  | [key_name; key] ->
      let*? () =
        Environment.wrap_tzresult (Authenticator.check_key_name_format key_name)
      in
      let* pkh = Client_keys.Public_key_hash.parse_source_string cctxt key in
      return (key_name, pkh)
  | _ -> (* Cannot happen due to String.split's implementation. *) assert false

(* Helpers for the keyring admin commands [set keys for], [add key],
   [remove key]. Each issues a Transaction(amount=0) from the source to
   itself, calling one of the entrypoints of its keyring (%set_keys /
   %add_key / %remove_key). *)

(* The arguments of the keyring entrypoints, built as Micheline nodes and
   printed by the Michelson printer (which escapes the strings), rather than
   assembled by hand. *)
let print_michelson node =
  Format.asprintf
    "%a"
    Tezos_micheline.Micheline_printer.print_expr
    (Tezos_micheline.Micheline_printer.printable
       Michelson_v1_primitives.string_of_prim
       (Tezos_micheline.Micheline.strip_locations node))

let render_keys_list keys =
  print_michelson
    (Tezos_micheline.Micheline.Seq
       (0, List.map Client_proto_context.keyring_entry_node keys))

let render_add_key_pair entry =
  print_michelson (Client_proto_context.keyring_entry_node entry)

let render_remove_key_string name =
  print_michelson (Tezos_micheline.Micheline.String (0, name))

let keyring_admin_call (cctxt : #Protocol_client_context.full) ~chain ~block
    ~source ~src_pk ~src_sk ?confirmations ?dry_run ?verbose_signing ?key_name
    ?fee ~fee_parameter ~entrypoint ~arg () =
  let open Lwt_result_syntax in
  (* The entrypoints of the keyring are called by self-transactions: the
     protocol rejects calls whose sender is not the account itself. *)
  let* _ =
    transfer
      cctxt
      ~chain
      ~block
      ?confirmations
      ?dry_run
      ?verbose_signing
      ?branch:None
      ~source
      ?key_name
      ~src_pk
      ~src_sk
      ~destination:(Contract.Implicit source)
      ~entrypoint:(Entrypoint.of_string_strict_exn entrypoint)
      ~arg
      ~amount:Tez.zero
      ?fee
      ~fee_parameter
      ()
  in
  return_unit

(* The source of a manager operation: an implicit account, pkh-backed or
   tza. Anything the key-hash parameter ([Client_keys.Public_key_hash]: a
   key alias, [file:], [text:]...) resolves keeps resolving identically;
   only when it fails is the argument read as a tza address (inline, or
   in a [file:] or [text:]) or as the contract alias of a tza account,
   which have no key alias. A key alias and a contract alias of the same
   name are told apart with [key:<alias>] and [contract:<alias>]. *)
let parse_implicit_source (cctxt : #Client_context.full) s =
  let open Lwt_result_syntax in
  let implicit = function
    | Contract.Implicit account -> return account
    | Contract.Originated _ -> failwith "%s is not an implicit account" s
  in
  match String.split ~limit:1 ':' s with
  | ["key"; alias] ->
      let* pkh = Client_keys.Public_key_hash.find cctxt alias in
      return (Implicit_account_repr.of_pkh pkh)
  | ["contract"; alias] ->
      let* contract = Raw_contract_alias.find cctxt alias in
      implicit contract
  | prefixed -> (
      let*! pkh = Client_keys.Public_key_hash.parse_source_string cctxt s in
      match pkh with
      | Ok pkh -> return (Implicit_account_repr.of_pkh pkh)
      | Error _ as pkh_error -> (
          let tza_literal text =
            match Implicit_account_repr.of_b58check_opt (String.trim text) with
            | Some account -> return (Contract.Implicit account)
            | None -> failwith "not a tza address"
          in
          let*! contract =
            match prefixed with
            | ["file"; path] ->
                let* content = cctxt#read_file path in
                tza_literal content
            | ["text"; text] -> tza_literal text
            | _ -> Contract_alias.find_destination cctxt s
          in
          match contract with
          | Ok (Contract.Implicit account)
            when Implicit_account_repr.is_tza account ->
              return account
          | Ok _ | Error _ -> Lwt.return pkh_error))

let implicit_source_autocomplete cctxt =
  let open Lwt_result_syntax in
  let* keys = Client_keys.Public_key_hash.autocomplete cctxt in
  let* contracts = Raw_contract_alias.load cctxt in
  let tza_aliases =
    List.filter_map
      (function
        | name, Contract.Implicit account
          when Implicit_account_repr.is_tza account ->
            Some name
        | _ -> None)
      contracts
  in
  return (keys @ tza_aliases)

let implicit_source_parameter () =
  Tezos_clic.parameter
    ~autocomplete:implicit_source_autocomplete
    parse_implicit_source

let implicit_source_desc desc =
  desc
  ^ "\n\
     Can be a key alias, a file or a raw key hash literal (as a key hash \
     source), or else a tza address (raw, or in a file) or the alias of a tza \
     account. Use 'key:<alias>' (a key alias) or 'contract:<alias>' (a \
     contract alias) when a key alias and a contract alias have the same name."

let implicit_source_param ?(name = "src") ?(desc = "source account") next =
  Tezos_clic.param
    ~name
    ~desc:(implicit_source_desc desc)
    (implicit_source_parameter ())
    next

let implicit_source_arg ~long ~placeholder ~doc () =
  Tezos_clic.arg
    ~long
    ~placeholder
    ~doc:(implicit_source_desc doc)
    (implicit_source_parameter ())

let named_key_param next =
  let name = "named_key" in
  let desc =
    Format.asprintf
      "%s\n\
       Format: '<key_name>=<key>'\n\
       <key_name> will be the name recorded for the key in the keyring of the \
       account.\n\
       <key> can be an alias or public key hash for a key known to the client, \
       or a file. If the parameter is not a known alias, the client will look \
       for a file, and if it does not exist, the argument will be read as a \
       raw public key hash.\n\
       Use '<key_name>=alias:<alias>', '<key_name>=file:<path>' or \
       '<key_name>=text:<pkh>' to disable autodetect."
      name
  in
  Tezos_clic.param ~name ~desc (Tezos_clic.parameter parse_named_key) next

let salt_arg =
  Tezos_clic.arg
    ~long:"salt"
    ~placeholder:"hex"
    ~doc:
      "hex-encoded salt for the tza address derivation. When computing an \
       address without it, a random 32-byte salt is generated and printed: \
       keep it, the address cannot be re-derived without it. Required by [init \
       tza account]."
    (Tezos_clic.parameter (fun _ s ->
         let s =
           Option.value ~default:s (String.remove_prefix ~prefix:"0x" s)
         in
         match Hex.to_bytes (`Hex s) with
         | Some b when Bytes.length b <= 32 -> Lwt_result_syntax.return b
         | Some _ -> failwith "The salt must be at most 32 bytes long."
         | None -> failwith "Invalid hex-encoded salt: %S" s))

let rescue_key_param next =
  Public_key.source_param
    ~name:"rescue_key"
    ~desc:
      "rescue key of the account: an SLH-DSA key of the wallet (see [gen keys \
       <alias> --sig slhdsa])"
    next

let rescue_public_key (pk_uri, public_key) =
  match public_key with
  | Some pk -> Lwt_result_syntax.return pk
  | None -> Client_keys.public_key pk_uri

let acknowledgment_signature_arg =
  Tezos_clic.arg
    ~long:"acknowledgment-signature"
    ~placeholder:"signature"
    ~doc:
      "the signature of the acknowledgment statement (see [show upgrade \
       acknowledgment]) by the key of the account, e.g. from [sign bytes] or a \
       wallet; by default, signed with the key of the account if the wallet \
       holds it"
    (Tezos_clic.parameter (fun _ s ->
         match Signature.of_b58check_opt s with
         | Some signature -> Lwt_result_syntax.return signature
         | None -> failwith "invalid signature %s" s))

let yes_switch =
  Tezos_clic.switch
    ~long:"yes"
    ~short:'y'
    ~doc:
      "accept the acknowledgment statement without the question; the statement \
       is printed all the same"
    ()

(* Ask on stdin, whatever it is (a terminal, a pipe or a file), whether the
   key of [source] signs the acknowledgment statement. An empty answer is a
   no; no answer at all (end of file) fails. *)
let rec confirm_acknowledgment (cctxt : Protocol_client_context.full) ~source =
  let open Lwt_result_syntax in
  let* answer =
    Lwt.catch
      (fun () ->
        cctxt#prompt
          "Sign this statement and upgrade %s? (y/N): "
          (Implicit_account_repr.to_b58check source))
      (function
        | End_of_file ->
            failwith
              "no answer to the acknowledgment question on stdin: pass --yes \
               (-y) to accept the statement"
        | exn -> Lwt.reraise exn)
  in
  match String.lowercase_ascii (String.trim answer) with
  | "y" | "yes" -> return_unit
  | "" | "n" | "no" -> failwith "upgrade canceled"
  | _ -> confirm_acknowledgment cctxt ~source

let commands_rw () =
  let open Client_proto_programs in
  let open Tezos_micheline in
  let open Tezos_clic in
  [
    command
      ~group
      ~desc:
        "Compute the counterfactual (tza) address committed by a keyring and a \
         salt: tza = Blake2b-20(keyring_code_hash \xe2\x80\x96 \
         initial_storage_bytes \xe2\x80\x96 salt). Pure off-chain derivation: \
         no node access is needed and the address exists before the account \
         does. The keyring must hold an SLH-DSA key named [rescue_key]. Commit \
         it on-chain with [init tza account]."
      (args1 salt_arg)
      (prefixes ["compute"; "tza"; "address"; "from"; "keys"]
      @@ Tezos_clic.seq_of_param named_key_param)
      (fun salt named_keys (cctxt : Protocol_client_context.full) ->
        let open Lwt_result_syntax in
        let*! () =
          if List.is_empty named_keys then
            cctxt#error
              "A tza account commits to at least one key: the protocol rejects \
               an empty keyring."
          else Lwt.return_unit
        in
        let* keys =
          List.map_es
            (fun (key_name, pkh) ->
              let* pk = Injection.wallet_public_key cctxt pkh in
              return (key_name, pk))
            named_keys
        in
        let salt, salt_was_generated =
          match salt with
          | Some s -> (s, false)
          | None -> (Tezos_crypto.Rand.generate 32, true)
        in
        (* The keyring is checked as the protocol does: an address whose
           keyring the protocol refuses (e.g. without a rescue key) cannot
           be committed. *)
        let*? (_ : Authenticator_repr.keys) =
          Environment.wrap_tzresult
            (Authenticator.keyring_of_initial_storage
               (Tza_account.initial_storage_expr ~keys))
        in
        let*? tza = Tza_account.derive ~keys ~salt in
        let (`Hex salt_hex) = Hex.of_bytes salt in
        let (`Hex storage_hex) =
          Hex.of_bytes (Tza_account.initial_storage_bytes ~keys)
        in
        let*! () =
          cctxt#message
            "tza address: %s@.salt: 0x%s%s@.initial storage (Optimized form): \
             0x%s@.authenticator_code_hash: %s"
            (Implicit_account_repr.to_b58check tza)
            salt_hex
            (if salt_was_generated then
               " (generated; keep it to re-derive the address)"
             else "")
            storage_hex
            (Protocol.Script_expr_hash.to_b58check
               Tza_account.authenticator_code_hash)
        in
        return_unit);
    command
      ~group
      ~desc:
        "Commit a counterfactual (tza) account on-chain with an Init_account \
         operation. The address is derived from the supplied keyring and salt \
         (see [compute tza address from keys]); the operation's source is that \
         address, its fees are paid from the account's own balance (pre-fund \
         it with a plain transfer first), and its signature is produced by the \
         keyring entry selected with [--signing-key] (default: the reserved \
         [default] entry). All keys of the keyring come with their proofs of \
         possession, signed by their secret keys in the wallet. The keyring \
         must hold the rescue key of the account, an SLH-DSA key named \
         [rescue_key] (made with [gen keys <alias> --sig slhdsa]). The \
         committed address is remembered under <new> in the contracts alias \
         table. With [--dry-run], the client signs and preapplies the \
         operation without injecting it. Signing may require passwords or \
         access to remote signers."
      (args7
         fee_arg
         dry_run_switch
         verbose_signing_switch
         fee_parameter_args
         salt_arg
         (Tezos_clic.arg
            ~long:"signing-key"
            ~placeholder:"key_name"
            ~doc:
              "name of the keyring entry that signs the Init_account (default: \
               \"default\"); its secret key must be in the wallet"
            (Tezos_clic.parameter (fun _ s -> Lwt_result_syntax.return s)))
         (Tezos_clic.switch
            ~long:"force"
            ~doc:
              "overwrite an existing contract alias, and allow an alias which \
               is also the name of a key alias"
            ()))
      (prefixes ["init"; "tza"; "account"]
      @@ Client_proto_contracts.Raw_contract_alias.fresh_alias_param
           ~name:"new"
           ~desc:"name of the new tza account alias"
      @@ prefixes ["with"; "keys"]
      @@ Tezos_clic.seq_of_param named_key_param)
      (fun ( fee,
             dry_run,
             verbose_signing,
             fee_parameter,
             salt,
             signing_key,
             force )
           alias_name
           named_keys
           (cctxt : Protocol_client_context.full)
         ->
        let open Lwt_result_syntax in
        let*! () =
          if List.is_empty named_keys then
            cctxt#error
              "A tza account commits to at least one key: the protocol rejects \
               an empty keyring."
          else Lwt.return_unit
        in
        let* alias_name =
          Client_proto_contracts.Raw_contract_alias.of_fresh
            cctxt
            force
            alias_name
        in
        (* A contract alias and a key alias of the same name designate
           different accounts to different commands (a transfer resolves the
           contract alias first, a manager command the key alias first):
           refuse to create this ambiguity before the account is
           committed. *)
        let* () =
          if force then return_unit
          else
            let* key_alias = Client_keys.Public_key_hash.mem cctxt alias_name in
            if key_alias then
              failwith
                "A key alias named %s exists: some commands would designate \
                 the key account and others the tza account by this name. \
                 Choose another name, or use --force (and then designate them \
                 by 'key:%s' and 'contract:%s')."
                alias_name
                alias_name
                alias_name
            else return_unit
        in
        let* keys =
          List.map_es
            (fun (key_name, pkh) ->
              let* pk = Injection.wallet_public_key cctxt pkh in
              return (key_name, pk))
            named_keys
        in
        (* The account pays its own fees, so it must have been funded at
           the address derived with a salt the user already knows: a fresh
           random salt would commit an empty address. *)
        let* salt =
          match salt with
          | Some s -> return s
          | None ->
              failwith
                "Argument --salt is required: use the salt the funded tza \
                 address was computed with (see [compute tza address from \
                 keys])."
        in
        let* tza, _oph =
          Client_proto_context.init_tza_account
            cctxt
            ~chain:cctxt#chain
            ~block:cctxt#block
            ?confirmations:cctxt#confirmations
            ~dry_run
            ~verbose_signing
            ?fee
            ?signing_key
            ~keys
            ~salt
            ~fee_parameter
            ()
        in
        let* () =
          if dry_run then return_unit
          else
            Client_proto_contracts.Raw_contract_alias.add
              ~force
              cctxt
              alias_name
              (Contract.Implicit tza)
        in
        let (`Hex salt_hex) = Hex.of_bytes salt in
        let*! () =
          if dry_run then
            cctxt#message
              "tza account %s (dry run: not committed, alias %s not \
               saved)@.salt: 0x%s"
              (Implicit_account_repr.to_b58check tza)
              alias_name
              salt_hex
          else
            cctxt#message
              "tza account %s committed as %s@.salt: 0x%s"
              (Implicit_account_repr.to_b58check tza)
              alias_name
              salt_hex
        in
        return_unit);
    command
      ~group
      ~desc:
        "Upgrade an implicit account to a stateful account, keeping its \
         address: it calls the upgrader contract, which replaces its manager \
         key by a keyring holding this key, named [default], and the given \
         SLH-DSA key, named [rescue_key]; the key of the account signs its \
         acknowledgment, and the rescue key its proof of possession. If the \
         key of the account is not revealed and no fee is given, the operation \
         reveals it first. From then on, its operations are authorized by its \
         keyring; other keys are added with [set keys for]. Before anything is \
         signed, the client prints the acknowledgment statement and asks on \
         stdin whether to sign it, unless [--yes] is given; without an answer \
         (e.g. stdin closed), it fails. The question is printed on stdout, and \
         the password of an encrypted key is read from the same stdin as the \
         answer: scripts pass [--yes]. With [--dry-run], the client signs and \
         preapplies the operation without injecting it. Signing may require \
         passwords or access to remote signers."
      (args5
         fee_arg
         dry_run_switch
         verbose_signing_switch
         fee_parameter_args
         yes_switch)
      (prefixes ["upgrade"]
      @@ Public_key_hash.source_param
           ~name:"src"
           ~desc:"implicit account to upgrade"
      @@ prefixes ["to"; "stateful"; "account"; "with"; "rescue"; "key"]
      @@ rescue_key_param @@ stop)
      (fun (fee, dry_run, verbose_signing, fee_parameter, yes)
           source
           rescue_key
           (cctxt : Protocol_client_context.full)
         ->
        let open Lwt_result_syntax in
        (* The wallet checks of [upgrade_account] run before the question (they
           need no RPC to the node): the user is not asked to sign for an
           account whose key the wallet cannot use. [get_key] can ask a remote
           signer for the public key, but signs nothing. *)
        let* _pkh, src_pk, src_sk = Client_keys.get_key cctxt source in
        let source = Implicit_account_repr.of_pkh source in
        let*? () = Injection.check_address_key ~source src_pk in
        (* Nor for an account which is a stateful account already. *)
        let* authenticator_hash =
          Plugin.Alpha_services.Contract.authenticator_hash
            cctxt
            (cctxt#chain, cctxt#block)
            source
        in
        let* () =
          match authenticator_hash with
          | None -> return_unit
          | Some _ ->
              failwith
                "%s is a stateful account already"
                (Implicit_account_repr.to_b58check source)
        in
        let* rescue_key = rescue_public_key rescue_key in
        (* The statement whose bytes [upgrade_account] signs: same chain,
           account and rescue key. *)
        let* statement, _bytes =
          Client_proto_context.upgrade_acknowledgment
            cctxt
            ~chain:cctxt#chain
            ~source
            ~rescue_key
        in
        let*! () = cctxt#message "Acknowledgment statement: %s" statement in
        (* The question comes before any signing: a remote or hardware signer
           is asked to sign the statement only after the user accepted it. *)
        let* () =
          if yes then return_unit else confirm_acknowledgment cctxt ~source
        in
        let* (_ : Operation_hash.t) =
          Client_proto_context.upgrade_account
            cctxt
            ~chain:cctxt#chain
            ~block:cctxt#block
            ?confirmations:cctxt#confirmations
            ~dry_run
            ~verbose_signing
            ?fee
            ~src_keys:(src_pk, src_sk)
            ~source
            ~rescue_key
            ~fee_parameter
            ()
        in
        return_unit);
    command
      ~group
      ~desc:
        "Show the statement which the key of an implicit account signs to \
         acknowledgment to its upgrade to a stateful account with an SLH-DSA \
         rescue key, and the bytes it signs: the packed statement (a Micheline \
         payload, as signed by the sign-payload flow of wallets, or [sign \
         bytes]). Signs nothing."
      no_options
      (prefixes ["show"; "upgrade"; "acknowledgment"; "for"]
      @@ Public_key_hash.source_param
           ~name:"src"
           ~desc:"implicit account to upgrade"
      @@ prefixes ["with"; "rescue"; "key"]
      @@ rescue_key_param @@ stop)
      (fun () source rescue_key (cctxt : Protocol_client_context.full) ->
        let open Lwt_result_syntax in
        let* rescue_key = rescue_public_key rescue_key in
        let* statement, bytes =
          Client_proto_context.upgrade_acknowledgment
            cctxt
            ~chain:cctxt#chain
            ~source:(Implicit_account_repr.of_pkh source)
            ~rescue_key
        in
        let (`Hex hex) = Hex.of_bytes bytes in
        let*! () = cctxt#message "Statement: %s@.Bytes: 0x%s" statement hex in
        return_unit);
    command
      ~group
      ~desc:
        "Show the call with which an implicit account upgrades to a stateful \
         account holding its own key: the address of the upgrader contract, \
         its entrypoint and its parameter (the rescue key with its proof of \
         possession, and the acknowledgment of the account, see [show upgrade \
         acknowledgment]). Any wallet able to call a smart contract can make \
         this call, a transaction of 0 tez from the account. The wallet must \
         hold the secret key of the rescue key. Without a acknowledgment (the \
         wallet does not hold the key of the account and no \
         --acknowledgment-signature is given), it shows the acknowledgment \
         statement and its bytes only, and signs nothing."
      (args1 acknowledgment_signature_arg)
      (prefixes ["show"; "upgrade"; "parameter"; "for"]
      @@ Public_key_hash.source_param
           ~name:"src"
           ~desc:"implicit account to upgrade"
      @@ prefixes ["with"; "rescue"; "key"]
      @@ rescue_key_param @@ stop)
      (fun acknowledgment_signature
           source
           rescue_key
           (cctxt : Protocol_client_context.full)
         ->
        let open Lwt_result_syntax in
        let source = Implicit_account_repr.of_pkh source in
        let* rescue_key = rescue_public_key rescue_key in
        let* statement, bytes =
          Client_proto_context.upgrade_acknowledgment
            cctxt
            ~chain:cctxt#chain
            ~source
            ~rescue_key
        in
        let* upgrader, parameter =
          Client_proto_context.upgrade_parameter
            cctxt
            ~chain:cctxt#chain
            ~block:cctxt#block
            ~source
            ~rescue_key
            ?acknowledgment_signature
            ()
        in
        let (`Hex hex) = Hex.of_bytes bytes in
        let*! () =
          cctxt#message
            "Statement: %s@.Bytes: 0x%s@.Upgrader: %a@.Entrypoint: \
             upgrade@.Amount: 0@.Parameter: %s"
            statement
            hex
            Contract_hash.pp
            upgrader
            (Option.value
               parameter
               ~default:
                 "(none: the wallet does not hold the key of the account; pass \
                  the signature of the bytes above with \
                  --acknowledgment-signature)")
        in
        return_unit);
    command
      ~group
      ~desc:"Set the delegate of a contract."
      (args7
         fee_arg
         dry_run_switch
         verbose_signing_switch
         simulate_switch
         fee_parameter_args
         initial_stake_arg
         key_name_arg)
      (prefixes ["set"; "delegate"; "for"]
      @@ Contract_alias.destination_param ~name:"src" ~desc:"source contract"
      @@ prefix "to"
      @@ Public_key_hash.source_param
           ~name:"dlgt"
           ~desc:"new delegate of the contract"
      @@ stop)
      (fun ( fee,
             dry_run,
             verbose_signing,
             simulation,
             fee_parameter,
             amount,
             key_name )
           contract
           delegate
           (cctxt : Protocol_client_context.full)
         ->
        let open Lwt_result_syntax in
        match contract with
        | Originated contract ->
            (* Signed by the manager of the managed contract (see
               [transfer_command]). *)
            let* source =
              Managed_contract.get_contract_manager cctxt contract
            in
            let* src_pk, src_sk =
              source_signing_key
                cctxt
                ~chain:cctxt#chain
                ~block:cctxt#block
                ?key_name
                source
            in
            let*! errors =
              Managed_contract.set_delegate
                cctxt
                ~chain:cctxt#chain
                ~block:cctxt#block
                ?confirmations:cctxt#confirmations
                ~dry_run
                ~verbose_signing
                ~simulation
                ~fee_parameter
                ?fee
                ~source
                ?key_name
                ~src_pk
                ~src_sk
                contract
                (Some delegate)
            in
            let*! (_ :
                    (Operation_hash.t
                    * _ contents
                    * _ Apply_results.contents_result)
                    option) =
              report_michelson_errors
                ~no_print_source:true
                ~msg:"Setting delegate through entrypoints failed."
                cctxt
                errors
            in
            return_unit
        | Implicit mgr ->
            let* src_pk, manager_sk =
              source_signing_key
                cctxt
                ~chain:cctxt#chain
                ~block:cctxt#block
                ?key_name
                mgr
            in
            let* _ =
              set_delegate
                cctxt
                ~chain:cctxt#chain
                ~block:cctxt#block
                ?confirmations:cctxt#confirmations
                ~dry_run
                ~verbose_signing
                ~simulation
                ~fee_parameter
                ?fee
                ?amount
                mgr
                (Some delegate)
                ?key_name
                ~src_pk
                ~manager_sk
            in
            return_unit);
    command
      ~group
      ~desc:"Withdraw the delegate from a contract."
      (args5
         fee_arg
         dry_run_switch
         verbose_signing_switch
         fee_parameter_args
         key_name_arg)
      (prefixes ["withdraw"; "delegate"; "from"]
      @@ Contract_alias.destination_param ~name:"src" ~desc:"source contract"
      @@ stop)
      (fun (fee, dry_run, verbose_signing, fee_parameter, key_name)
           contract
           (cctxt : Protocol_client_context.full)
         ->
        let open Lwt_result_syntax in
        match contract with
        | Originated contract ->
            (* Signed by the manager of the managed contract (see
               [transfer_command]). *)
            let* source =
              Managed_contract.get_contract_manager cctxt contract
            in
            let* src_pk, src_sk =
              source_signing_key
                cctxt
                ~chain:cctxt#chain
                ~block:cctxt#block
                ?key_name
                source
            in
            let*! errors =
              Managed_contract.set_delegate
                cctxt
                ~chain:cctxt#chain
                ~block:cctxt#block
                ?confirmations:cctxt#confirmations
                ~dry_run
                ~verbose_signing
                ~fee_parameter
                ?fee
                ~source
                ?key_name
                ~src_pk
                ~src_sk
                contract
                None
            in
            let*! (_ : _ Injection.result option) =
              report_michelson_errors
                ~no_print_source:true
                ~msg:"Withdrawing delegate through entrypoints failed."
                cctxt
                errors
            in
            return_unit
        | Implicit mgr ->
            let* src_pk, manager_sk =
              source_signing_key
                cctxt
                ~chain:cctxt#chain
                ~block:cctxt#block
                ?key_name
                mgr
            in
            let* (_ : _ * _ * _) =
              set_delegate
                cctxt
                ~chain:cctxt#chain
                ~block:cctxt#block
                ?confirmations:cctxt#confirmations
                ~dry_run
                ~verbose_signing
                ~fee_parameter
                mgr
                None
                ?fee
                ?key_name
                ~src_pk
                ~manager_sk
            in
            return_unit);
    command
      ~group
      ~desc:"Launch a smart contract on the blockchain."
      (args12
         fee_arg
         dry_run_switch
         verbose_signing_switch
         gas_limit_arg
         safety_guard_arg
         storage_limit_arg
         delegate_arg
         (Client_keys.force_switch ())
         init_arg
         no_print_source_flag
         fee_parameter_args
         key_name_arg)
      (prefixes ["originate"; "contract"]
      @@ Raw_contract_alias.fresh_alias_param
           ~name:"new"
           ~desc:"name of the new contract"
      @@ prefix "transferring"
      @@ tez_param ~name:"qty" ~desc:"amount taken from source"
      @@ prefix "from"
      @@ implicit_source_param ~name:"src" ~desc:"name of the source contract"
      @@ prefix "running"
      @@ Program.source_param
           ~name:"prg"
           ~desc:
             "script of the account\n\
              Combine with -init if the storage type is not unit."
      @@ stop)
      (fun ( fee,
             dry_run,
             verbose_signing,
             gas_limit,
             safety_guard,
             storage_limit,
             delegate,
             force,
             initial_storage,
             no_print_source,
             fee_parameter,
             key_name )
           alias_name
           balance
           source
           program
           (cctxt : Protocol_client_context.full)
         ->
        let open Lwt_result_syntax in
        let* alias_name = Raw_contract_alias.of_fresh cctxt force alias_name in
        let* {expanded = code; _} =
          Lwt.return (Micheline_parser.no_parsing_error program)
        in
        let* src_pk, src_sk =
          source_signing_key
            cctxt
            ~chain:cctxt#chain
            ~block:cctxt#block
            ?key_name
            source
        in
        let*! errors =
          originate_contract
            cctxt
            ~chain:cctxt#chain
            ~block:cctxt#block
            ?confirmations:cctxt#confirmations
            ~dry_run
            ~verbose_signing
            ?fee
            ?gas_limit
            ?safety_guard
            ?storage_limit
            ~delegate
            ~initial_storage
            ~balance
            ~source
            ?key_name
            ~src_pk
            ~src_sk
            ~code
            ~fee_parameter
            ()
        in
        let*! o =
          report_michelson_errors
            ~no_print_source
            ~msg:"origination simulation failed"
            cctxt
            errors
        in
        match o with
        | None -> return_unit
        | Some (_res, contract) ->
            if dry_run then return_unit
            else save_contract ~force cctxt alias_name contract);
    command
      ~group
      ~desc:
        "Execute multiple transfers from a single source account.\n\
         If one of the transfers fails, none of them get executed."
      (args15
         default_fee_arg
         dry_run_switch
         verbose_signing_switch
         simulate_switch
         force_switch
         default_gas_limit_arg
         safety_guard_arg
         default_storage_limit_arg
         counter_arg
         default_arg_arg
         no_print_source_flag
         fee_parameter_args
         default_entrypoint_arg
         replace_by_fees_arg
         key_name_arg)
      (prefixes ["multiple"; "transfers"; "from"]
      @@ Contract_alias.destination_param
           ~name:"src"
           ~desc:"name of the source contract"
      @@ prefix "using"
      @@ json_encoded_param
           ~name:"transfers.json"
           ~desc:
             "List of operations originating from the source contract in JSON \
              format (from a file or directly inlined). The input JSON must be \
              an array of objects of the form: '[ {\"destination\": dst, \
              \"amount\": qty (, <field>: <val> ...) } (, ...) ]', where an \
              optional <field> can either be \"fee\", \"gas-limit\", \
              \"storage-limit\", \"arg\", or \"entrypoint\"."
           ~pp_error:(fun json fmt exn ->
             match (json, exn) with
             | `A lj, Data_encoding.Json.Cannot_destruct ([`Index n], exn) ->
                 Format.fprintf
                   fmt
                   "Invalid transfer at index %i: %a %a"
                   n
                   (fun ppf -> Data_encoding.Json.print_error ppf)
                   exn
                   (Format.pp_print_option Data_encoding.Json.pp)
                   (List.nth_opt lj n)
             | _, (Data_encoding.Json.Cannot_destruct _ as exn) ->
                 Format.fprintf
                   fmt
                   "Invalid transfer file: %a %a"
                   (fun ppf -> Data_encoding.Json.print_error ppf)
                   exn
                   Data_encoding.Json.pp
                   json
             | _, exn -> raise exn
             (* this case can't happen because only `Cannot_destruct` error are
                given to this pp *))
           (Data_encoding.list
              Client_proto_context.batch_transfer_operation_encoding)
      @@ stop)
      (fun ( fee,
             dry_run,
             verbose_signing,
             simulation,
             force,
             gas_limit,
             safety_guard,
             storage_limit,
             counter,
             arg,
             no_print_source,
             fee_parameter,
             entrypoint,
             replace_by_fees,
             key_name )
           source
           operations
           cctxt
         ->
        (* When --force is used we want to inject the transfer even if it fails.
           In that case we cannot rely on simulation to compute limits and fees
           so we require the corresponding options to be set. *)
        let open Lwt_result_syntax in
        let check_force_dependency name = function
          | None ->
              cctxt#error
                "When the --force switch is used, the %s option is required."
                name
          | _ -> Lwt.return_unit
        in
        let*! () =
          if force && not simulation then
            let*! () = check_force_dependency "--default-gas-limit" gas_limit in
            let*! () =
              check_force_dependency "--default-storage-limit" storage_limit
            in
            check_force_dependency "--default-fee" fee
          else Lwt.return_unit
        in
        let prepare i =
          prepare_batch_operation
            cctxt
            ?arg
            ?fee
            ?gas_limit
            ?storage_limit
            ?entrypoint
            source
            i
        in
        match operations with
        | [] -> cctxt#error "Empty operation list"
        | operations ->
            let* source =
              match source with
              | Originated contract ->
                  (* Signed by the manager of the managed contract (see
                     [transfer_command]). *)
                  Managed_contract.get_contract_manager cctxt contract
              | Implicit source -> return source
            in
            let* src_pk, src_sk =
              source_signing_key
                cctxt
                ~chain:cctxt#chain
                ~block:cctxt#block
                ?key_name
                source
            in
            let* contents = List.mapi_ep prepare operations in
            let (Manager_list contents) =
              Annotated_manager_operation.manager_of_list contents
            in
            let*! errors =
              Injection.inject_manager_operation
                cctxt
                ~chain:cctxt#chain
                ~block:cctxt#block
                ?confirmations:cctxt#confirmations
                ~dry_run
                ~verbose_signing
                ~simulation
                ~force
                ~source
                ~fee:(Limit.of_option fee)
                ~gas_limit:(Limit.of_option gas_limit)
                ~storage_limit:(Limit.of_option storage_limit)
                ?safety_guard
                ?counter
                ?key_name
                ~src_pk
                ~src_sk
                ~replace_by_fees
                ~fee_parameter
                contents
            in
            let*! (_ :
                    (Operation_hash.t
                    * packed_operation
                    * _ contents_list
                    * _ Apply_results.contents_result_list)
                    option) =
              report_michelson_errors
                ~no_print_source
                ~msg:"multiple transfers simulation failed"
                cctxt
                errors
            in
            return_unit);
    command
      ~group
      ~desc:"Execute an Epoxy origination operation.\n"
      (args15
         force_switch
         default_fee_arg
         dry_run_switch
         verbose_signing_switch
         simulate_switch
         default_gas_limit_arg
         safety_guard_arg
         default_storage_limit_arg
         counter_arg
         default_arg_arg
         no_print_source_flag
         fee_parameter_args
         default_entrypoint_arg
         replace_by_fees_arg
         key_name_arg)
      (prefixes ["originate"; "epoxy"]
      @@ Epoxy_alias.fresh_alias_param
           ~name:"epoxy"
           ~desc:"Fresh name for an Epoxy rollup"
      @@ prefix "from"
      @@ Client_keys.Public_key_hash.source_param
           ~name:"src"
           ~desc:"name of the source contract"
      @@ prefix "public_parameters"
      @@ param
           ~name:"public_parameters"
           ~desc:"public_parameters"
           Zk_rollup_params.plonk_public_parameters_parameter
      @@ prefix "init_state"
      @@ param
           ~name:"init_state"
           ~desc:"init_state"
           Zk_rollup_params.state_parameter
      @@ prefix "circuits_info"
      @@ param
           ~name:"circuits_info"
           ~desc:"circuits_info"
           Zk_rollup_params.circuits_info_parameter
      @@ prefix "nb_ops"
      @@ param ~name:"nb_ops" ~desc:"nb_ops" int_parameter
      @@ stop)
      (fun ( force,
             fee,
             dry_run,
             verbose_signing,
             simulation,
             gas_limit,
             safety_guard,
             storage_limit,
             counter,
             _arg,
             _no_print_source,
             fee_parameter,
             _entrypoint,
             _replace_by_fees,
             key_name )
           alias
           source
           public_parameters
           init_state
           circuits_info
           nb_ops
           cctxt
         ->
        let open Lwt_result_syntax in
        let* src_pk, src_sk =
          source_signing_key
            cctxt
            ~chain:cctxt#chain
            ~block:cctxt#block
            ?key_name
            (Implicit_account_repr.of_pkh source)
        in
        let* _, _, res =
          zk_rollup_originate
            cctxt
            ~chain:cctxt#chain
            ~block:cctxt#block
            ~dry_run
            ~verbose_signing
            ?fee
            ?gas_limit
            ?safety_guard
            ?storage_limit
            ?counter
            ?confirmations:cctxt#confirmations
            ~simulation
            ~source:(Protocol.Implicit_account_repr.of_pkh source)
            ?key_name
            ~src_pk
            ~src_sk
            ~fee_parameter
            ~public_parameters
            ~circuits_info
            ~init_state
            ~nb_ops
            ()
        in
        let*? res =
          match res with
          | Apply_results.Manager_operation_result
              {
                operation_result =
                  Apply_operation_result.Applied
                    (Apply_results.Zk_rollup_origination_result
                       {originated_zk_rollup; _});
                _;
              } ->
              Ok originated_zk_rollup
          | _ -> error_with "Epoxy rollup was not correctly originated"
        in
        let* alias_name = Epoxy_alias.of_fresh cctxt force alias in
        save_zk_rollup ~force cctxt alias_name res);
    command
      ~group
      ~desc:"Execute an Epoxy publish operation.\n"
      (args14
         default_fee_arg
         dry_run_switch
         verbose_signing_switch
         simulate_switch
         default_gas_limit_arg
         safety_guard_arg
         default_storage_limit_arg
         counter_arg
         default_arg_arg
         no_print_source_flag
         fee_parameter_args
         default_entrypoint_arg
         replace_by_fees_arg
         key_name_arg)
      (prefixes ["epoxy"; "publish"; "from"]
      @@ Client_keys.Public_key_hash.source_param
           ~name:"src"
           ~desc:"name of the source contract"
      @@ prefix "rollup"
      @@ param ~name:"rollup" ~desc:"rollup" Zk_rollup_params.address_parameter
      @@ prefix "ops"
      @@ param ~name:"ops" ~desc:"ops" Zk_rollup_params.operations_parameter
      @@ stop)
      (fun ( fee,
             dry_run,
             verbose_signing,
             simulation,
             gas_limit,
             safety_guard,
             storage_limit,
             counter,
             _arg,
             _no_print_source,
             fee_parameter,
             _entrypoint,
             _replace_by_fees,
             key_name )
           source
           zk_rollup
           ops
           cctxt
         ->
        let open Lwt_result_syntax in
        let* src_pk, src_sk =
          source_signing_key
            cctxt
            ~chain:cctxt#chain
            ~block:cctxt#block
            ?key_name
            (Implicit_account_repr.of_pkh source)
        in
        let* _res =
          zk_rollup_publish
            cctxt
            ~chain:cctxt#chain
            ~block:cctxt#block
            ~dry_run
            ~verbose_signing
            ?fee
            ?gas_limit
            ?safety_guard
            ?storage_limit
            ?counter
            ?confirmations:cctxt#confirmations
            ~simulation
            ~source:(Protocol.Implicit_account_repr.of_pkh source)
            ?key_name
            ~src_pk
            ~src_sk
            ~fee_parameter
            ~zk_rollup
            ~ops
            ()
        in
        return_unit);
    command
      ~group
      ~desc:"Execute an Epoxy update operation.\n"
      (args14
         default_fee_arg
         dry_run_switch
         verbose_signing_switch
         simulate_switch
         default_gas_limit_arg
         safety_guard_arg
         default_storage_limit_arg
         counter_arg
         default_arg_arg
         no_print_source_flag
         fee_parameter_args
         default_entrypoint_arg
         replace_by_fees_arg
         key_name_arg)
      (prefixes ["epoxy"; "update"; "from"]
      @@ Client_keys.Public_key_hash.source_param
           ~name:"src"
           ~desc:"name of the source contract"
      @@ prefix "rollup"
      @@ param ~name:"rollup" ~desc:"rollup" Zk_rollup_params.address_parameter
      @@ prefix "update"
      @@ param ~name:"update" ~desc:"update" Zk_rollup_params.update_parameter
      @@ stop)
      (fun ( fee,
             dry_run,
             verbose_signing,
             simulation,
             gas_limit,
             safety_guard,
             storage_limit,
             counter,
             _arg,
             _no_print_source,
             fee_parameter,
             _entrypoint,
             _replace_by_fees,
             key_name )
           source
           zk_rollup
           update
           cctxt
         ->
        let open Lwt_result_syntax in
        let* src_pk, src_sk =
          source_signing_key
            cctxt
            ~chain:cctxt#chain
            ~block:cctxt#block
            ?key_name
            (Implicit_account_repr.of_pkh source)
        in
        let* _res =
          zk_rollup_update
            cctxt
            ~chain:cctxt#chain
            ~block:cctxt#block
            ~dry_run
            ~verbose_signing
            ?fee
            ?gas_limit
            ?safety_guard
            ?storage_limit
            ?counter
            ?confirmations:cctxt#confirmations
            ~simulation
            ~source:(Protocol.Implicit_account_repr.of_pkh source)
            ?key_name
            ~src_pk
            ~src_sk
            ~fee_parameter
            ~zk_rollup
            ~update
            ()
        in
        return_unit);
    command
      ~group
      ~desc:"Transfer tokens / call a smart contract."
      (args16
         fee_arg
         dry_run_switch
         verbose_signing_switch
         simulate_switch
         force_switch
         gas_limit_arg
         safety_guard_arg
         storage_limit_arg
         counter_arg
         arg_arg
         no_print_source_flag
         fee_parameter_args
         entrypoint_arg
         replace_by_fees_arg
         successor_level_arg
         key_name_arg)
      (prefixes ["transfer"]
      @@ tez_param ~name:"qty" ~desc:"amount taken from source"
      @@ prefix "from"
      @@ Contract_alias.destination_param
           ~name:"src"
           ~desc:"name of the source contract"
      @@ prefix "to"
      @@ Contract_alias.destination_param
           ~name:"dst"
           ~desc:"name/literal of the destination contract"
      @@ stop)
      (fun ( fee,
             dry_run,
             verbose_signing,
             simulation,
             force,
             gas_limit,
             safety_guard,
             storage_limit,
             counter,
             arg,
             no_print_source,
             fee_parameter,
             entrypoint,
             replace_by_fees,
             successor_level,
             key_name )
           amount
           source
           destination
           cctxt
         ->
        transfer_command
          amount
          source
          destination
          cctxt
          ( fee,
            dry_run,
            verbose_signing,
            simulation,
            force,
            gas_limit,
            safety_guard,
            storage_limit,
            counter,
            arg,
            no_print_source,
            fee_parameter,
            entrypoint,
            replace_by_fees,
            successor_level,
            key_name ));
    command
      ~group
      ~desc:"Register a global constant"
      (args8
         fee_arg
         dry_run_switch
         verbose_signing_switch
         simulate_switch
         fee_parameter_args
         storage_limit_arg
         counter_arg
         key_name_arg)
      (prefixes ["register"; "global"; "constant"]
      @@ global_constant_param
           ~name:"expression"
           ~desc:
             "Michelson expression to register. Note the value is not \
              typechecked before registration."
      @@ prefix "from"
      @@ implicit_source_param
           ~name:"src"
           ~desc:"name of the account registering the global constant"
      @@ stop)
      (fun ( fee,
             dry_run,
             verbose_signing,
             simulation,
             fee_parameter,
             storage_limit,
             counter,
             key_name )
           global_constant_str
           source
           cctxt
         ->
        let open Lwt_result_syntax in
        let* src_pk, src_sk =
          source_signing_key
            cctxt
            ~chain:cctxt#chain
            ~block:cctxt#block
            ?key_name
            source
        in
        let*! errors =
          register_global_constant
            cctxt
            ~chain:cctxt#chain
            ~block:cctxt#block
            ~dry_run
            ~verbose_signing
            ?fee
            ?storage_limit
            ?counter
            ?confirmations:cctxt#confirmations
            ~simulation
            ~source
            ?key_name
            ~src_pk
            ~src_sk
            ~fee_parameter
            ~constant:global_constant_str
            ()
        in
        let*! (_ : _ Injection.result option) =
          report_michelson_errors
            ~no_print_source:false
            ~msg:"register global constant simulation failed"
            cctxt
            errors
        in
        return_unit);
    command
      ~group
      ~desc:"Call a smart contract (same as 'transfer 0')."
      (args16
         fee_arg
         dry_run_switch
         verbose_signing_switch
         simulate_switch
         force_switch
         gas_limit_arg
         safety_guard_arg
         storage_limit_arg
         counter_arg
         arg_arg
         no_print_source_flag
         fee_parameter_args
         entrypoint_arg
         replace_by_fees_arg
         successor_level_arg
         key_name_arg)
      (prefixes ["call"]
      @@ Contract_alias.destination_param
           ~name:"dst"
           ~desc:"name/literal of the destination contract"
      @@ prefix "from"
      @@ Contract_alias.destination_param
           ~name:"src"
           ~desc:"name of the source contract"
      @@ stop)
      (fun ( fee,
             dry_run,
             verbose_signing,
             simulation,
             force,
             gas_limit,
             safety_guard,
             storage_limit,
             counter,
             arg,
             no_print_source,
             fee_parameter,
             entrypoint,
             replace_by_fees,
             successor_level,
             key_name )
           destination
           source
           cctxt
         ->
        let amount = Tez.zero in
        transfer_command
          amount
          source
          destination
          cctxt
          ( fee,
            dry_run,
            verbose_signing,
            simulation,
            force,
            gas_limit,
            safety_guard,
            storage_limit,
            counter,
            arg,
            no_print_source,
            fee_parameter,
            entrypoint,
            replace_by_fees,
            successor_level,
            key_name ));
    command
      ~group
      ~desc:
        "Stake the given amount for the source. The source must be a delegator \
         to be allowed to stake."
      (args14
         fee_arg
         dry_run_switch
         verbose_signing_switch
         simulate_switch
         force_switch
         gas_limit_arg
         safety_guard_arg
         storage_limit_arg
         counter_arg
         no_print_source_flag
         fee_parameter_args
         replace_by_fees_arg
         successor_level_arg
         key_name_arg)
      (prefix "stake"
      @@ tez_param ~name:"qty" ~desc:"amount staked from source"
      @@ prefix "for"
      @@ implicit_source_param ~name:"src" ~desc:"name of the source contract"
      @@ stop)
      (fun ( fee,
             dry_run,
             verbose_signing,
             simulation,
             force,
             gas_limit,
             safety_guard,
             storage_limit,
             counter,
             no_print_source,
             fee_parameter,
             replace_by_fees,
             successor_level,
             key_name )
           amount
           source
           cctxt
         ->
        let contract = Contract.Implicit source in
        let arg = None in
        let entrypoint = Some Entrypoint.stake in
        (* Show the stake that would actually be credited. *)
        let show_credited_stake () =
          let open Lwt_syntax in
          let* credited_res =
            simulated_staked_amount
              cctxt
              ~chain:cctxt#chain
              ~block:cctxt#block
              ~source
              ~amount
          in
          match credited_res with
          | Ok (Some credited) ->
              let diff_mutez =
                Int64.sub (Tez.to_mutez amount) (Tez.to_mutez credited)
              in
              cctxt#message
                "At the delegate's current conversion rate, staking %a will \
                 credit %a of stake to the staker%t."
                Tez.pp
                amount
                Tez.pp
                credited
                (fun ppf ->
                  if Int64.compare diff_mutez 0L > 0 then
                    Format.fprintf
                      ppf
                      " (%a lost to rounding)"
                      Tez.pp
                      (Tez.of_mutez_exn diff_mutez)
                  else Format.fprintf ppf "")
          | Ok None | Error _ -> Lwt.return_unit
        in
        let open Lwt_result_syntax in
        let*! () = show_credited_stake () in
        (* TODO #6162
           (unless --force)
              - check contract is delegated
              - check amount is positive
              - check contract is a baker if AI is not enabled *)
        transfer_command
          amount
          contract
          contract
          cctxt
          ( fee,
            dry_run,
            verbose_signing,
            simulation,
            force,
            gas_limit,
            safety_guard,
            storage_limit,
            counter,
            arg,
            no_print_source,
            fee_parameter,
            entrypoint,
            replace_by_fees,
            successor_level,
            key_name ));
    command
      ~group
      ~desc:
        "Unstake the given amount. If \"everything\" is given as amount, \
         unstakes everything from the staking balance. Unstaked tez remains \
         frozen for a set amount of cycles (the slashing period) after the \
         operation. Once this period is over, the operation \"finalize \
         unstake\" must be called for the funds to appear in the liquid \
         balance."
      (args14
         fee_arg
         dry_run_switch
         verbose_signing_switch
         simulate_switch
         force_switch
         gas_limit_arg
         safety_guard_arg
         storage_limit_arg
         counter_arg
         no_print_source_flag
         fee_parameter_args
         replace_by_fees_arg
         successor_level_arg
         key_name_arg)
      (prefix "unstake"
      @@ everything_or_tez_param
           ~name:"qty"
           ~desc:"amount to unstake from source"
      @@ prefix "for"
      @@ implicit_source_param ~name:"src" ~desc:"name of the source contract"
      @@ stop)
      (fun ( fee,
             dry_run,
             verbose_signing,
             simulation,
             force,
             gas_limit,
             safety_guard,
             storage_limit,
             counter,
             no_print_source,
             fee_parameter,
             replace_by_fees,
             successor_level,
             key_name )
           amount
           source
           cctxt
         ->
        let contract = Contract.Implicit source in
        let entrypoint = Some Entrypoint.unstake in
        (* TODO #6162
           (unless --force)
              - check contract is delegated
              - check contract has stake
              - check amount is positive
              - check contract is a baker if AI is not enabled
              - print a warning if effective stake is lower *)
        transfer_command
          amount
          contract
          contract
          cctxt
          ( fee,
            dry_run,
            verbose_signing,
            simulation,
            force,
            gas_limit,
            safety_guard,
            storage_limit,
            counter,
            None,
            no_print_source,
            fee_parameter,
            entrypoint,
            replace_by_fees,
            successor_level,
            key_name ));
    command
      ~group
      ~desc:
        "Transfer all the finalizable unstaked funds of the source to their \
         liquid balance."
      (args14
         fee_arg
         dry_run_switch
         verbose_signing_switch
         simulate_switch
         force_switch
         gas_limit_arg
         safety_guard_arg
         storage_limit_arg
         counter_arg
         no_print_source_flag
         fee_parameter_args
         replace_by_fees_arg
         successor_level_arg
         key_name_arg)
      (prefixes ["finalize"; "unstake"]
      @@ prefix "for"
      @@ implicit_source_param ~name:"src" ~desc:"name of the source contract"
      @@ stop)
      (fun ( fee,
             dry_run,
             verbose_signing,
             simulation,
             force,
             gas_limit,
             safety_guard,
             storage_limit,
             counter,
             no_print_source,
             fee_parameter,
             replace_by_fees,
             successor_level,
             key_name )
           source
           cctxt
         ->
        let contract = Contract.Implicit source in
        let arg = None in
        let amount = Tez.zero in
        let entrypoint = Some Entrypoint.finalize_unstake in
        (* TODO #6162
           (unless --force)
              - check contract has finalizable unstake requests
        *)
        transfer_command
          amount
          contract
          contract
          cctxt
          ( fee,
            dry_run,
            verbose_signing,
            simulation,
            force,
            gas_limit,
            safety_guard,
            storage_limit,
            counter,
            arg,
            no_print_source,
            fee_parameter,
            entrypoint,
            replace_by_fees,
            successor_level,
            key_name ));
    (* Start: sTEZ client commands *)
    command
      ~group
      ~desc:"Deposit the given amount of tez into the CLST contract."
      (args14
         fee_arg
         dry_run_switch
         verbose_signing_switch
         simulate_switch
         force_switch
         gas_limit_arg
         safety_guard_arg
         storage_limit_arg
         counter_arg
         no_print_source_flag
         fee_parameter_args
         replace_by_fees_arg
         successor_level_arg
         key_name_arg)
      (prefixes ["stez"; "deposit"]
      @@ tez_param ~name:"qty" ~desc:"amount deposited from source"
      @@ prefix "for"
      @@ implicit_source_param ~name:"src" ~desc:"name of the source contract"
      @@ stop)
      (fun ( fee,
             dry_run,
             verbose_signing,
             simulation,
             force,
             gas_limit,
             safety_guard,
             storage_limit,
             counter,
             no_print_source,
             fee_parameter,
             replace_by_fees,
             successor_level,
             key_name )
           amount
           source
           (cctxt : Protocol_client_context.full)
         ->
        let open Lwt_result_syntax in
        let* stez_contract_hash =
          get_stez_contract_hash cctxt ~chain:cctxt#chain ~block:cctxt#block
        in
        let contract = Contract.Implicit source in
        let arg = None in
        let entrypoint = Some (Entrypoint.of_string_strict_exn "deposit") in
        transfer_command
          amount
          contract
          (Contract.Originated stez_contract_hash)
          cctxt
          ( fee,
            dry_run,
            verbose_signing,
            simulation,
            force,
            gas_limit,
            safety_guard,
            storage_limit,
            counter,
            arg,
            no_print_source,
            fee_parameter,
            entrypoint,
            replace_by_fees,
            successor_level,
            key_name ));
    command
      ~group
      ~desc:"Redeem the given amount of tez from the sTEZ contract."
      (args14
         fee_arg
         dry_run_switch
         verbose_signing_switch
         simulate_switch
         force_switch
         gas_limit_arg
         safety_guard_arg
         storage_limit_arg
         counter_arg
         no_print_source_flag
         fee_parameter_args
         replace_by_fees_arg
         successor_level_arg
         key_name_arg)
      (prefixes ["stez"; "redeem"]
      @@ tez_param ~name:"qty" ~desc:"amount in tez to redeem from sTEZ"
      @@ prefix "for"
      @@ implicit_source_param
           ~name:"src"
           ~desc:"name of the recipient contract"
      @@ stop)
      (fun ( fee,
             dry_run,
             verbose_signing,
             simulation,
             force,
             gas_limit,
             safety_guard,
             storage_limit,
             counter,
             no_print_source,
             fee_parameter,
             replace_by_fees,
             successor_level,
             key_name )
           amount
           source
           cctxt
         ->
        let open Lwt_result_syntax in
        let* stez_contract_hash =
          get_stez_contract_hash cctxt ~chain:cctxt#chain ~block:cctxt#block
        in
        let contract = Contract.Implicit source in
        let arg = Some (Int64.to_string (Tez.to_mutez amount)) in
        let entrypoint = Some (Entrypoint.of_string_strict_exn "redeem") in
        transfer_command
          Tez.zero
          contract
          (Contract.Originated stez_contract_hash)
          cctxt
          ( fee,
            dry_run,
            verbose_signing,
            simulation,
            force,
            gas_limit,
            safety_guard,
            storage_limit,
            counter,
            arg,
            no_print_source,
            fee_parameter,
            entrypoint,
            replace_by_fees,
            successor_level,
            key_name ));
    (* End: sTEZ client commands *)
    command
      ~group
      ~desc:"Set delegate parameters"
      (args16
         limit_of_staking_over_baking_millionth_arg
         edge_of_baking_over_staking_billionth_arg
         fee_arg
         dry_run_switch
         verbose_signing_switch
         simulate_switch
         force_switch
         gas_limit_arg
         safety_guard_arg
         storage_limit_arg
         counter_arg
         no_print_source_flag
         fee_parameter_args
         replace_by_fees_arg
         successor_level_arg
         key_name_arg)
      (prefixes ["set"; "delegate"; "parameters"; "for"]
      @@ Public_key_hash.source_param ~name:"src" ~desc:"name of the delegate"
      @@ stop)
      (fun ( limit_of_staking_over_baking_millionth_opt,
             edge_of_baking_over_staking_billionth_opt,
             fee,
             dry_run,
             verbose_signing,
             simulation,
             force,
             gas_limit,
             safety_guard,
             storage_limit,
             counter,
             no_print_source,
             fee_parameter,
             replace_by_fees,
             successor_level,
             key_name )
           source
           cctxt
         ->
        let open Lwt_result_syntax in
        let* limit_of_staking_over_baking_millionth =
          match limit_of_staking_over_baking_millionth_opt with
          | None ->
              cctxt#error
                "The --limit-of-staking-over-baking argument is mandatory"
          | Some x -> return x
        in
        let* edge_of_baking_over_staking_billionth =
          match edge_of_baking_over_staking_billionth_opt with
          | None ->
              cctxt#error
                "The --edge-of-baking-over-staking argument is mandatory"
          | Some x -> return x
        in
        let contract =
          Contract.Implicit (Protocol.Implicit_account_repr.of_pkh source)
        in
        let arg =
          (* Is there a better way? *)
          Some
            (Format.sprintf
               "Pair %d %d Unit"
               limit_of_staking_over_baking_millionth
               edge_of_baking_over_staking_billionth)
        in
        let amount = Tez.zero in
        let entrypoint = Some Entrypoint.set_delegate_parameters in
        let* () =
          let* is_delegate =
            is_delegate cctxt (Protocol.Implicit_account_repr.of_pkh source)
          in
          if is_delegate || force then return_unit
          else
            cctxt#error
              "The provided address is not a delegate. Only delegates can \
               change their staking parameters. (You can use --force to inject \
               the operation anyway)"
        in
        transfer_command
          amount
          contract
          contract
          cctxt
          ( fee,
            dry_run,
            verbose_signing,
            simulation,
            force,
            gas_limit,
            safety_guard,
            storage_limit,
            counter,
            arg,
            no_print_source,
            fee_parameter,
            entrypoint,
            replace_by_fees,
            successor_level,
            key_name ));
    command
      ~group
      ~desc:"Update delegate parameters"
      (args16
         limit_of_staking_over_baking_millionth_arg
         edge_of_baking_over_staking_billionth_arg
         fee_arg
         dry_run_switch
         verbose_signing_switch
         simulate_switch
         force_switch
         gas_limit_arg
         safety_guard_arg
         storage_limit_arg
         counter_arg
         no_print_source_flag
         fee_parameter_args
         replace_by_fees_arg
         successor_level_arg
         key_name_arg)
      (prefixes ["update"; "delegate"; "parameters"; "for"]
      @@ Public_key_hash.source_param ~name:"src" ~desc:"name of the delegate"
      @@ stop)
      (fun ( limit_of_staking_over_baking_millionth_opt,
             edge_of_baking_over_staking_billionth_opt,
             fee,
             dry_run,
             verbose_signing,
             simulation,
             force,
             gas_limit,
             safety_guard,
             storage_limit,
             counter,
             no_print_source,
             fee_parameter,
             replace_by_fees,
             successor_level,
             key_name )
           source
           cctxt
         ->
        let open Lwt_result_syntax in
        let* () =
          let* is_delegate =
            is_delegate cctxt (Protocol.Implicit_account_repr.of_pkh source)
          in
          if is_delegate || force then return_unit
          else
            cctxt#error
              "The provided address is not a delegate. Only delegates can \
               change their staking parameters. (You can use --force to inject \
               the operation anyway)"
        in
        let* latest = get_latest_staking_parameters cctxt source in
        let* ( limit_of_staking_over_baking_millionth,
               edge_of_baking_over_staking_billionth ) =
          match
            ( limit_of_staking_over_baking_millionth_opt,
              edge_of_baking_over_staking_billionth_opt )
          with
          | None, None ->
              cctxt#error
                "You must specify at least one of the following parameters: \
                 %s, %s@."
                "--limit-of-staking-over-baking"
                "--edge-of-baking-over-staking"
          | None, Some x ->
              let latest =
                Int32.to_int latest.limit_of_staking_over_baking_millionth
              in
              let*! () =
                cctxt#warning
                  "The limit of staking over baking has not been changed, it \
                   will be kept at %d millionth.\n"
                  latest
              in
              return (latest, x)
          | Some limit, None ->
              let latest_edge =
                Int32.to_int latest.edge_of_baking_over_staking_billionth
              in
              let*! () =
                cctxt#warning
                  "The edge of baking over staking has not been changed, it \
                   will be kept at %d billionth.\n"
                  latest_edge
              in
              return (limit, latest_edge)
          | Some limit, Some edge -> return (limit, edge)
        in
        if
          edge_of_baking_over_staking_billionth
          = Int32.to_int latest.edge_of_baking_over_staking_billionth
          && limit_of_staking_over_baking_millionth
             = Int32.to_int latest.limit_of_staking_over_baking_millionth
        then
          cctxt#error
            "You must change at least one parameter. Latest pending parameters \
             correspond to the values you specified@."
        else
          let contract =
            Contract.Implicit (Protocol.Implicit_account_repr.of_pkh source)
          in
          let arg =
            (* Is there a better way? *)
            Some
              (Format.sprintf
                 "Pair %d %d Unit"
                 limit_of_staking_over_baking_millionth
                 edge_of_baking_over_staking_billionth)
          in
          let amount = Tez.zero in
          let entrypoint = Some Entrypoint.set_delegate_parameters in

          transfer_command
            amount
            contract
            contract
            cctxt
            ( fee,
              dry_run,
              verbose_signing,
              simulation,
              force,
              gas_limit,
              safety_guard,
              storage_limit,
              counter,
              arg,
              no_print_source,
              fee_parameter,
              entrypoint,
              replace_by_fees,
              successor_level,
              key_name ));
    command
      ~group
      ~desc:"Reveal the public key of the contract manager."
      (args4 fee_arg dry_run_switch verbose_signing_switch fee_parameter_args)
      (prefixes ["reveal"; "key"; "for"]
      @@ Client_keys.Public_key_hash.source_param
           ~name:"src"
           ~desc:"name of the source contract"
      @@ stop)
      (fun (fee, dry_run, verbose_signing, fee_parameter) source cctxt ->
        let open Lwt_result_syntax in
        let* _, src_pk, src_sk = Client_keys.get_key cctxt source in
        let* _res =
          reveal
            cctxt
            ~dry_run
            ~verbose_signing
            ~chain:cctxt#chain
            ~block:cctxt#block
            ?confirmations:cctxt#confirmations
            ~source:(Protocol.Implicit_account_repr.of_pkh source)
            ?fee
            ~src_pk
            ~src_sk
            ~fee_parameter
            ()
        in
        return_unit);
    (* Keyring admin commands: each issues a self-Transaction(amount=0)
       of the source, calling one of the entrypoints of its keyring
       (%set_keys / %add_key / %remove_key), signed by one of the keys
       of the keyring. *)
    command
      ~group
      ~desc:
        "Replace the keys of the keyring of the source by calling its \
         %set_keys entrypoint. The operation is signed by one of the current \
         keys of the keyring (use [--key-name] when not signing with the \
         [default] entry). Each key comes with its proof of possession, signed \
         by its secret key in the wallet. Without a key named [rescue_key], \
         the client keeps the current rescue key and requests a fresh proof of \
         possession from its signer. That signer must be available."
      (args5
         fee_arg
         dry_run_switch
         verbose_signing_switch
         fee_parameter_args
         key_name_arg)
      (prefixes ["set"; "keys"; "for"]
      @@ implicit_source_param
           ~name:"src"
           ~desc:"name of the source account (pkh-backed or tza)"
      @@ prefixes ["to"]
      @@ Tezos_clic.seq_of_param named_key_param)
      (fun (fee, dry_run, verbose_signing, fee_parameter, key_name)
           source
           named_keys
           cctxt
         ->
        let open Lwt_result_syntax in
        let*! () =
          if List.is_empty named_keys then
            cctxt#error
              "Cannot set keys to an empty list: the keyring's %%set_keys \
               rejects it (it would leave the account unusable)."
          else Lwt.return_unit
        in
        let* chain_id = Chain_services.chain_id cctxt ~chain:cctxt#chain () in
        let* keys =
          List.map_es
            (fun (key_name, pkh) ->
              let* pk = Injection.wallet_public_key cctxt pkh in
              let* proof =
                Client_proto_context.keyring_proof
                  cctxt
                  ~chain_id
                  ~source
                  ~name:key_name
                  pk
              in
              return (key_name, pk, proof))
            named_keys
        in
        (* Every keyring holds a rescue key: the current one is kept unless
           another one is given. *)
        let* keys =
          if
            List.exists
              (fun (name, _, _) ->
                String.equal name Authenticator_repr.rescue_key_name)
              keys
          then return keys
          else
            let* current =
              Plugin.Alpha_services.Contract.authenticator_keys
                cctxt
                (cctxt#chain, cctxt#block)
                source
            in
            match
              Option.bind
                current
                (List.assoc_opt
                   ~equal:String.equal
                   Authenticator_repr.rescue_key_name)
            with
            | None -> return keys
            | Some pk ->
                let+ proof =
                  Client_proto_context.keyring_proof
                    cctxt
                    ~chain_id
                    ~source
                    ~name:Authenticator_repr.rescue_key_name
                    pk
                in
                keys @ [(Authenticator_repr.rescue_key_name, pk, proof)]
        in
        let* src_pk, src_sk =
          source_signing_key
            cctxt
            ~chain:cctxt#chain
            ~block:cctxt#block
            ?key_name
            source
        in
        keyring_admin_call
          cctxt
          ~chain:cctxt#chain
          ~block:cctxt#block
          ?confirmations:cctxt#confirmations
          ~dry_run
          ~verbose_signing
          ~source
          ?key_name
          ~src_pk
          ~src_sk
          ?fee
          ~fee_parameter
          ~entrypoint:"set_keys"
          ~arg:(render_keys_list keys)
          ());
    command
      ~group
      ~desc:
        "Add a key to the keyring of the source by calling its %add_key \
         entrypoint. Fails if a key with the same name already exists. The new \
         key comes with its proof of possession, signed by its secret key in \
         the wallet. See [set keys for] for the authorisation model."
      (args5
         fee_arg
         dry_run_switch
         verbose_signing_switch
         fee_parameter_args
         key_name_arg)
      (prefixes ["add"; "key"]
      @@ named_key_param @@ prefixes ["for"]
      @@ implicit_source_param
           ~name:"src"
           ~desc:"name of the source account (pkh-backed or tza)"
      @@ stop)
      (fun (fee, dry_run, verbose_signing, fee_parameter, key_name)
           (new_key_name, new_pkh)
           source
           cctxt
         ->
        let open Lwt_result_syntax in
        let* new_pk = Injection.wallet_public_key cctxt new_pkh in
        let* chain_id = Chain_services.chain_id cctxt ~chain:cctxt#chain () in
        let* proof =
          Client_proto_context.keyring_proof
            cctxt
            ~chain_id
            ~source
            ~name:new_key_name
            new_pk
        in
        let* src_pk, src_sk =
          source_signing_key
            cctxt
            ~chain:cctxt#chain
            ~block:cctxt#block
            ?key_name
            source
        in
        keyring_admin_call
          cctxt
          ~chain:cctxt#chain
          ~block:cctxt#block
          ?confirmations:cctxt#confirmations
          ~dry_run
          ~verbose_signing
          ~source
          ?key_name
          ~src_pk
          ~src_sk
          ?fee
          ~fee_parameter
          ~entrypoint:"add_key"
          ~arg:(render_add_key_pair (new_key_name, new_pk, proof))
          ());
    command
      ~group
      ~desc:
        "Remove a named key from the keyring of the source by calling its \
         %remove_key entrypoint. Fails if no key with that name exists, or if \
         the resulting key list would be empty."
      (args5
         fee_arg
         dry_run_switch
         verbose_signing_switch
         fee_parameter_args
         key_name_arg)
      (prefixes ["remove"; "key"]
      @@ Tezos_clic.string
           ~name:"key_name"
           ~desc:
             "name of the key to remove (the [name] field of the (name, pk) \
              pair stored in the keyring)"
      @@ prefixes ["from"]
      @@ implicit_source_param
           ~name:"src"
           ~desc:"name of the source account (pkh-backed or tza)"
      @@ stop)
      (fun (fee, dry_run, verbose_signing, fee_parameter, key_name)
           key_name_to_remove
           source
           cctxt
         ->
        let open Lwt_result_syntax in
        (* Bounce locally if the supplied name could never be in storage
           anyway (the keyring would refuse it): cheaper feedback than a
           failed transaction. *)
        let*? () =
          Environment.wrap_tzresult
            (Authenticator.check_key_name_format key_name_to_remove)
        in
        let* src_pk, src_sk =
          source_signing_key
            cctxt
            ~chain:cctxt#chain
            ~block:cctxt#block
            ?key_name
            source
        in
        keyring_admin_call
          cctxt
          ~chain:cctxt#chain
          ~block:cctxt#block
          ?confirmations:cctxt#confirmations
          ~dry_run
          ~verbose_signing
          ~source
          ?key_name
          ~src_pk
          ~src_sk
          ?fee
          ~fee_parameter
          ~entrypoint:"remove_key"
          ~arg:(render_remove_key_string key_name_to_remove)
          ());
    command
      ~group
      ~desc:
        "List the (name, public_key) entries currently registered on the \
         keyring of the source. Read-only wrapper around the \
         [authenticator_keys] plugin RPC; no operation is injected. Use [set \
         keys for] / [add key] / [remove key] to mutate the list."
      no_options
      (prefixes ["list"; "keys"; "for"]
      @@ implicit_source_param
           ~name:"src"
           ~desc:"name of the source account (pkh-backed or tza)"
      @@ stop)
      (fun () source (cctxt : Protocol_client_context.full) ->
        let open Lwt_result_syntax in
        let* keys_opt =
          Plugin.Alpha_services.Contract.authenticator_keys
            cctxt
            (cctxt#chain, cctxt#block)
            source
        in
        match keys_opt with
        | None ->
            cctxt#error
              "Source %a is not a stateful account: it has no keyring."
              Implicit_account_repr.pp
              source
        | Some keys ->
            (* Two-column listing: name left-padded to the longest entry's
               width so public keys line up. The exact widths are a UX
               choice — callers should match against names/pk substrings,
               not whitespace. We pre-format the whole message into a
               single string so a single [cctxt#message "%s"] call emits
               the listing (avoiding multiple calls with heterogeneous
               format strings, which would lock [#message]'s polymorphism
               in OCaml's method-type inference). *)
            let pkh_str =
              Format.asprintf "%a" Implicit_account_repr.pp source
            in
            let body =
              match keys with
              | [] ->
                  Format.sprintf "Source %s: its keyring has no keys." pkh_str
              | _ ->
                  let name_width =
                    List.fold_left
                      (fun acc (name, _) -> max acc (String.length name))
                      0
                      keys
                  in
                  let lines =
                    List.map
                      (fun (name, pk) ->
                        Format.asprintf
                          "  %-*s  %s"
                          name_width
                          name
                          (Signature.Public_key.to_b58check pk))
                      keys
                  in
                  String.concat
                    "\n"
                    (Format.sprintf "Source %s:" pkh_str :: lines)
            in
            let*! () = cctxt#message "%s" body in
            return_unit);
    command
      ~group
      ~desc:"Register the public key hash as a delegate."
      (args10
         fee_arg
         dry_run_switch
         verbose_signing_switch
         fee_parameter_args
         (Public_key.source_arg
            ~long:"consensus-key"
            ~placeholder:"consensus_key"
            ~doc:"Register the consensus key for the delegate"
            ())
         (Public_key.source_arg
            ~long:"companion-key"
            ~placeholder:"companion_key"
            ~doc:"Register the companion key for the delegate"
            ())
         consensus_key_pop_arg
         companion_key_pop_arg
         initial_stake_arg
         key_name_arg)
      (prefixes ["register"; "key"]
      @@ Public_key_hash.source_param ~name:"mgr" ~desc:"the delegate key"
      @@ prefixes ["as"; "delegate"]
      @@ stop)
      (fun ( fee,
             dry_run,
             verbose_signing,
             fee_parameter,
             consensus_key,
             companion_key,
             consensus_key_pop,
             companion_key_pop,
             amount,
             key_name )
           src_pkh
           cctxt
         ->
        let open Lwt_result_syntax in
        let source = Implicit_account_repr.of_pkh src_pkh in
        let* src_pk, src_sk =
          source_signing_key
            cctxt
            ~chain:cctxt#chain
            ~block:cctxt#block
            ?key_name
            source
        in
        let* consensus_keys =
          match consensus_key with
          | None -> return None
          | Some (name_pk_consensus, public_key_consensus) ->
              let* public_key =
                match public_key_consensus with
                | Some pk -> return pk
                | None -> Client_keys.public_key name_pk_consensus
              in
              let* pop_material =
                consensus_key_pop_material
                  ~kind:Consensus
                  cctxt
                  public_key
                  consensus_key_pop
              in
              return @@ Some (public_key, pop_material)
        in
        let* companion_keys =
          match companion_key with
          | None -> return None
          | Some (name_pk_companion, public_key_companion) ->
              let* public_key =
                match public_key_companion with
                | Some pk -> return pk
                | None -> Client_keys.public_key name_pk_companion
              in
              let* pop_material =
                consensus_key_pop_material
                  ~kind:Companion
                  cctxt
                  public_key
                  companion_key_pop
              in
              return @@ Some (public_key, pop_material)
        in
        let*! r =
          register_as_delegate
            cctxt
            ~chain:cctxt#chain
            ~block:cctxt#block
            ?confirmations:cctxt#confirmations
            ~dry_run
            ~fee_parameter
            ~verbose_signing
            ?fee
            ~delegate:src_pkh
            ?key_name
            ~manager_sk:src_sk
            ?consensus_keys
            ?companion_keys
            ?amount
            src_pk
        in
        match r with
        | Ok _ -> return_unit
        | Error
            [
              Environment.Ecoproto_error
                Delegate_storage.Contract.Active_delegate;
            ] ->
            let*! () = cctxt#message "Delegate already activated." in
            return_unit
        | Error el -> Lwt.return_error el);
    command
      ~group
      ~desc:"Register the public key hash as a delegate with a consensus key."
      (args6
         fee_arg
         dry_run_switch
         verbose_signing_switch
         fee_parameter_args
         consensus_key_pop_arg
         key_name_arg)
      (prefixes ["register"; "key"]
      @@ Public_key_hash.source_param ~name:"mgr" ~desc:"the delegate key"
      @@ prefixes ["as"; "delegate"; "with"; "consensus"; "key"]
      @@ Public_key.source_param ~name:"key" ~desc:"the consensus key"
      @@ stop)
      (fun ( fee,
             dry_run,
             verbose_signing,
             fee_parameter,
             consensus_key_pop,
             key_name )
           src_pkh
           (name_pk, public_key)
           cctxt
         ->
        let open Lwt_result_syntax in
        let source = Implicit_account_repr.of_pkh src_pkh in
        let* src_pk, src_sk =
          source_signing_key
            cctxt
            ~chain:cctxt#chain
            ~block:cctxt#block
            ?key_name
            source
        in
        let* consensus_keys =
          let* public_key =
            match public_key with
            | Some pk -> return pk
            | None -> Client_keys.public_key name_pk
          in
          let* pop_material =
            consensus_key_pop_material
              ~kind:Consensus
              cctxt
              public_key
              consensus_key_pop
          in
          return (public_key, pop_material)
        in
        let*! r =
          register_as_delegate
            cctxt
            ~chain:cctxt#chain
            ~block:cctxt#block
            ?confirmations:cctxt#confirmations
            ~dry_run
            ~fee_parameter
            ~verbose_signing
            ?fee
            ~delegate:src_pkh
            ?key_name
            ~manager_sk:src_sk
            ~consensus_keys
            src_pk
        in
        match r with
        | Ok _ -> return_unit
        | Error
            [
              Environment.Ecoproto_error
                Delegate_storage.Contract.Active_delegate;
            ] ->
            let*! () = cctxt#message "Delegate already activated." in
            return_unit
        | Error el -> Lwt.return_error el);
    command
      ~group
      ~desc:
        "Create the proof of possession that a delegate needs to set the given \
         key as its consensus or companion key, for the options \
         --consensus-key-pop and --companion-key-pop."
      (args1
         (Client_bls_commands.public_key_arg
            ~doc:
              "Make the proof for this BLS group key, of which the given key \
               is a member: combine the proofs of the members with `aggregate \
               bls proofs` or `threshold bls proofs` and option --delegate"
            ~long:"override-public-key"
            ~placeholder:"GROUP_PUBLIC_KEY"
            ()))
      (prefixes ["create"; "consensus"; "key"; "proof"; "for"]
      @@ Public_key_hash.source_param
           ~name:"key"
           ~desc:
             "the consensus key, or a member of it with --override-public-key, \
              whose secret key is used"
      @@ prefixes ["and"; "delegate"]
      @@ Public_key_hash.source_param ~name:"mgr" ~desc:"the delegate key"
      @@ stop)
      (fun group_pk consensus_pkh delegate_pkh cctxt ->
        let open Lwt_result_syntax in
        let* _, public_key, secret_key_uri =
          Client_keys.get_key cctxt consensus_pkh
        in
        let* public_key =
          match group_pk with
          | None -> return public_key
          | Some group_pk -> (
              match public_key with
              | Bls _ -> return (Bls group_pk : Signature.public_key)
              | Ed25519 _ | Secp256k1 _ | P256 _ | Mldsa44 _ | Slhdsa _
              | Bls48 _ ->
                  failwith "--override-public-key needs a BLS (tz4) member key")
        in
        let* proof =
          consensus_key_proof
            cctxt
            ~chain:cctxt#chain
            ~delegate:(Implicit_account_repr.of_pkh delegate_pkh)
            ~public_key
            secret_key_uri
        in
        let*! () = cctxt#message "%a" Signature.pp proof in
        return_unit);
    command
      ~group
      ~desc:"Update the consensus key of a delegate."
      (args6
         fee_arg
         dry_run_switch
         verbose_signing_switch
         fee_parameter_args
         consensus_key_pop_arg
         key_name_arg)
      (prefixes ["set"; "consensus"; "key"; "for"]
      @@ Public_key_hash.source_param ~name:"mgr" ~desc:"the delegate key"
      @@ prefixes ["to"]
      @@ Public_key.source_param ~name:"key" ~desc:"the consensus key"
      @@ stop)
      (fun ( fee,
             dry_run,
             verbose_signing,
             fee_parameter,
             consensus_key_pop,
             key_name )
           delegate_pkh
           (name_pk, public_key)
           cctxt
         ->
        let open Lwt_result_syntax in
        (* The manager key of the delegate: the default key of its keyring
           if it is a stateful account. *)
        let* delegate_pk, delegate_sk =
          Client_proto_context.source_signing_key
            cctxt
            ~chain:cctxt#chain
            ~block:cctxt#block
            ?key_name
            (Implicit_account_repr.of_pkh delegate_pkh)
        in
        let* public_key =
          match public_key with
          | Some pk -> return pk
          | None -> Client_keys.public_key name_pk
        in
        let* pop_material =
          consensus_key_pop_material
            ~kind:Consensus
            cctxt
            public_key
            consensus_key_pop
        in
        let*! r =
          update_consensus_key
            cctxt
            ~chain:cctxt#chain
            ~block:cctxt#block
            ?confirmations:cctxt#confirmations
            ~dry_run
            ~fee_parameter
            ~verbose_signing
            ?fee
            ?pop_material
            ~delegate:delegate_pkh
            ?key_name
            ~public_key
            ~manager_sk:delegate_sk
            delegate_pk
        in
        match r with Ok _ -> return_unit | Error el -> Lwt.return_error el);
    command
      ~group
      ~desc:"Update the companion key of a delegate."
      (args6
         fee_arg
         dry_run_switch
         verbose_signing_switch
         fee_parameter_args
         companion_key_pop_arg
         key_name_arg)
      (prefixes ["set"; "companion"; "key"; "for"]
      @@ Public_key_hash.source_param ~name:"mgr" ~desc:"the delegate key"
      @@ prefixes ["to"]
      @@ Public_key.source_param ~name:"key" ~desc:"the companion key"
      @@ stop)
      (fun ( fee,
             dry_run,
             verbose_signing,
             fee_parameter,
             companion_key_pop,
             key_name )
           delegate_pkh
           (name_pk, public_key)
           cctxt
         ->
        let open Lwt_result_syntax in
        (* The manager key of the delegate: the default key of its keyring
           if it is a stateful account. *)
        let* delegate_pk, delegate_sk =
          Client_proto_context.source_signing_key
            cctxt
            ~chain:cctxt#chain
            ~block:cctxt#block
            ?key_name
            (Implicit_account_repr.of_pkh delegate_pkh)
        in
        let* public_key =
          match public_key with
          | Some pk -> return pk
          | None -> Client_keys.public_key name_pk
        in
        let* pop_material =
          consensus_key_pop_material
            ~kind:Companion
            cctxt
            public_key
            companion_key_pop
        in
        let*! r =
          update_companion_key
            cctxt
            ~chain:cctxt#chain
            ~block:cctxt#block
            ?confirmations:cctxt#confirmations
            ~dry_run
            ~fee_parameter
            ~verbose_signing
            ?fee
            ?pop_material
            ~delegate:delegate_pkh
            ?key_name
            ~public_key
            ~manager_sk:delegate_sk
            delegate_pk
        in
        match r with Ok _ -> return_unit | Error el -> Lwt.return_error el);
    command
      ~desc:"Wait until an operation is included in a block"
      (args3
         (default_arg
            ~long:"confirmations"
            ~placeholder:"num_blocks"
            ~doc:
              "wait until 'N' additional blocks after the operation appears in \
               the considered chain"
            ~default:"0"
            (non_negative_parameter ()))
         (default_arg
            ~long:"check-previous"
            ~placeholder:"num_blocks"
            ~doc:"number of previous blocks to check"
            ~default:"10"
            (non_negative_parameter ()))
         (arg
            ~long:"branch"
            ~placeholder:"block_hash"
            ~doc:
              "hash of the oldest block where we should look for the operation"
            block_hash_param))
      (prefixes ["wait"; "for"]
      @@ param
           ~name:"operation"
           ~desc:"Operation to be included"
           (parameter (fun (cctxt : #Client_context.full) x ->
                match Operation_hash.of_b58check_opt x with
                | None -> cctxt#error "Invalid operation hash: '%s'" x
                | Some hash -> Lwt_result_syntax.return hash))
      @@ prefixes ["to"; "be"; "included"]
      @@ stop)
      (fun (confirmations, predecessors, branch)
           operation_hash
           (ctxt : Protocol_client_context.full)
         ->
        let open Lwt_result_syntax in
        let* (_ : Block_hash.t * int * int) =
          Client_confirmations.wait_for_operation_inclusion
            ctxt
            ~chain:ctxt#chain
            ~confirmations
            ~predecessors
            ?branch
            operation_hash
        in
        return_unit);
    command
      ~group
      ~desc:"Submit protocol proposals"
      (args4
         dry_run_switch
         verbose_signing_switch
         (switch
            ~doc:
              "Do not fail when the checks that try to prevent the user from \
               shooting themselves in the foot do fail."
            ~long:"force"
            ())
         key_name_arg)
      (prefixes ["submit"; "proposals"; "for"]
      @@ Client_keys.Public_key_hash.source_param
           ~name:"delegate"
           ~desc:"the delegate who makes the proposal"
      @@ seq_of_param
           (param
              ~name:"proposal"
              ~desc:"the protocol hash proposal to be submitted"
              (parameter (fun (cctxt : #Client_context.full) x ->
                   match Protocol_hash.of_b58check_opt x with
                   | None -> cctxt#error "Invalid proposal hash: '%s'" x
                   | Some hash -> Lwt_result_syntax.return hash))))
      (fun (dry_run, verbose_signing, force, key_name)
           src_pkh
           proposals
           (cctxt : Protocol_client_context.full)
         ->
        let open Lwt_result_syntax in
        (* Votes are signed by the manager key of the delegate: the key of
           its keyring named by [--key-name] (default: "default") if it is
           a stateful account. *)
        let* _src_pk, src_sk =
          Client_proto_context.source_signing_key
            cctxt
            ~chain:cctxt#chain
            ~block:cctxt#block
            ?key_name
            (Implicit_account_repr.of_pkh src_pkh)
        in
        let* src_name =
          let+ alias = Public_key_hash.rev_find cctxt src_pkh in
          Option.value
            alias
            ~default:(Signature.Public_key_hash.to_b58check src_pkh)
        in
        let* info =
          get_period_info
          (* Find period info of the successor, because the operation will
             be injected on the next block at the earliest *)
            ~successor:true
            ~chain:cctxt#chain
            ~block:cctxt#block
            cctxt
        in
        let*! () =
          match info.current_period_kind with
          | Proposal -> Lwt.return_unit
          | _ ->
              (if force then cctxt#warning else cctxt#error)
                "Not in a proposal period"
        in
        let* known_protos = Shell_services.Protocol.list cctxt in
        let* known_proposals =
          get_proposals ~chain:cctxt#chain ~block:cctxt#block cctxt
        in
        let* has_voting_power =
          let*! r =
            Plugin.Alpha_services.Delegate.voting_power
              cctxt
              (cctxt#chain, cctxt#block)
              src_pkh
          in
          match r with
          | Ok voting_power -> return (voting_power <> 0L)
          | Error
              (Environment.Ecoproto_error (Delegate_services.Not_registered _)
              :: _) ->
              return false
          | Error _ as err -> Lwt.return err
        in
        (* for a proposal to be valid it must either a protocol that was already
           proposed by somebody else or a protocol known by the node, because
           the user is the first proposer and just injected it with
           tezos-admin-client *)
        let check_proposals proposals : bool tzresult Lwt.t =
          let errors = ref [] in
          let error ppf =
            Format.kasprintf (fun s -> errors := s :: !errors) ppf
          in
          if proposals = [] then error "Empty proposal list." ;
          if
            Compare.List_length_with.(
              proposals > Constants.max_proposals_per_delegate)
          then
            error
              "Too many proposals: %d > %d."
              (List.length proposals)
              Constants.max_proposals_per_delegate ;
          (match
             Base.List.find_all_dups ~compare:Protocol_hash.compare proposals
           with
          | [] -> ()
          | dups ->
              error
                "There %s: %a."
                (if Compare.List_length_with.(dups = 1) then
                   "is a duplicate proposal"
                 else "are duplicate proposals")
                Format.(
                  pp_print_list
                    ~pp_sep:(fun ppf () -> pp_print_string ppf ", ")
                    Protocol_hash.pp)
                dups) ;
          List.iter
            (fun (p : Protocol_hash.t) ->
              if
                List.mem ~equal:Protocol_hash.equal p known_protos
                || Environment.Protocol_hash.Map.mem p known_proposals
              then ()
              else
                error "Protocol %a is not a known proposal." Protocol_hash.pp p)
            proposals ;
          if not has_voting_power then
            error
              "Public-key-hash `%a` from account `%s` does not appear to have \
               voting rights."
              Signature.Public_key_hash.pp
              src_pkh
              src_name ;
          if !errors <> [] then
            let*! () =
              cctxt#message
                "There %s with the submission:%t"
                (if Compare.List_length_with.(!errors = 1) then "is an issue"
                 else "are issues")
                Format.(
                  fun ppf ->
                    pp_print_cut ppf () ;
                    pp_open_vbox ppf 0 ;
                    List.iter
                      (fun msg ->
                        pp_open_hovbox ppf 2 ;
                        pp_print_string ppf "* " ;
                        pp_print_text ppf msg ;
                        pp_close_box ppf () ;
                        pp_print_cut ppf ())
                      !errors ;
                    pp_close_box ppf ())
            in
            return_false
          else return_true
        in
        let* all_valid = check_proposals proposals in
        let*! () =
          if all_valid then cctxt#message "All proposals are valid."
          else if force then
            cctxt#message
              "Some proposals are not valid, but `--force` was used."
          else cctxt#error "Submission failed because of invalid proposals."
        in
        let*! r =
          submit_proposals
            ~dry_run
            ?key_name
            ~verbose_signing
            cctxt
            ~chain:cctxt#chain
            ~block:cctxt#block
            ~src_sk
            src_pkh
            proposals
        in
        match r with
        | Ok _res -> return_unit
        | Error errs ->
            let*! () =
              match errs with
              | [
               Unregistered_error
                 (`O [("kind", `String "generic"); ("error", `String msg)]);
              ] ->
                  cctxt#message
                    "Error:@[<hov>@.%a@]"
                    Format.pp_print_text
                    (String.split_on_char ' ' msg
                    |> List.filter (function "" | "\n" -> false | _ -> true)
                    |> String.concat " "
                    |> String.map (function '\n' | '\t' -> ' ' | c -> c))
              | el -> cctxt#message "Error:@ %a" pp_print_trace el
            in
            cctxt#error "Failed to submit proposals");
    command
      ~group
      ~desc:"Submit a ballot"
      (args4
         verbose_signing_switch
         dry_run_switch
         (switch
            ~doc:
              "Do not fail when the checks that try to prevent the user from \
               shooting themselves in the foot do fail."
            ~long:"force"
            ())
         key_name_arg)
      (prefixes ["submit"; "ballot"; "for"]
      @@ Client_keys.Public_key_hash.source_param
           ~name:"delegate"
           ~desc:"the delegate who votes"
      @@ param
           ~name:"proposal"
           ~desc:"the protocol hash proposal to vote for"
           (parameter (fun (cctxt : #Client_context.full) x ->
                match Protocol_hash.of_b58check_opt x with
                | None -> cctxt#error "Invalid proposal hash: '%s'" x
                | Some hash -> Lwt_result_syntax.return hash))
      @@ param
           ~name:"ballot"
           ~desc:
             "the ballot value (yea, nay, or pass; yay is a deprecated synonym \
              for yea)"
           (parameter
              ~autocomplete:(fun _ ->
                Lwt_result_syntax.return ["yea"; "nay"; "pass"])
              (fun (cctxt : #Client_context.full) s ->
                let open Lwt_result_syntax in
                (* We should have [Vote.of_string]. *)
                match String.lowercase_ascii s with
                | "yay" | "yea" -> return Vote.Yay
                | "nay" -> return Vote.Nay
                | "pass" -> return Vote.Pass
                | s -> cctxt#error "Invalid ballot: '%s'" s))
      @@ stop)
      (fun (verbose_signing, dry_run, force, key_name)
           src_pkh
           proposal
           ballot
           (cctxt : Protocol_client_context.full)
         ->
        let open Lwt_result_syntax in
        (* Votes are signed by the manager key of the delegate: the key of
           its keyring named by [--key-name] (default: "default") if it is
           a stateful account. *)
        let* _src_pk, src_sk =
          Client_proto_context.source_signing_key
            cctxt
            ~chain:cctxt#chain
            ~block:cctxt#block
            ?key_name
            (Implicit_account_repr.of_pkh src_pkh)
        in
        let* src_name =
          let+ alias = Public_key_hash.rev_find cctxt src_pkh in
          Option.value
            alias
            ~default:(Signature.Public_key_hash.to_b58check src_pkh)
        in
        let* info =
          get_period_info
          (* Find period info of the successor, because the operation will
             be injected on the next block at the earliest *)
            ~successor:true
            ~chain:cctxt#chain
            ~block:cctxt#block
            cctxt
        in
        let* current_proposal =
          Alpha_services.Voting.current_proposal cctxt (cctxt#chain, cctxt#block)
        in
        let* () =
          match (info.current_period_kind, current_proposal) with
          | (Exploration | Promotion), Some current_proposal ->
              if Protocol_hash.equal proposal current_proposal then return_unit
              else
                let*! () =
                  (if force then cctxt#warning else cctxt#error)
                    "Unexpected proposal, expected: %a"
                    Protocol_hash.pp
                    current_proposal
                in
                return_unit
          | _ ->
              let*! () =
                (if force then cctxt#warning else cctxt#error)
                  "Not in Exploration or Promotion period"
              in
              return_unit
        in
        let* has_voting_power =
          let*! r =
            Plugin.Alpha_services.Delegate.voting_power
              cctxt
              (cctxt#chain, cctxt#block)
              src_pkh
          in
          match r with
          | Ok voting_power -> return (voting_power <> 0L)
          | Error
              (Environment.Ecoproto_error (Delegate_services.Not_registered _)
              :: _) ->
              return false
          | Error _ as err -> Lwt.return err
        in
        let*! () =
          if has_voting_power then Lwt.return_unit
          else
            (if force then cctxt#warning else cctxt#error)
              "Public-key-hash `%a` from account `%s` does not appear to have \
               voting rights."
              Signature.Public_key_hash.pp
              src_pkh
              src_name
        in
        let* _res =
          submit_ballot
            cctxt
            ?key_name
            ~chain:cctxt#chain
            ~block:cctxt#block
            ~src_sk
            src_pkh
            ~verbose_signing
            ~dry_run
            proposal
            ballot
        in
        return_unit);
    command
      ~group
      ~desc:"Set the deposits limit of a registered delegate."
      (args6
         fee_arg
         dry_run_switch
         verbose_signing_switch
         simulate_switch
         fee_parameter_args
         key_name_arg)
      (prefixes ["set"; "deposits"; "limit"; "for"]
      @@ Client_keys.Public_key_hash.source_param
           ~name:"src"
           ~desc:"source contract"
      @@ prefix "to"
      @@ tez_param
           ~name:"deposits limit"
           ~desc:"the maximum amount of frozen deposits"
      @@ stop)
      (fun (fee, dry_run, verbose_signing, simulation, fee_parameter, key_name)
           mgr
           limit
           (cctxt : Protocol_client_context.full)
         ->
        let open Lwt_result_syntax in
        let* src_pk, manager_sk =
          source_signing_key
            cctxt
            ~chain:cctxt#chain
            ~block:cctxt#block
            ?key_name
            (Implicit_account_repr.of_pkh mgr)
        in
        let* (_ : _ Injection.result) =
          set_deposits_limit
            cctxt
            ~chain:cctxt#chain
            ~block:cctxt#block
            ?confirmations:cctxt#confirmations
            ~dry_run
            ~verbose_signing
            ~simulation
            ~fee_parameter
            ?fee
            (Protocol.Implicit_account_repr.of_pkh mgr)
            ?key_name
            ~src_pk
            ~manager_sk
            (Some limit)
        in
        return_unit);
    command
      ~group
      ~desc:"Remove the deposits limit of a registered delegate."
      (args6
         fee_arg
         dry_run_switch
         verbose_signing_switch
         simulate_switch
         fee_parameter_args
         key_name_arg)
      (prefixes ["unset"; "deposits"; "limit"; "for"]
      @@ Client_keys.Public_key_hash.source_param
           ~name:"src"
           ~desc:"source contract"
      @@ stop)
      (fun (fee, dry_run, verbose_signing, simulation, fee_parameter, key_name)
           mgr
           (cctxt : Protocol_client_context.full)
         ->
        let open Lwt_result_syntax in
        let* src_pk, manager_sk =
          source_signing_key
            cctxt
            ~chain:cctxt#chain
            ~block:cctxt#block
            ?key_name
            (Implicit_account_repr.of_pkh mgr)
        in
        let* (_ : _ Injection.result) =
          set_deposits_limit
            cctxt
            ~chain:cctxt#chain
            ~block:cctxt#block
            ?confirmations:cctxt#confirmations
            ~dry_run
            ~verbose_signing
            ~simulation
            ~fee_parameter
            ?fee
            (Protocol.Implicit_account_repr.of_pkh mgr)
            ?key_name
            ~src_pk
            ~manager_sk
            None
        in
        return_unit);
    command
      ~group
      ~desc:"Increase the paid storage of a smart contract."
      (args7
         force_switch
         fee_arg
         dry_run_switch
         verbose_signing_switch
         simulate_switch
         fee_parameter_args
         key_name_arg)
      (prefixes ["increase"; "the"; "paid"; "storage"; "of"]
      @@ Originated_contract_alias.destination_param
           ~name:"contract"
           ~desc:"name of the smart contract"
      @@ prefix "by"
      @@ non_negative_z_param ~name:"amount" ~desc:"amount of increase in bytes"
      @@ prefixes ["bytes"; "from"]
      @@ implicit_source_param
           ~name:"payer"
           ~desc:"payer of the storage increase"
      @@ stop)
      (fun ( force,
             fee,
             dry_run,
             verbose_signing,
             simulation,
             fee_parameter,
             key_name )
           contract
           amount_in_bytes
           payer
           (cctxt : Protocol_client_context.full)
         ->
        let open Lwt_result_syntax in
        let* src_pk, manager_sk =
          source_signing_key
            cctxt
            ~chain:cctxt#chain
            ~block:cctxt#block
            ?key_name
            payer
        in
        let* (_ : _ Injection.result) =
          increase_paid_storage
            cctxt
            ~chain:cctxt#chain
            ~block:cctxt#block
            ~force
            ~dry_run
            ~verbose_signing
            ?fee
            ?confirmations:cctxt#confirmations
            ~simulation
            ~source:payer
            ?key_name
            ~src_pk
            ~manager_sk
            ~destination:contract
            ~fee_parameter
            ~amount_in_bytes
            ()
        in
        return_unit);
    command
      ~group
      ~desc:
        "Transfer tickets from an implicit account to a contract or another \
         implicit account."
      (args8
         fee_arg
         dry_run_switch
         verbose_signing_switch
         simulate_switch
         fee_parameter_args
         storage_limit_arg
         counter_arg
         key_name_arg)
      (prefix "transfer"
      @@ non_negative_z_param ~name:"qty" ~desc:"Amount of tickets to transfer."
      @@ prefixes ["tickets"; "from"]
      @@ implicit_source_param
           ~name:"tickets owner"
           ~desc:"Implicit account owning the tickets."
      @@ prefix "to"
      @@ Contract_alias.destination_param
           ~name:"recipient contract"
           ~desc:"Contract receiving the tickets."
      @@ prefixes ["with"; "entrypoint"]
      @@ Tezos_clic.param
           ~name:"entrypoint"
           ~desc:
             "Entrypoint to use on the receiving contract or implicit account. \
              Needs to be \"default\" for implicit account destinations."
           entrypoint_parameter
      @@ prefixes ["and"; "contents"]
      @@ Tezos_clic.param
           ~name:"tickets content"
           ~desc:"Content of the tickets."
           Client_proto_args.string_parameter
      @@ prefixes ["and"; "type"]
      @@ Tezos_clic.param
           ~name:"tickets type"
           ~desc:"Type of the tickets."
           Client_proto_args.string_parameter
      @@ prefixes ["and"; "ticketer"]
      @@ Contract_alias.destination_param
           ~name:"tickets ticketer"
           ~desc:"Ticketer contract of the tickets."
      @@ stop)
      (fun ( fee,
             dry_run,
             verbose_signing,
             simulation,
             fee_parameter,
             storage_limit,
             counter,
             key_name )
           amount
           source
           destination
           entrypoint
           contents
           ty
           ticketer
           cctxt
         ->
        let open Lwt_result_syntax in
        let* src_pk, src_sk =
          source_signing_key
            cctxt
            ~chain:cctxt#chain
            ~block:cctxt#block
            ?key_name
            source
        in
        match Ticket_amount.of_zint amount with
        | Some amount ->
            let* _res =
              transfer_ticket
                cctxt
                ~chain:cctxt#chain
                ~block:cctxt#block
                ~dry_run
                ~verbose_signing
                ?fee
                ?storage_limit
                ?counter
                ?confirmations:cctxt#confirmations
                ~simulation
                ~source
                ?key_name
                ~src_pk
                ~src_sk
                ~fee_parameter
                ~contents
                ~ty
                ~ticketer
                ~amount
                ~destination
                ~entrypoint
                ()
            in
            return_unit
        | None -> cctxt#error "ticket quantity should not be zero or negative");
    command
      ~group
      ~desc:"Originate a new smart rollup."
      (args10
         fee_arg
         dry_run_switch
         verbose_signing_switch
         simulate_switch
         fee_parameter_args
         storage_limit_arg
         counter_arg
         (Client_keys.force_switch ())
         whitelist_arg
         key_name_arg)
      (prefixes ["originate"; "smart"; "rollup"]
      @@ Smart_rollup_alias.Address.fresh_alias_param
           ~name:"alias"
           ~desc:"name of the new smart rollup"
      @@ prefix "from"
      @@ Client_keys.Public_key_hash.source_param
           ~name:"src"
           ~desc:"Name of the account originating the smart rollup."
      @@ prefixes ["of"; "kind"]
      @@ param
           ~name:"smart_rollup_kind"
           ~desc:"Kind of the smart rollup to be originated."
           Sc_rollup_params.rollup_kind_parameter
      @@ prefixes ["of"; "type"]
      @@ param
           ~name:"parameters_type"
           ~desc:
             "The interface of the smart rollup including its entrypoints and \
              their signatures."
           data_parameter
      @@ prefixes ["with"; "kernel"]
      @@ param
           ~name:"kernel"
           ~desc:"The kernel for the smart rollup."
           Sc_rollup_params.boot_sector_parameter
      @@ stop)
      (fun ( fee,
             dry_run,
             verbose_signing,
             simulation,
             fee_parameter,
             storage_limit,
             counter,
             force,
             whitelist,
             key_name )
           alias
           source
           kind
           parameters_ty
           boot_sector
           cctxt
         ->
        let open Lwt_result_syntax in
        let* src_pk, src_sk =
          source_signing_key
            cctxt
            ~chain:cctxt#chain
            ~block:cctxt#block
            ?key_name
            (Implicit_account_repr.of_pkh source)
        in
        let (Packed (module R) as pvm) =
          Sc_rollup.Kind.pvm_of ~config:[] kind
        in
        let Michelson_v1_parser.{expanded; _} = parameters_ty in
        let parameters_ty = Script.lazy_expr expanded in
        let* boot_sector = boot_sector pvm in
        let* _, _, res =
          sc_rollup_originate
            cctxt
            ~chain:cctxt#chain
            ~block:cctxt#block
            ~dry_run
            ~verbose_signing
            ?fee
            ?storage_limit
            ?counter
            ?confirmations:cctxt#confirmations
            ~simulation
            ~source:(Protocol.Implicit_account_repr.of_pkh source)
            ?key_name
            ~src_pk
            ~src_sk
            ~fee_parameter
            ~kind
            ~boot_sector
            ~parameters_ty
            ?whitelist
            ()
        in
        match res with
        | Apply_results.Manager_operation_result
            {
              operation_result =
                Apply_operation_result.Applied
                  (Apply_results.Sc_rollup_originate_result
                     {address = rollup_address; _});
              _;
            } ->
            if dry_run then return_unit
            else
              let* alias =
                Smart_rollup_alias.Address.of_fresh cctxt force alias
              in
              let* () =
                Smart_rollup_alias.Address.add ~force cctxt alias rollup_address
              in
              let*! () =
                cctxt#message
                  {|Smart rollup %a memorized as "%s"|}
                  Sc_rollup.Address.pp
                  rollup_address
                  alias
              in
              return_unit
        | _ -> return_unit);
    command
      ~group
      ~desc:"Send one or more messages to a smart rollup."
      (args10
         fee_arg
         dry_run_switch
         verbose_signing_switch
         simulate_switch
         fee_parameter_args
         gas_limit_arg
         safety_guard_arg
         storage_limit_arg
         counter_arg
         key_name_arg)
      (prefixes ["send"; "smart"; "rollup"; "message"]
      @@ param
           ~name:"messages"
           ~desc:
             "The message(s) to be sent to the rollup (syntax: \
              bin:<path_to_binary_file>|text:<json list of raw string \
              messages>|hex:<json list of hex-encoded \
              messages>|file:<json_file>)."
           Sc_rollup_params.messages_parameter
      @@ prefixes ["from"]
      @@ Client_keys.Public_key_hash.source_param
           ~name:"src"
           ~desc:"Name of the source contract."
      @@ stop)
      (fun ( fee,
             dry_run,
             verbose_signing,
             simulation,
             fee_parameter,
             gas_limit,
             safety_guard,
             storage_limit,
             counter,
             key_name )
           messages
           source
           cctxt
         ->
        let open Lwt_result_syntax in
        let* messages =
          match messages with
          | `Bin message -> return [message]
          | `Json messages -> (
              match Data_encoding.(Json.destruct (list string) messages) with
              | exception _ ->
                  cctxt#error
                    "Could not read list of messages (expected list of bytes)"
              | "raw" :: messages -> return messages
              | "hex" :: messages ->
                  let* messages =
                    List.map_es
                      (fun message ->
                        match Hex.to_string (`Hex message) with
                        | None ->
                            cctxt#error
                              "'%s' is not a valid hex encoded message"
                              message
                        | Some msg -> return [msg])
                      messages
                  in
                  return @@ List.flatten messages
              | _messages -> assert false)
        in
        let* src_pk, src_sk =
          source_signing_key
            cctxt
            ~chain:cctxt#chain
            ~block:cctxt#block
            ?key_name
            (Implicit_account_repr.of_pkh source)
        in
        let* _res =
          sc_rollup_add_messages
            cctxt
            ~chain:cctxt#chain
            ~block:cctxt#block
            ?dry_run:(Some dry_run)
            ?verbose_signing:(Some verbose_signing)
            ?fee
            ?gas_limit
            ?safety_guard
            ?storage_limit
            ?counter
            ?confirmations:cctxt#confirmations
            ~simulation
            ~source:(Protocol.Implicit_account_repr.of_pkh source)
            ~messages
            ?key_name
            ~src_pk
            ~src_sk
            ~fee_parameter
            ()
        in
        return_unit);
    command
      ~group
      ~desc:"Publish a commitment for a smart rollup"
      (args8
         fee_arg
         dry_run_switch
         verbose_signing_switch
         simulate_switch
         storage_limit_arg
         counter_arg
         fee_parameter_args
         key_name_arg)
      (prefixes ["publish"; "commitment"]
      @@ prefixes ["from"]
      @@ Client_keys.Public_key_hash.source_param
           ~name:"src"
           ~desc:"Name of the source contract."
      @@ prefixes ["for"; "smart"; "rollup"]
      @@ Smart_rollup_alias.Address.param
           ~desc:
             "The address of the smart rollup where the commitment will be \
              published."
      @@ prefixes ["with"; "compressed"; "state"]
      @@ param
           ~name:"compressed_state"
           ~desc:"The compressed state of the smart rollup for the commitment."
           Sc_rollup_params.compressed_state_parameter
      @@ prefixes ["at"; "inbox"; "level"]
      @@ param
           ~name:"inbox_level"
           ~desc:"The inbox level for the commitment."
           (raw_level_parameter ())
      @@ prefixes ["and"; "predecessor"]
      @@ param
           ~name:"predecessor"
           ~desc:"The hash of the commitment's predecessor"
           Sc_rollup_params.commitment_hash_parameter
      @@ prefixes ["and"; "number"; "of"; "ticks"]
      @@ param
           ~name:"number_of_ticks"
           ~desc:"The number of ticks for the commitment."
           Sc_rollup_params.number_of_ticks_parameter
      @@ stop)
      (fun ( fee,
             dry_run,
             verbose_signing,
             simulation,
             storage_limit,
             counter,
             fee_parameter,
             key_name )
           source
           rollup
           compressed_state
           inbox_level
           predecessor
           number_of_ticks
           cctxt
         ->
        let open Lwt_result_syntax in
        let* src_pk, src_sk =
          source_signing_key
            cctxt
            ~chain:cctxt#chain
            ~block:cctxt#block
            ?key_name
            (Implicit_account_repr.of_pkh source)
        in
        let commitment : Alpha_context.Sc_rollup.Commitment.t =
          {compressed_state; inbox_level; predecessor; number_of_ticks}
        in
        let* _res =
          sc_rollup_publish
            cctxt
            ~chain:cctxt#chain
            ~block:cctxt#block
            ~dry_run
            ~verbose_signing
            ?fee
            ?storage_limit
            ?counter
            ?confirmations:cctxt#confirmations
            ~simulation
            ~source:(Protocol.Implicit_account_repr.of_pkh source)
            ~rollup
            ~commitment
            ?key_name
            ~src_pk
            ~src_sk
            ~fee_parameter
            ()
        in
        return_unit);
    command
      ~group
      ~desc:"Cement a commitment for a smart rollup."
      (args8
         fee_arg
         dry_run_switch
         verbose_signing_switch
         simulate_switch
         storage_limit_arg
         counter_arg
         fee_parameter_args
         key_name_arg)
      (prefixes ["cement"; "commitment"]
      @@ prefixes ["from"]
      @@ Client_keys.Public_key_hash.source_param
           ~name:"src"
           ~desc:"Name of the source contract."
      @@ prefixes ["for"; "smart"; "rollup"]
      @@ Smart_rollup_alias.Address.param
           ~desc:
             "The address of the smart rollup of which the commitment will be \
              cemented."
      @@ stop)
      (fun ( fee,
             dry_run,
             verbose_signing,
             simulation,
             storage_limit,
             counter,
             fee_parameter,
             key_name )
           source
           rollup
           cctxt
         ->
        let open Lwt_result_syntax in
        let* src_pk, src_sk =
          source_signing_key
            cctxt
            ~chain:cctxt#chain
            ~block:cctxt#block
            ?key_name
            (Implicit_account_repr.of_pkh source)
        in
        let* _res =
          sc_rollup_cement
            cctxt
            ~chain:cctxt#chain
            ~block:cctxt#block
            ~dry_run
            ~verbose_signing
            ?fee
            ?storage_limit
            ?counter
            ?confirmations:cctxt#confirmations
            ~simulation
            ~source:(Protocol.Implicit_account_repr.of_pkh source)
            ~rollup
            ?key_name
            ~src_pk
            ~src_sk
            ~fee_parameter
            ()
        in
        return_unit);
    command
      ~group
      ~desc:"Timeout a staker from dispute on a smart rollup."
      (args8
         fee_arg
         dry_run_switch
         verbose_signing_switch
         simulate_switch
         storage_limit_arg
         counter_arg
         fee_parameter_args
         key_name_arg)
      (prefixes ["timeout"; "dispute"; "on"; "smart"; "rollup"]
      @@ Smart_rollup_alias.Address.param
           ~desc:
             "The address of the smart rollup where the staker of the dispute \
              has timed-out."
      @@ prefixes ["with"]
      @@ Client_keys.Public_key_hash.source_param
           ~name:"staker1"
           ~desc:"The staker that has timed out."
      @@ prefixes ["against"]
      @@ Client_keys.Public_key_hash.source_param
           ~name:"staker2"
           ~desc:"The opponent of this staker."
      @@ prefixes ["from"]
      @@ Client_keys.Public_key_hash.source_param
           ~name:"src"
           ~desc:"Name of the source contract."
      @@ stop)
      (fun ( fee,
             dry_run,
             verbose_signing,
             simulation,
             storage_limit,
             counter,
             fee_parameter,
             key_name )
           rollup
           staker1
           staker2
           source
           cctxt
         ->
        let open Lwt_result_syntax in
        let* games =
          Plugin.RPC.Sc_rollup.ongoing_refutation_games
            cctxt
            (cctxt#chain, cctxt#block)
            rollup
            staker1
        in
        let* alice, bob =
          let* answer =
            List.find_es
              (fun (_, alice, bob) ->
                let stakers = Sc_rollup.Game.Index.make staker1 staker2 in
                return
                  Signature.Public_key_hash.(
                    alice = stakers.alice && bob = stakers.bob))
              games
          in
          match answer with
          | None ->
              cctxt#error
                "Couldn't find an ongoing dispute for this staker on this \
                 rollup."
          | Some (_, alice, bob) -> return (alice, bob)
        in
        let* src_pk, src_sk =
          source_signing_key
            cctxt
            ~chain:cctxt#chain
            ~block:cctxt#block
            ?key_name
            (Implicit_account_repr.of_pkh source)
        in
        let* _res =
          sc_rollup_timeout
            cctxt
            ~chain:cctxt#chain
            ~block:cctxt#block
            ~dry_run
            ~verbose_signing
            ?fee
            ?storage_limit
            ?counter
            ?confirmations:cctxt#confirmations
            ~simulation
            ~source:(Protocol.Implicit_account_repr.of_pkh source)
            ~rollup
            ~alice
            ~bob
            ?key_name
            ~src_pk
            ~src_sk
            ~fee_parameter
            ()
        in
        return_unit);
    command
      ~group
      ~desc:"List originated smart rollups."
      no_options
      (prefixes ["list"; "smart"; "rollups"] @@ stop)
      (fun () (cctxt : Protocol_client_context.full) ->
        let open Lwt_result_syntax in
        let* rollups =
          Plugin.RPC.Sc_rollup.list cctxt (cctxt#chain, cctxt#block)
        in
        let*! () =
          List.iter_s
            (fun addr ->
              cctxt#message "%s" (Sc_rollup.Address.to_b58check addr))
            rollups
        in
        return_unit);
    command
      ~group
      ~desc:
        "Execute a message from a smart rollup's outbox of a cemented \
         commitment."
      (args8
         fee_arg
         dry_run_switch
         verbose_signing_switch
         simulate_switch
         fee_parameter_args
         storage_limit_arg
         counter_arg
         key_name_arg)
      (prefixes ["execute"; "outbox"; "message"; "of"; "smart"; "rollup"]
      @@ Smart_rollup_alias.Address.param
           ~desc:"The address of the smart rollup where the message resides."
      @@ prefix "from"
      @@ Client_keys.Public_key_hash.source_param
           ~name:"source"
           ~desc:"The account used for executing the outbox message."
      @@ prefixes ["for"; "commitment"; "hash"]
      @@ param
           ~name:"cemented commitment"
           ~desc:"The hash of the cemented commitment of the rollup."
           Sc_rollup_params.commitment_hash_parameter
      @@ prefixes ["and"; "output"; "proof"]
      @@ param
           ~name:"output proof"
           ~desc:
             "The output proof containing the outbox level, index and message."
           bytes_parameter
      @@ stop)
      (fun ( fee,
             dry_run,
             verbose_signing,
             simulation,
             fee_parameter,
             storage_limit,
             counter,
             key_name )
           rollup
           source
           cemented_commitment
           output_proof
           cctxt
         ->
        let open Lwt_result_syntax in
        let* src_pk, src_sk =
          source_signing_key
            cctxt
            ~chain:cctxt#chain
            ~block:cctxt#block
            ?key_name
            (Implicit_account_repr.of_pkh source)
        in
        let* _res =
          sc_rollup_execute_outbox_message
            cctxt
            ~chain:cctxt#chain
            ~block:cctxt#block
            ~dry_run
            ~verbose_signing
            ?fee
            ?storage_limit
            ?counter
            ?confirmations:cctxt#confirmations
            ~simulation
            ~source:(Protocol.Implicit_account_repr.of_pkh source)
            ~rollup
            ~cemented_commitment
            ~output_proof:(Bytes.to_string output_proof)
            ?key_name
            ~src_pk
            ~src_sk
            ~fee_parameter
            ()
        in
        return_unit);
    command
      ~group
      ~desc:"Recover commitment bond from a smart rollup."
      (args8
         fee_arg
         dry_run_switch
         verbose_signing_switch
         simulate_switch
         fee_parameter_args
         storage_limit_arg
         counter_arg
         key_name_arg)
      (prefixes ["recover"; "bond"; "of"]
      @@ Client_keys.Public_key_hash.source_param
           ~name:"staker"
           ~desc:"The implicit account that owns the frozen bond."
      @@ prefixes ["for"; "smart"; "rollup"]
      @@ Smart_rollup_alias.Address.param
           ~desc:"The address of the smart rollup of the bond."
      @@ prefixes ["from"]
      @@ Client_keys.Public_key_hash.source_param
           ~name:"src"
           ~desc:"The implicit account that triggers the operation."
      @@ stop)
      (fun ( fee,
             dry_run,
             verbose_signing,
             simulation,
             fee_parameter,
             storage_limit,
             counter,
             key_name )
           staker
           sc_rollup
           source
           cctxt
         ->
        let open Lwt_result_syntax in
        let* src_pk, src_sk =
          source_signing_key
            cctxt
            ~chain:cctxt#chain
            ~block:cctxt#block
            ?key_name
            (Implicit_account_repr.of_pkh source)
        in
        let* _res =
          sc_rollup_recover_bond
            cctxt
            ~chain:cctxt#chain
            ~block:cctxt#block
            ~dry_run
            ~verbose_signing
            ?fee
            ?storage_limit
            ?counter
            ?confirmations:cctxt#confirmations
            ~simulation
            ~source:(Implicit_account_repr.of_pkh source)
            ?key_name
            ~src_pk
            ~src_sk
            ~fee_parameter
            ~sc_rollup
            ~staker
            ()
        in
        return_unit);
    command
      ~group
      ~desc:"Precompute timelock tuple."
      (args1 timelock_locked_value_arg)
      (prefixes ["timelock"; "precompute"]
      @@ prefix "for"
      @@ param ~name:"time" ~desc:" timelock difficulty" int_parameter
      @@ prefix "in"
      @@ param ~name:"file" ~desc:" updates dir" string_parameter
      @@ stop)
      (fun locked (time : int) (timelock_path : string) cctxt ->
        let open Lwt_result_syntax in
        let open Tezos_crypto.Timelock in
        let* locked_value =
          match locked with
          | None -> return_none
          | Some l ->
              let locked_option = to_locked_value_opt l in
              if Option.is_none locked_option then
                let*! () =
                  cctxt#warning
                    "%s"
                    "Locked value not in RSA group, using its residue."
                in
                return_some @@ to_locked_value_unsafe l
              else return locked_option
        in
        let _ =
          precompute_timelock
            ~locked_value
            ~precompute_path:(Some timelock_path)
            ~time
            ()
        in
        let*! () =
          cctxt#message "%s" "Timelock tuple precomputed and saved locally."
        in
        return_unit);
    command
      ~group
      ~desc:"Generate timelock chest."
      no_options
      (prefixes ["timelock"; "create"]
      @@ prefix "for"
      @@ param ~name:"time" ~desc:" timelock difficulty" int_parameter
      @@ prefix "with"
      @@ param ~name:"payload" ~desc:" timelock message" bytes_parameter
      @@ prefix "in"
      @@ param ~name:"file" ~desc:" updates dir" string_parameter
      @@ stop)
      (fun () (time : int) (payload : bytes) (timelock_path : string) cctxt ->
        let open Lwt_result_syntax in
        let open Tezos_crypto.Timelock in
        let chest, chest_key =
          create_chest_and_chest_key
            ~precompute_path:(Some timelock_path)
            ~payload
            ~time
            ()
        in
        let chest_name =
          get_timelock_filename timelock_path "time_chest" chest_encoding chest
        in
        let chest_key_name =
          get_timelock_filename
            timelock_path
            "time_key_create"
            chest_encoding
            chest
        in
        let*! () = write_encoding chest_name chest_encoding chest in
        let*! () = write_encoding chest_key_name chest_key_encoding chest_key in
        let*! () =
          cctxt#message "%s" "Timelock chest and chest_key computed."
        in
        return_unit);
    command
      ~group
      ~desc:"Open timelock chest."
      no_options
      (prefixes ["timelock"; "open"]
      @@ prefix "for"
      @@ param ~name:"time" ~desc:" timelock difficulty" int_parameter
      @@ prefix "chest"
      @@ param ~name:"chest" ~desc:" timelock chest" string_parameter
      @@ prefix "in"
      @@ param ~name:"file" ~desc:" updates dir" string_parameter
      @@ stop)
      (fun ()
           (time : int)
           (chest_path : string)
           (timelock_path : string)
           cctxt
         ->
        let open Lwt_result_syntax in
        let open Tezos_crypto.Timelock in
        let* chest = read_encoding chest_path chest_encoding in
        let chest_key = create_chest_key chest ~time in
        let chest_key_name =
          get_timelock_filename
            timelock_path
            "time_key_open"
            chest_encoding
            chest
        in
        let*! () = write_encoding chest_key_name chest_key_encoding chest_key in
        let*! () = cctxt#message "%s" "Timelock chest_key computed." in
        return_unit);
    command
      ~group
      ~desc:"Verify timelock chest."
      no_options
      (prefixes ["timelock"; "verify"]
      @@ prefix "for"
      @@ param ~name:"time" ~desc:" timelock difficulty" int_parameter
      @@ prefix "chest"
      @@ param ~name:"chest" ~desc:" timelock chest" string_parameter
      @@ prefix "chest_key"
      @@ param ~name:"chest_key" ~desc:" timelock chest's key" string_parameter
      @@ stop)
      (fun ()
           (time : int)
           (chest_path : string)
           (chest_key_path : string)
           cctxt
         ->
        let open Lwt_result_syntax in
        let open Tezos_crypto.Timelock in
        let* chest = read_encoding chest_path chest_encoding in
        let* chest_key = read_encoding chest_key_path chest_key_encoding in
        let result = open_chest chest chest_key ~time in
        let*! () =
          match result with
          | Correct msg ->
              let m = Hex.of_bytes msg |> Hex.show in
              cctxt#message "Timelock chest verified, message is: %s" m
          | Bogus_opening ->
              cctxt#error "Error opening: incorrect proof or unlocked value."
        in
        return_unit);
    command
      ~group
      ~desc:"Publish a DAL commitment on L1 for the given slot index"
      (args8
         fee_arg
         dry_run_switch
         verbose_signing_switch
         simulate_switch
         storage_limit_arg
         counter_arg
         fee_parameter_args
         key_name_arg)
      (prefixes ["publish"; "dal"; "commitment"]
      @@ param
           ~name:"commitment"
           ~desc:"The DAL commitment to publish."
           Dal.commitment_parameter
      @@ prefixes ["from"]
      @@ Client_keys.Public_key_hash.source_param
           ~name:"src"
           ~desc:"Name of the source contract."
      @@ prefixes ["for"; "slot"]
      @@ param
           ~name:"DAL slot index"
           ~desc:"The index of the DAL slot."
           int_parameter
      @@ prefixes ["with"; "proof"]
      @@ param
           ~name:"commitment proof"
           ~desc:"The proof of the DAL commitment to publish."
           Dal.commitment_proof_parameter
      @@ stop)
      (fun ( fee,
             dry_run,
             verbose_signing,
             simulation,
             storage_limit,
             counter,
             fee_parameter,
             key_name )
           commitment
           source
           slot_index
           commitment_proof
           cctxt
         ->
        let open Lwt_result_syntax in
        let* src_pk, src_sk =
          source_signing_key
            cctxt
            ~chain:cctxt#chain
            ~block:cctxt#block
            ?key_name
            (Implicit_account_repr.of_pkh source)
        in
        let source = Implicit_account_repr.of_pkh source in
        let* {parametric = {dal = {number_of_slots; _}; _}; _} =
          Alpha_services.Constants.all cctxt (cctxt#chain, `Head 0)
        in
        let* slot_index =
          match
            Alpha_context.Dal.Slot_index.of_int ~number_of_slots slot_index
          with
          | Ok i -> return i
          | Error err ->
              cctxt#error
                "Bad slot index: %a. A slot index should be in the interval \
                 [0;%d]."
                Environment.Error_monad.pp_trace
                err
                (number_of_slots - 1)
        in
        let slot_header =
          Alpha_context.Dal.Operations.Publish_commitment.
            {slot_index; commitment; commitment_proof}
        in
        let* _res =
          dal_publish
            cctxt
            ~chain:cctxt#chain
            ~block:cctxt#block
            ~dry_run
            ~verbose_signing
            ?fee
            ?storage_limit
            ?counter
            ?confirmations:cctxt#confirmations
            ~simulation
            ~source
            ~slot_header
            ?key_name
            ~src_pk
            ~src_sk
            ~fee_parameter
            ()
        in
        return_unit);
  ]

let commands network () =
  commands_rw () @ commands_network network () @ commands_ro ()
