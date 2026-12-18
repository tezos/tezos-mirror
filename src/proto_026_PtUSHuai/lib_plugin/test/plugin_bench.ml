(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>      *)
(*                                                                           *)
(*****************************************************************************)

open Protocol.Alpha_context

type stage =
  | Injectable
  | Propagated
  | Passes_simulation
  | Passes_preapply_operations
  | Included_in_block

let all_stages = [Injectable; Passes_preapply_operations; Included_in_block]

let hook_stages = [Injectable; Included_in_block]

(* The stages compared by I3: the ones that can reject. [Injectable] has no
   filter at 026 and is reported, not compared. *)
let consistency_stages = [Included_in_block]

let stage_name = function
  | Injectable -> "injectable"
  | Propagated -> "propagated"
  | Passes_simulation -> "passes_simulation"
  | Passes_preapply_operations -> "passes_preapply_operations"
  | Included_in_block -> "included_in_block"

type env = {name : string; block : Block.t; restore : unit -> unit}

type verdict = Accepted | Rejected of tztrace | Raised of exn

(* Never catch the exceptions that say something of the runtime. *)
let guard f =
  Lwt.catch f (function
    | (Stack_overflow | Out_of_memory | Lwt.Canceled) as exn -> raise exn
    | exn -> Lwt.return (Raised exn))

let of_result = function Ok () -> Accepted | Error trace -> Rejected trace

let injectable op =
  let open Lwt_syntax in
  let+ status = Plugin.Mempool.syntactic_check op in
  match status with
  | `Well_formed -> Accepted
  | `Ill_formed ->
      Rejected (TzTrace.make (Exn (Failure "syntactic_check: Ill_formed")))

let propagated env op =
  let open Lwt_syntax in
  let head = env.block.header.shell in
  let* info = Plugin.Mempool.init env.block.context ~head in
  match info with
  | Error trace -> return (Rejected trace)
  | Ok info -> (
      match Plugin.Mempool.pre_filter info Plugin.Mempool.default_config op with
      | `Passed_prefilter _ -> return Accepted
      | `Branch_delayed trace
      | `Branch_refused trace
      | `Refused trace
      | `Outdated trace ->
          return (Rejected trace))

let passes_simulation env op =
  let open Lwt_syntax in
  let* ctxt = Block.get_alpha_ctxt env.block in
  match ctxt with
  | Error trace -> return (Rejected trace)
  | Ok context ->
      let rpc_ctxt =
        {
          Tezos_protocol_plugin_026_PtUSHuai.Services_registration.block_hash =
            env.block.hash;
          block_header = env.block.header.shell;
          context;
        }
      in
      let+ result =
        Plugin.RPC.Scripts.run_operation_service rpc_ctxt () (op, Chain_id.zero)
      in
      of_result
        (match result with
        | Ok _ -> Ok ()
        | Error trace -> Error (Environment.wrap_tztrace trace))

(* The protocol alone, as the [preapply/operations] RPC does: partial
   construction, validation then application, no plugin hook. A manager
   operation that fails after its fees are taken is applied. *)
let passes_preapply_operations env op =
  let open Lwt_syntax in
  let* incremental =
    Incremental.begin_construction ~mempool_mode:true env.block
  in
  match incremental with
  | Error trace -> return (Rejected trace)
  | Ok incremental ->
      let+ result =
        Incremental.add_operation ~allow_manager_failure:true incremental op
      in
      of_result (Result.map (fun _ -> ()) result)

let included_in_block env op =
  let open Lwt_syntax in
  let* incremental = Incremental.begin_construction env.block in
  match incremental with
  | Error trace -> return (Rejected trace)
  | Ok incremental ->
      let state =
        Plugin.Block_validation.init_block_validation_state
          (Incremental.validation_state incremental)
      in
      let+ result = Plugin.Block_validation.check_block_operation state op in
      of_result (Result.map (fun _ -> ()) result)

let run stage env op =
  guard @@ fun () ->
  match stage with
  | Injectable -> injectable op
  | Propagated -> propagated env op
  | Passes_simulation -> passes_simulation env op
  | Passes_preapply_operations -> passes_preapply_operations env op
  | Included_in_block -> included_in_block env op

(* Registered ids of the errors of the plugin, needed where plugin and
   protocol code run in one call ([Passes_simulation]). *)
let plugin_error_ids =
  [
    "prefilter.";
    "block_validation_plugin.";
    "run_operation_does_not_support_consensus_operations";
  ]

let contains ~sub s =
  let n = String.length sub and m = String.length s in
  let rec at i =
    i + n <= m && (String.equal (String.sub s i n) sub || at (i + 1))
  in
  at 0

let error_id error =
  match Data_encoding.Json.construct Error_monad.error_encoding error with
  | `O fields -> (
      match List.assoc ~equal:String.equal "id" fields with
      | Some (`String id) -> id
      | Some _ | None -> "unknown")
  | _ -> "unknown"

let is_plugin_id id = List.exists (fun sub -> contains ~sub id) plugin_error_ids

(* [Propagated], [Included_in_block] and [Injectable] run plugin code only:
   every rejection is the plugin's. [Passes_simulation] runs the plugin hook
   then the protocol: the registered ids tell them apart. *)
let plugin_rejected stage verdict =
  match (stage, verdict) with
  | (Injectable | Propagated | Included_in_block), Rejected _ -> true
  | Passes_simulation, Rejected trace ->
      List.exists (fun e -> is_plugin_id (error_id e)) trace
  | Passes_preapply_operations, _ | _, (Accepted | Raised _) -> false

let verdict_has_id fragment = function
  | Rejected trace ->
      List.exists (fun e -> contains ~sub:fragment (error_id e)) trace
  | Accepted | Raised _ -> false

let verdict_to_string stage = function
  | Accepted -> "accepted"
  | Raised exn -> "raised:" ^ Printexc.to_string exn
  | Rejected trace as verdict ->
      Printf.sprintf
        "rejected(%s):%s"
        (if plugin_rejected stage verdict then "plugin" else "protocol")
        (String.concat "+" (List.map error_id trace))

type expectation = Accept | Reject of string

type case = {
  label : string;
  family : string;
  honest : bool;
  env : env;
  operation : packed_operation;
  expected : stage -> expectation;
  declared_gap : (stage * string) list;
}

let accept_everywhere (_ : stage) = Accept

let reject_at_filters id = function
  | Propagated | Passes_simulation | Included_in_block -> Reject id
  | Injectable | Passes_preapply_operations -> Accept

type violation = {
  invariant : string;
  case_label : string;
  stage : stage option;
  detail : string;
  gap : string option;
}

type report = {
  tsv : string list;
  violations : violation list;
  cases : int;
  cross : (string * string * string) list;
}

let expectation_to_string = function
  | Accept -> "accept"
  | Reject id -> "reject:" ^ id

(* The verdicts of both runs of every stage of a case. *)
type outcome = {stage : stage; first : verdict; second : verdict}

let run_all_stages case =
  Lwt_list.map_s
    (fun stage ->
      let open Lwt_syntax in
      let* first = run stage case.env case.operation in
      let+ second = run stage case.env case.operation in
      {stage; first; second})
    all_stages

let outcome_of outcomes stage =
  List.find_opt (fun o -> o.stage = stage) outcomes

(* What the protocol alone makes of the operation (the [preapply/operations]
   path), in three cases: applied, fees taken then failed in application, not
   validated. *)
let protocol_result env op =
  let open Lwt_syntax in
  let apply ~allow_manager_failure incremental =
    Incremental.add_operation ~allow_manager_failure incremental op
  in
  let describe incremental =
    let* strict = apply ~allow_manager_failure:false incremental in
    match strict with
    | Ok _ -> return "applied"
    | Error trace -> (
        let+ lenient = apply ~allow_manager_failure:true incremental in
        match lenient with
        | Ok _ -> "fees_taken_application_failed"
        | Error _ ->
            "not_validated:" ^ String.concat "+" (List.map error_id trace))
  in
  Lwt.catch
    (fun () ->
      let* incremental =
        Incremental.begin_construction ~mempool_mode:true env.block
      in
      match incremental with
      | Error _ -> return "not_validated:begin_construction"
      | Ok incremental -> describe incremental)
    (function
      | (Stack_overflow | Out_of_memory | Lwt.Canceled) as exn -> raise exn
      | exn -> return ("raised:" ^ Printexc.to_string exn))

(* I4: the context the plugin was given is the same afterwards. *)
let context_hash env =
  let open Lwt_syntax in
  let+ root = Environment.Context.find_tree env.block.context [] in
  match root with
  | Some tree -> Environment.Context.Tree.hash tree
  | None -> Context_hash.zero

let gap_of case stage = List.assoc ~equal:( = ) stage case.declared_gap

(* A gap excuses I1, I3 and E at its stage, never I2 or I6. *)
let violation case ?stage ?(excusable = true) invariant detail =
  let gap =
    match stage with
    | Some s when excusable -> gap_of case s
    | Some _ | None -> None
  in
  {invariant; case_label = case.label; stage; detail; gap}

(* An honest operation the simulation rejects with a protocol error only,
   while the protocol alone applies it. *)
let simulation_only_rejection outcomes {stage; first; _} =
  match (stage, first, outcome_of outcomes Passes_preapply_operations) with
  | Passes_simulation, Rejected _, Some {first = Accepted; _} ->
      not (plugin_rejected stage first)
  | _ -> false

let stage_violations case outcomes ({stage; first; second} as outcome) =
  let rejected = plugin_rejected stage first in
  let raised v = match v with Raised _ -> true | _ -> false in
  let both =
    verdict_to_string stage first ^ " / " ^ verdict_to_string stage second
  in
  let v = violation case ~stage in
  List.concat
    [
      (if case.honest && (rejected || raised first) then
         [v "I1" (verdict_to_string stage first)]
       else []);
      (if case.honest && simulation_only_rejection outcomes outcome then
         [
           v
             "I1"
             ("simulation rejects, protocol alone applies: "
             ^ verdict_to_string stage first);
         ]
       else []);
      (if raised first || raised second then
         [violation case ~stage ~excusable:false "I2" both]
       else []);
      (if
         not
           (String.equal
              (verdict_to_string stage first)
              (verdict_to_string stage second))
       then [violation case ~stage ~excusable:false "I6" both]
       else []);
      (match case.expected stage with
      | Accept when rejected && not case.honest ->
          [v "E" ("expected accept, " ^ verdict_to_string stage first)]
      | Reject id when not (rejected && verdict_has_id id first) ->
          [
            v
              "E"
              ("expected reject:" ^ id ^ ", " ^ verdict_to_string stage first);
          ]
      | Accept | Reject _ -> []);
    ]

(* I3: the stages that can reject agree. Each disagreeing pair is reported
   once, at its second stage. *)
let consistency_violations case outcomes =
  let rejected stage =
    List.exists
      (fun o -> o.stage = stage && plugin_rejected stage o.first)
      outcomes
  in
  let rec pairs = function
    | [] -> []
    | s :: rest ->
        List.filter_map
          (fun s' ->
            if rejected s = rejected s' then None
            else
              let gap =
                match gap_of case s' with
                | Some _ as gap -> gap
                | None -> gap_of case s
              in
              Some
                {
                  invariant = "I3";
                  case_label = case.label;
                  stage = Some s';
                  detail =
                    Printf.sprintf
                      "%s %s, %s %s"
                      (stage_name s)
                      (if rejected s then "rejects" else "accepts")
                      (stage_name s')
                      (if rejected s' then "rejects" else "accepts");
                  gap;
                })
          rest
        @ pairs rest
  in
  pairs consistency_stages

let tsv_rows case outcomes protocol =
  List.map
    (fun o ->
      String.concat
        "\t"
        [
          case.family;
          case.label;
          stage_name o.stage;
          expectation_to_string (case.expected o.stage);
          verdict_to_string o.stage o.first;
          protocol;
        ])
    outcomes

(* I5: what the plugin hooks say of the case, against what the protocol alone
   makes of it. *)
let cross_row case outcomes protocol =
  let plugin =
    if List.exists (fun o -> plugin_rejected o.stage o.first) outcomes then
      "plugin rejects"
    else "plugin accepts"
  in
  let protocol =
    match String.split_on_char ':' protocol with
    | kind :: _ -> kind
    | [] -> protocol
  in
  (plugin, "protocol " ^ protocol, case.label)

let evaluate_case case =
  let open Lwt_syntax in
  case.env.restore () ;
  let* before = context_hash case.env in
  let* outcomes = run_all_stages case in
  let* protocol = protocol_result case.env case.operation in
  let+ after = context_hash case.env in
  let i4 =
    if Context_hash.equal before after then []
    else [violation case "I4" "the context hash changed"]
  in
  let violations =
    List.concat_map (stage_violations case outcomes) outcomes
    @ consistency_violations case outcomes
    @ i4
  in
  (tsv_rows case outcomes protocol, violations, cross_row case outcomes protocol)

let evaluate cases =
  let open Lwt_syntax in
  let+ results = Lwt_list.map_s evaluate_case cases in
  {
    tsv = List.concat_map (fun (tsv, _, _) -> tsv) results;
    violations = List.concat_map (fun (_, v, _) -> v) results;
    cases = List.length cases;
    cross = List.map (fun (_, _, c) -> c) results;
  }

let invariants = ["I1"; "I2"; "I3"; "I4"; "I6"; "E"]

let violation_line v =
  Printf.sprintf
    "  %s %s%s: %s%s"
    v.invariant
    v.case_label
    (match v.stage with Some s -> " @" ^ stage_name s | None -> "")
    v.detail
    (match v.gap with Some g -> " [declared: " ^ g ^ "]" | None -> "")

let cross_lines report =
  let cells =
    List.sort_uniq compare (List.map (fun (a, b, _) -> (a, b)) report.cross)
  in
  List.map
    (fun (plugin, protocol) ->
      let count =
        List.length
          (List.filter
             (fun (a, b, _) -> a = plugin && b = protocol)
             report.cross)
      in
      Printf.sprintf "  I5 %s x %s: %d" plugin protocol count)
    cells

let summary report =
  let undeclared v = Option.is_none v.gap in
  let per_invariant name =
    let vs =
      List.filter (fun v -> String.equal v.invariant name) report.violations
    in
    let open_ = List.filter undeclared vs in
    Printf.sprintf
      "%s: %d violation(s), %d declared"
      name
      (List.length open_)
      (List.length vs - List.length open_)
  in
  ( (Printf.sprintf "cases: %d" report.cases
     :: List.map per_invariant invariants
    @ ("I5 (informative):" :: cross_lines report))
    @ List.map violation_line report.violations,
    List.exists undeclared report.violations )
