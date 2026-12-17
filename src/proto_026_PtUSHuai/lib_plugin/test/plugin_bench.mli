(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>      *)
(*                                                                           *)
(*****************************************************************************)

(** Generic bench for the entry points of the protocol plugin that receive an
    operation or decide its fate. It knows nothing of the kinds of operations:
    a case is an operation, a context, and what each stage is expected to do
    with it. A stage calls the plugin directly, without node.

    {2 Stages and the Tezt helper [Operation_rejection.check]}

    {v
    stage                        Tezt parameter               entry point
    Injectable                   ?injectable                  Mempool.syntactic_check
    Propagated                   ?propagated (pre_filter)     Mempool.pre_filter
    Passes_simulation            ?passes_simulation           RPC.Scripts.run_operation_service
    Passes_preapply_operations   ?passes_preapply_operations  protocol alone, no plugin hook
    Included_in_block            ?included_in_block           Block_validation.check_block_operation
    v}

    [Injectable] is the plugin part of injection only: the shell runs
    [syntactic_check] before the protocol validation, the plugin has no other
    hook there ([pre_filter] is bypassed by local injection). The Tezt helper
    also covers the protocol validation and the baker paths, this bench does
    not. *)

open Protocol.Alpha_context

type stage =
  | Injectable
  | Propagated
  | Passes_simulation
  | Passes_preapply_operations
  | Included_in_block

val all_stages : stage list

(** The stages where the plugin has a hook. [Passes_preapply_operations] is not
    one: it applies the operation with the protocol alone. I3 compares all of
    them but [Injectable], whose only hook accepts everything at 026. *)
val hook_stages : stage list

val stage_name : stage -> string

(** Everything a stage needs: a name, the head block, and [restore], which
    re-installs the global state of the test helpers (the table of known
    accounts is cleared by every context initialisation) before a case runs. *)
type env = {name : string; block : Block.t; restore : unit -> unit}

(** What a stage did with an operation. [Rejected] and [Raised] come from the
    stage as a whole: the protocol steps of [Passes_simulation] and
    [Passes_preapply_operations] can reject too, see {!plugin_rejected}. [Raised]
    never holds [Stack_overflow], [Out_of_memory] or [Lwt.Canceled]. *)
type verdict = Accepted | Rejected of tztrace | Raised of exn

(** [run stage env op] runs one entry point of the plugin on [op] in [env]. *)
val run : stage -> env -> packed_operation -> verdict Lwt.t

(** The rejection comes from the plugin. [Injectable], [Propagated] and
    [Included_in_block] run plugin code only, so any rejection there is the
    plugin's; [Passes_simulation] then runs the protocol, and its rejections
    are told apart by the registered id of the plugin errors. *)
val plugin_rejected : stage -> verdict -> bool

val verdict_to_string : stage -> verdict -> string

(** [Reject id] is a rejection by the plugin whose registered error id contains
    [id]: a rejection for another reason (say a mempool fee check hiding the
    filter under test) does not meet it. *)
type expectation = Accept | Reject of string

(** A declared gap excuses I1, I3 and E at its stage, never I2 or I6.
    [expected] and [honest] speak of the plugin only: [Accept] means the plugin
    does not reject. [operation] need not be valid for the protocol, which is
    reported in the TSV but not judged. *)
type case = {
  label : string;
  family : string;
  honest : bool;
  env : env;
  operation : packed_operation;
  expected : stage -> expectation;
  declared_gap : (stage * string) list;
}

(** Accept at every stage. *)
val accept_everywhere : stage -> expectation

(** [reject_at_filters id] rejects for [id] at the three stages that can reject
    and accepts elsewhere ({!Injectable} and {!Passes_preapply_operations} have
    no filter). *)
val reject_at_filters : string -> stage -> expectation

type violation = {
  invariant : string;
  case_label : string;
  stage : stage option;
  detail : string;
  gap : string option;  (** The declared reason, if the violation is declared. *)
}

type report = {
  tsv : string list;
  violations : violation list;
  cases : int;
  cross : (string * string * string) list;
      (** I5, informative: per case, the plugin verdict, the protocol result
          and the label. *)
}

(** Runs every stage twice on every case and checks I1 to I6 (I5 is
    informative) and the expectations ([E]). *)
val evaluate : case list -> report Lwt.t

(** The summary by invariant, and whether an invariant is violated outside a
    declared gap. *)
val summary : report -> string list * bool
