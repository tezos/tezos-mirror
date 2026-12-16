(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* Copyright (c) 2025 Nomadic Labs. <contact@nomadic-labs.com>               *)
(*                                                                           *)
(*****************************************************************************)

open Gitlab_ci.Base

type stage = Start | Build | Test | Publish

(* Should actually be equivalent to [Stdlib.compare]
   if stages are defined in the right order.
   But this function is used to check job dependencies,
   so the order cannot be arbitrary.
   It is thus safer to be explicit instead of relying on the compiler's internals.
   Also, if one adds a stage, the compiler will attract the attention to this function,
   and thus this comment. *)
let compare_stages a b =
  match (a, b) with
  | Start, Start -> 0
  | Start, (Build | Test | Publish) -> -1
  | Build, Start -> 1
  | Build, Build -> 0
  | Build, (Test | Publish) -> -1
  | Test, (Start | Build) -> 1
  | Test, Test -> 0
  | Test, Publish -> -1
  | Publish, (Start | Build | Test) -> 1
  | Publish, Publish -> 0

let show_stage = function
  | Start -> "start"
  | Build -> "build"
  | Test -> "test"
  | Publish -> "publish"

type need = Job | Artifacts

type sccache_config = {
  error_log : string option;
  log : string option;
  policy : Gitlab_ci.Types.cache_policy option;
}

let sccache ?error_log ?log ?policy () = {error_log; log; policy}

(* Make a GitLab regular expression literal from a regular expression,
   anchored to match whole values, and escaping the slashes that delimit it.
   The group makes anchors apply to all branches of alternations. *)
let regex_literal regex =
  "/^(?:" ^ String.concat "\\/" (String.split_on_char '/' regex) ^ ")$/"

(* The [Condition] module provides an interface that makes it look like Cacio
   supports generic predicates for job rules,
   because predicates are easier to reason with than GitLab's rules.
   This module can then encode those predicates into GitLab rules.

   Not all predicates can be encoded into GitLab rules, so [encode] is partial.
   In GitLab rules, conditions on variables ([if:]) can be combined freely,
   but a rule can only test one changeset ([changes:]), and cannot test that
   files of a changeset were not modified. *)
module Condition : sig
  (** Conditions for a job to be included. *)
  type t

  (** Condition that never holds (never include the job). *)
  val false_ : t

  (** Condition that always holds (always include the job). *)
  val true_ : t

  (** Include the job if the merge request modifies
      at least one of the files that match given paths. *)
  val changes : string list -> t

  (** Include the job if the merge request modifies
      at least one of the files of the component of the job. *)
  val component_changes : t

  (** Include the job if the merge request has a given label. *)
  val mr_has_label : string -> t

  (** Include the job if the value of a variable matches a regular expression.

      The regular expression is anchored: it must match the whole value. *)
  val variable_matches : string -> string -> t

  (** Negation: include the job if a condition does not hold. *)
  val not_ : t -> t

  (** Conjunction: include the job if both conditions hold. *)
  val ( && ) : t -> t -> t

  (** Disjunction: include the job if at least one condition holds. *)
  val ( || ) : t -> t -> t

  (** Replace [component_changes] by [changes] of a given changeset.

      [component_changes] lets users refer to the changeset of the component
      of a job without knowing it. The changeset is only known when the job
      is defined: [job] calls this function with the [paths] of its component.
      [encode] must only be called on conditions that were resolved this way. *)
  val resolve_component_changes : Tezos_ci.Changeset.t -> t -> t

  (** Replace conditions that only make sense for merge requests by the value
      that GitLab gives them outside of merge request pipelines:
      changesets by [true_] (GitLab evaluates [changes:] to true in pipelines
      that have no Git push event, and in other pipelines, we do not want to
      depend on the changes of the last push), and labels by [false_]
      ([CI_MERGE_REQUEST_LABELS] is not set outside of merge requests). *)
  val assume_merge_request_conditions : t -> t

  (** Convert a condition to a set of GitLab [rules].

      [when_] should be positive ([Always], [On_success] or [Manual]).
      It is the [when_] clause for rules when the condition holds.

      Fails if the condition cannot be encoded, i.e. if it contains
      the negation of a changeset, or a conjunction of two changesets,
      once put in disjunctive normal form. *)
  val encode :
    ?when_:Gitlab_ci.Types.when_ ->
    ?allow_failure:Gitlab_ci.Types.allow_failure_rule ->
    t ->
    Gitlab_ci.Types.job_rule list option
end = struct
  type atom =
    | Changes of Tezos_ci.Changeset.t
    (* The changeset of the component of the job. [Changes] could express
       the same condition, but users would then need to know where the paths
       of their component are defined. Since it is also the default condition
       of jobs, [component_changes || c] reads as "the default, or [c]".
       It is replaced by [Changes] when the job is defined,
       see [resolve_component_changes]. *)
    | Component_changes
    | Label of string
    | Variable_matches of {variable : string; regex : string}

  type t = True | False | Atom of atom | Not of t | And of t * t | Or of t * t

  let false_ = False

  let true_ = True

  let changes paths = Atom (Changes (Tezos_ci.Changeset.make paths))

  let component_changes = Atom Component_changes

  let mr_has_label label = Atom (Label label)

  let variable_matches variable regex =
    Atom (Variable_matches {variable; regex})

  let not_ = function True -> False | False -> True | Not c -> c | c -> Not c

  let and_ a b =
    match (a, b) with
    | False, _ | _, False -> False
    | True, c | c, True -> c
    | _ -> And (a, b)

  let or_ a b =
    match (a, b) with
    | True, _ | _, True -> True
    | False, c | c, False -> c
    | _ -> Or (a, b)

  let rec assume_merge_request_conditions = function
    | (True | False | Atom (Variable_matches _)) as c -> c
    | Atom (Changes _ | Component_changes) -> True
    | Atom (Label _) -> False
    | Not c -> not_ (assume_merge_request_conditions c)
    | And (a, b) ->
        and_
          (assume_merge_request_conditions a)
          (assume_merge_request_conditions b)
    | Or (a, b) ->
        or_
          (assume_merge_request_conditions a)
          (assume_merge_request_conditions b)

  let rec resolve_component_changes set = function
    | (True | False | Atom (Changes _ | Label _ | Variable_matches _)) as c -> c
    | Atom Component_changes -> Atom (Changes set)
    | Not c -> not_ (resolve_component_changes set c)
    | And (a, b) ->
        and_ (resolve_component_changes set a) (resolve_component_changes set b)
    | Or (a, b) ->
        or_ (resolve_component_changes set a) (resolve_component_changes set b)

  (* ENCODING

     The condition is put in disjunctive normal form, i.e. as a disjunction
     of terms, where each term is a conjunction of at most one changeset
     and of an [if:] expression. Terms are then encoded as rules that include
     the job: [changes: changeset, if: expression]. The job is included
     if any of the rules matches, i.e. if the disjunction holds.

     This only supports the conditions that our pipelines actually need.
     It fails if a term needs to test that files of a changeset were not
     modified, or that files of two different changesets were modified.
     Some of those conditions could be encoded with more work:
     - A term [changes a && not (changes b) && e] could be encoded with a rule
       [changes: b, if: e, when: never] followed by [changes: a, if: e],
       provided that this term comes last, since the [never] rule would
       also exclude the terms that come after it.
     - If, assuming that files of a changeset [a] were modified,
       the condition no longer depends on changesets, it can be decided first:
       [changes: a, if: (the rest)], then [changes: a, when: never],
       followed by the rules for the condition assuming that files
       of [a] were not modified.
     - One can also split the condition on the value of a predicate of an
       [if:] expression, encode both halves, and add this predicate (resp. its
       negation) to the [if:] of each rule of the first (resp. second) half:
       the rules of the two halves then cannot match the same pipelines.
     Changesets that are subsets of each other could also be simplified,
     e.g. [changes a && changes (a @ b)] is [changes a]. *)

  (* [if:] expressions, i.e. conditions without changesets. *)
  type if_expression =
    | If_true
    | If_false
    | If_label of {label : string; positive : bool}
    | If_variable_matches of {
        variable : string;
        regex : string;
        positive : bool;
      }
    | If_and of if_expression * if_expression
    | If_or of if_expression * if_expression

  let if_and a b =
    match (a, b) with
    | If_false, _ | _, If_false -> If_false
    | If_true, c | c, If_true -> c
    | _ -> If_and (a, b)

  let if_or a b =
    match (a, b) with
    | If_true, _ | _, If_true -> If_true
    | If_false, c | c, If_false -> c
    | _ -> If_or (a, b)

  let rec convert_if_expression = function
    | If_true | If_false ->
        (* Constant folding removes those from non-constant expressions,
           and constant expressions are handled separately. *)
        assert false
    | If_label {label; positive = true} -> Tezos_ci.Rules.has_mr_label label
    | If_label {label; positive = false} ->
        Gitlab_ci.If.not (Tezos_ci.Rules.has_mr_label label)
    | If_variable_matches {variable; regex; positive = true} ->
        Gitlab_ci.If.(var variable =~ regex_literal regex)
    | If_variable_matches {variable; regex; positive = false} ->
        Gitlab_ci.If.(var variable =~! regex_literal regex)
    | If_and (a, b) ->
        Gitlab_ci.If.(convert_if_expression a && convert_if_expression b)
    | If_or (a, b) ->
        Gitlab_ci.If.(convert_if_expression a || convert_if_expression b)

  (* A term of the disjunctive normal form: [changes && if_],
     where [changes = None] means that the term does not test changesets. *)
  type term = {changes : Tezos_ci.Changeset.t option; if_ : if_expression}

  let and_terms t1 t2 =
    let changes =
      match (t1.changes, t2.changes) with
      | None, changes | changes, None -> changes
      | Some a, Some b ->
          if Tezos_ci.Changeset.encode a = Tezos_ci.Changeset.encode b then
            Some a
          else
            failwith
              (sf
                 "cannot encode a conjunction of changesets: [%s] and [%s]"
                 (String.concat ", " (Tezos_ci.Changeset.encode a))
                 (String.concat ", " (Tezos_ci.Changeset.encode b)))
    in
    {changes; if_ = if_and t1.if_ t2.if_}

  (* Compute the disjunctive normal form of [condition],
     or of its negation if [positive] is [false]. *)
  let rec terms ~positive condition =
    match condition with
    | True -> if positive then [{changes = None; if_ = If_true}] else []
    | False -> if positive then [] else [{changes = None; if_ = If_true}]
    | Atom (Label label) -> [{changes = None; if_ = If_label {label; positive}}]
    | Atom (Variable_matches {variable; regex}) ->
        [
          {changes = None; if_ = If_variable_matches {variable; regex; positive}};
        ]
    | Atom Component_changes ->
        (* [resolve_component_changes] is supposed to be called first. *)
        invalid_arg "Cacio.Condition.encode: unresolved [component_changes]"
    | Atom (Changes set) ->
        if positive then [{changes = Some set; if_ = If_true}]
        else
          failwith
            (sf
               "cannot encode the negation of a changeset: [%s]"
               (String.concat ", " (Tezos_ci.Changeset.encode set)))
    | Not condition -> terms ~positive:(not positive) condition
    | Or (a, b) when positive -> terms ~positive a @ terms ~positive b
    | And (a, b) when not positive -> terms ~positive a @ terms ~positive b
    | And (a, b) | Or (a, b) ->
        let terms_a = terms ~positive a in
        let terms_b = terms ~positive b in
        Fun.flip List.concat_map terms_a @@ fun term_a ->
        List.map (and_terms term_a) terms_b

  let encode ?when_ ?allow_failure condition =
    let terms =
      terms ~positive:true condition
      |> List.filter (fun term ->
             term.if_ <> If_false
             &&
             match term.changes with
             | None -> true
             | Some set ->
                 (* The empty changeset never holds. *)
                 Tezos_ci.Changeset.encode set <> [])
    in
    if List.exists (fun term -> term.changes = None && term.if_ = If_true) terms
    then
      (* If any of the terms is [True],
         the whole condition is equivalent to [True]. *)
      match when_ with
      | None -> None
      | Some when_ -> Some [Gitlab_ci.Util.job_rule ~when_ ?allow_failure ()]
    else
      (* Terms without changesets are merged into one rule,
         whose [if:] expression is the disjunction of those of the terms.
         Their [if:] expressions are sorted and deduplicated,
         so that the result does not depend on their order. *)
      let rules_without_changes =
        let if_expressions =
          terms
          |> List.filter_map (fun term ->
                 match term.changes with
                 | None -> Some term.if_
                 | Some _ -> None)
          |> List.sort_uniq compare
        in
        match if_expressions with
        | [] -> []
        | first :: others ->
            [
              Gitlab_ci.Util.job_rule
                ~if_:(convert_if_expression (List.fold_left if_or first others))
                ?when_
                ?allow_failure
                ();
            ]
      in
      (* Terms with changesets and the same [if:] expression are merged into
         one rule, since [changes a || changes b] is [changes (a @ b)]. *)
      let rules_with_changes =
        let groups =
          List.fold_left
            (fun groups term ->
              match term.changes with
              | None -> groups
              | Some set -> (
                  match List.assoc_opt term.if_ groups with
                  | None -> (term.if_, set) :: groups
                  | Some other ->
                      (term.if_, Tezos_ci.Changeset.union other set)
                      :: List.remove_assoc term.if_ groups))
            []
            terms
        in
        groups
        |> List.sort (fun (a, _) (b, _) -> compare a b)
        |> List.map @@ fun (if_, set) ->
           Gitlab_ci.Util.job_rule
             ~changes:(Tezos_ci.Changeset.encode set)
             ?if_:
               (match if_ with
               | If_true -> None
               | _ -> Some (convert_if_expression if_))
             ?when_
             ?allow_failure
             ()
      in
      Some (rules_without_changes @ rules_with_changes)

  (* Defined last, so that they do not shadow the boolean operators above. *)
  let ( && ) = and_

  let ( || ) = or_
end

type job = {
  uid : int;
  source_location : string * int * int * int;
  name : string;
  stage : stage;
  description : string;
  provider : Tezos_ci.Runner.Provider.t option;
  arch : Tezos_ci.Runner.Arch.t option;
  cpu : Tezos_ci.Runner.CPU.t option;
  storage : Tezos_ci.Runner.Storage.t option;
  tag : Tezos_ci.Runner.Tag.t option;
  image : Tezos_ci.Image.t option;
  needs : (need * job) list;
  parallel : Gitlab_ci.Types.parallel option;
  only_if : Condition.t;
  component_changeset : Tezos_ci.Changeset.t;
  variables : Gitlab_ci.Types.variables;
  before_script : string list;
  script : string list;
  after_script : string list;
  artifacts : Gitlab_ci.Types.artifacts option;
  cache : Gitlab_ci.Types.cache list;
  disable_datadog : bool;
  allow_failure : Gitlab_ci.Types.allow_failure_job option;
  retry : Gitlab_ci.Types.retry option;
  timeout : Gitlab_ci.Types.time_interval option;
  services : Gitlab_ci.Types.service list option;
  id_tokens : Gitlab_ci.Types.id_tokens option;
  environment : Gitlab_ci.Types.environment option;
  resource_group : string option;
}

type trigger = Auto | Immediate | Manual

let fresh_uid =
  let last = ref (-1) in
  fun () ->
    incr last ;
    !last

module UID_set = Set.Make (Int)
module UID_map = Map.Make (Int)

(* GRAPH TRANSFORMATIONS

   Step 1: the user specifies a list of jobs, as well as how they want those jobs
   to be triggered, and under which condition (the [~only_if] of [register_jobs]).
   This list thus has type [(trigger * Condition.t * job) list].

   Step 2: the [make_graph] function converts this list into a graph, of type [job_graph].
   The main differences with the original list are:
   - a [job_graph] is not a list, but a map from job UID,
     making it more efficient to work with;
   - a [job_graph] is transitively closed, i.e. all dependencies are explicitly part
     of the graph even if they were not explicitly given in the original list.
   Additionally, [make_graph] checks that the same job does not appear twice
   in the original list with different triggers.
   The condition of each job of the original list is stored in the graph,
   so that [fix_graph] can combine it with the [~only_if] of the job.

   Step 3: the [fix_graph] function converts the [job_graph] into a [fixed_job_graph].
   This function fixes triggers and conditions.
   By "fix" we mean not only that we set them to corrected values,
   but also that these corrected values are a fixpoint.
   More precisely:
   - triggers are fixed so that if a job has trigger [Auto],
     then all of its dependencies also have trigger [Auto];
   - conditions are fixed so that if a condition causes a job to be included,
     then this condition also causes all dependencies of this job to be included.

   At this point, we took the *intent* of the user (given in step 1),
   and corrected it to something that actually makes sense.
   In particular this prevents some cases of invalid pipelines.

   Step 4 (optional): the [trigger] job is added as a dependency to all jobs
   that should have this dependency.

   Step 5: the [convert_graph] function converts the [fixed_job_graph]
   into a [tezos_job_graph]. This just converts all jobs to [Tezos_ci.tezos_job],
   that can be used by CIAO.

   Those successive transformations are driven by the [convert_jobs] function,
   which is used by all functions that take Cacio jobs and register them as CIAO jobs. *)

(* ACYCLICITY

   The graph transformations above assume that the job graph is acyclic.
   This holds by construction, for the following reason.

   The [uid] of a job is allocated by [fresh_uid] in the same function that
   builds the job record, and the dependencies of this job are given to this
   very function, as its [needs] argument. So the dependencies of a job are
   necessarily built before the job itself, and thus have strictly smaller UIDs.
   Following a dependency edge always strictly decreases the UID,
   so no path can come back to its starting point.

   One cannot circumvent this by defining two jobs recursively:

     let rec a = job ~needs:[(Job, b)] ... and b = job ~needs:[(Job, a)] ...

   is rejected by the compiler ("This kind of expression is not allowed as
   right-hand side of 'let rec'"), because the right-hand sides are function
   applications. Turning the definitions into functions does compile:

     let rec a () = job ~needs:[(Job, b ())] ... and b () = ...

   but each call allocates a fresh UID: this defines infinitely many jobs,
   each of them depending on yet another job, instead of two jobs that
   depend on each other.

   The only place where the [needs] of a job is modified after the job was
   built is [add_dependency_on_job_trigger] (step 4 above).
   See the comment there for why it cannot introduce a cycle either. *)

(* [rev_deps]: UIDs of jobs that directly depend on [job].
   [explicit]: whether the job was explicitly requested
   or automatically added to satisfy dependencies.
   [registered_if]: the disjunction of the conditions with which the job
   was explicitly requested (see [~only_if] in [register_jobs]);
   [Condition.false_] if it was not. *)
type job_graph_node = {
  job : job;
  trigger : trigger option;
  rev_deps : UID_set.t;
  explicit : bool;
  registered_if : Condition.t;
}

type job_graph = job_graph_node UID_map.t

let error_s (file, line, start_char, end_char) message =
  (* We start with [\n] because Dune's progress bar messes with the output. *)
  Printf.eprintf
    "\nFile %S, line %d, characters %d-%d:\nError: %s\n%!"
    file
    line
    start_char
    end_char
    message ;
  exit 1

let error pos x = Printf.ksprintf (error_s pos) x

(* Compute the transitive closure of [jobs] as a [job_graph].
   Also makes sure that the same job is not requested twice with different triggers.
   See GRAPH TRANSFORMATIONS above (step 2). *)
let make_graph (jobs : (trigger * Condition.t * job) list) : job_graph =
  (* [add_job] adds [job] to [acc], as well as its dependencies, recursively.
     [acc] is the resulting graph being built.
     [add_job] also adds [rev_deps] to the list of reverse dependencies of [job].
     [trigger] is the trigger to use for [job]; it can be:
     - [Some _] if the trigger was specified by the user, from the [jobs] list;
     - [None] if the job was added automatically as a dependency.
     [registered_if] is the condition with which the job was specified by
     the user, or [Condition.false_] if it was added automatically. *)
  let rec add_job ~explicit ~trigger ~registered_if ~rev_deps acc job =
    (* Add dependencies of [job], with at least [job] as reverse dependency. *)
    let acc : job_graph_node UID_map.t =
      List.fold_left
        (add_job
           ~explicit:false
           ~trigger:None
           ~registered_if:Condition.false_
           ~rev_deps:(UID_set.singleton job.uid))
        acc
        (List.map snd job.needs)
    in
    (* Add [job], with at least [rev_deps] as reverse dependency. *)
    let update = function
      | None ->
          (* [job] is not in the graph yet, just add it. *)
          Some {job; trigger; rev_deps; explicit; registered_if}
      | Some
          {
            job;
            trigger = old_trigger;
            rev_deps = old_rev_deps;
            explicit = old_explicit;
            registered_if = old_registered_if;
          } ->
          (* [job] is already in the graph, update it. *)
          (* Make sure the triggers are compatible. *)
          let trigger =
            match (old_trigger, trigger) with
            | x, None | None, x ->
                (* If both triggers are [None], it means the job has been added twice
                   as a dependency; we don't know the triggers of its reverse dependencies
                   yet so we keep [None].
                   If one of the trigger is [None] and the other is [Some _],
                   it means the job was both specified by the user (with a trigger),
                   and added automatically. In this case we keep the trigger specified
                   by the user. *)
                x
            | Some old_trigger, Some trigger ->
                (* The job was specified twice in [jobs].
                   This is suspicious but not a problem
                   as long as the triggers are the same. *)
                if old_trigger <> trigger then
                  error
                    job.source_location
                    "job %S is listed twice in the same pipeline but with \
                     different triggers"
                    job.name ;
                Some trigger
          in
          (* A job can be added multiple times because it is the dependency
             of multiple reverse dependencies.
             Make sure all those reverse dependencies are stored. *)
          let rev_deps = UID_set.union rev_deps old_rev_deps in
          (* A job that is specified twice, with different conditions,
             is included if any of those conditions holds. *)
          let registered_if = Condition.(registered_if || old_registered_if) in
          Some
            {
              job;
              trigger;
              rev_deps;
              explicit = explicit || old_explicit;
              registered_if;
            }
    in
    UID_map.update job.uid update acc
  in
  (* Start from the empty graph and use [add_jobs] to add all [jobs]. *)
  List.fold_left
    (fun acc (trigger, registered_if, job) ->
      add_job
        ~explicit:true
        ~trigger:(Some trigger)
        ~registered_if
        ~rev_deps:UID_set.empty
        acc
        job)
    UID_map.empty
    jobs

type fixed_job_graph_node = {
  job : job;
  trigger : trigger;
  only_if : Condition.t;
  explicit : bool;
}

type fixed_job_graph = fixed_job_graph_node UID_map.t

(* Compute the final values for conditions and [trigger]s.
   Assumes there are no cycles.
   See GRAPH TRANSFORMATIONS above (step 3). *)
let fix_graph (graph : job_graph) : fixed_job_graph =
  (* To build the graph, we take all jobs from [graph], fix them,
     and add them to [result].
     But before we fix a job, we need the [trigger] and [only_if]
     of its reverse dependencies.
     So we need to fix those reverse dependencies first.
     [fix_uid] takes the UID of a job, fixes and adds its reverse dependencies recursively,
     then fixes this job and adds it to [result]. *)
  let result : fixed_job_graph ref = ref UID_map.empty in
  let rec fix_uid uid =
    match UID_map.find_opt uid !result with
    | Some result_node ->
        (* Job already visited as dependency of another job. *)
        result_node
    | None ->
        let result_node =
          match UID_map.find_opt uid graph with
          | None ->
              (* Not supposed to happen. *)
              assert false
          | Some {job; trigger; rev_deps; explicit; registered_if} ->
              (* Fix and add reverse dependencies recursively. *)
              let rev_deps = rev_deps |> UID_set.elements |> List.map fix_uid in
              (* Fix [trigger]. *)
              let trigger =
                match trigger with
                | Some Immediate -> Immediate
                | Some ((Auto | Manual) as trigger) ->
                    (* If a job A that was requested to be [Immediate] depends
                       on a job B that was requested to be non-[Immediate],
                       the job A will not actually be [Immediate].
                       So this is probably a mistake.
                       Here we check that this is not the case (with B = [job]). *)
                    ( Fun.flip List.iter rev_deps @@ fun rev_dep ->
                      match rev_dep.trigger with
                      | Auto | Manual -> ()
                      | Immediate ->
                          failwith
                          @@ sf
                               "Job %s, which is Immediate, depends on job %s, \
                                which is non-Immediate; this is probably a \
                                mistake."
                               rev_dep.job.name
                               job.name ) ;
                    trigger
                | None ->
                    (* Job was added automatically because of reverse dependencies.
                       - If all explicit reverse dependencies are [Manual],
                         we don't want to trigger this job automatically;
                         it must also be [Manual].
                       - If there is an explicit reverse dependency that is [Immediate],
                         the job must be [Immediate].
                       - Else it should be [Auto]. *)
                    let auto_rev_deps = ref false in
                    let immediate_rev_deps = ref false in
                    let manual_rev_deps = ref false in
                    ( Fun.flip List.iter rev_deps @@ fun rev_dep ->
                      match rev_dep.trigger with
                      | Auto -> auto_rev_deps := true
                      | Immediate -> immediate_rev_deps := true
                      | Manual -> manual_rev_deps := true ) ;
                    if !immediate_rev_deps then Immediate
                    else if !auto_rev_deps then Auto
                    else if !manual_rev_deps then Manual
                    else
                      (* No reverse dependency, yet the job was added automatically?
                         This does not make sense. *)
                      assert false
              in
              (* Fix the job's conditions so that it becomes the disjunction
                 of the conditions of its transitive dependencies (including itself)
                 that were explicitly added. The condition of a job that was
                 explicitly added is its [~only_if] and the condition with
                 which it was registered. *)
              let only_if =
                let initial_only_if =
                  if explicit then
                    (* [registered_if] may refer to [component_changes]:
                       it means the changeset of the component of [job]. *)
                    Condition.(
                      job.only_if
                      && resolve_component_changes
                           job.component_changeset
                           registered_if)
                  else
                    (* This job is only present because it is a dependency of another job.
                       So its trigger conditions are irrelevant: we only want this job
                       to be present if one of its reverse dependencies is present. *)
                    Condition.false_
                in
                rev_deps
                |> List.map (fun node -> node.only_if)
                |> List.fold_left Condition.( || ) initial_only_if
              in
              {job; trigger; only_if; explicit}
        in
        result := UID_map.add uid result_node !result ;
        result_node
  in
  (* Make sure all jobs from the input [graph] are visited at least once. *)
  UID_map.iter
    (fun uid _ ->
      let _ : fixed_job_graph_node = fix_uid uid in
      ())
    graph ;
  !result

(* Add a dependency on [job_trigger] in all jobs that are not [Immediate] or [Manual].
   See GRAPH TRANSFORMATIONS above (step 4).

   This is the only place where the [needs] of a job is modified after the job
   was built, i.e. the only place where a dependency edge can point to a job
   with a larger UID (see ACYCLICITY above). It cannot introduce a cycle:
   all edges that are added point to [job_trigger], and [job_trigger] is defined
   with no dependency at all (see the definition of [job_trigger] at the end of
   this file), so no path can leave it and come back to it.
   In particular, [job_trigger] itself is registered with trigger [Manual]
   (see [get_jobs]) and is thus left unchanged below: it gets no self-loop. *)
let add_dependency_on_job_trigger (job_trigger : job) (graph : fixed_job_graph)
    : fixed_job_graph =
  (* The actual [trigger] job is defined deep inside [code_verification.ml]
     (look for [job_start]). CIAO only really cares about the name of the job,
     so we hackishly redefine it here. *)
  Fun.flip UID_map.map graph @@ fun node ->
  match node.trigger with
  | Immediate | Manual -> node
  | Auto ->
      let job = {node.job with needs = (Job, job_trigger) :: node.job.needs} in
      {node with job}

let convert_stage (trigger : trigger) (stage : stage) : Tezos_ci.Stage.t =
  match (stage, trigger) with
  | Start, _ -> Tezos_ci.Stages.start
  | Build, _ -> Tezos_ci.Stages.build
  | Test, Immediate ->
      (* In the future, we plan to remove the sanity stage.
         Hence why we do not expose a [Sanity] constructor in type [stage].
         But for now, immediate test jobs are still supposed to be in the sanity stage. *)
      Tezos_ci.Stages.sanity
  | Test, _ -> Tezos_ci.Stages.test
  | Publish, _ -> Tezos_ci.Stages.publish

type tezos_job_graph = Tezos_ci.tezos_job UID_map.t

(* Convert jobs to [Tezos_ci] jobs.
   See GRAPH TRANSFORMATIONS above (step 5).

   By default, [Publish] jobs are non-interruptible and other jobs are interruptible.
   Setting [interruptible_pipeline] to [false] makes all jobs non-interruptible.
   Setting [interruptible_publish] to [true] makes publish jobs interruptible.

   Non-interruptible [Publish] jobs use non-interruptible runners.
   Other jobs may use any runner (interruptible or not).
   [interruptible_pipeline] has no impact on the choice of runners.
   Setting [interruptible_publish] to [true] allows publish jobs to use interruptible runners.

   The job [rules] encode the conditions of jobs. If [merge_request] is [false],
   conditions that only make sense for merge requests are replaced by their
   value outside of merge requests (see [assume_merge_request_conditions]). *)
let convert_graph ?(interruptible_pipeline = true)
    ?(interruptible_publish = false) ?(merge_request = false) ~pipeline_name
    (graph : fixed_job_graph) : tezos_job_graph =
  let condition only_if =
    if merge_request then only_if
    else Condition.assume_merge_request_conditions only_if
  in
  (* Check that jobs that were explicitly added to the pipeline can be
     included. A job whose condition never holds in this pipeline, for instance
     because it is the changeset of a component that has no [paths], was
     probably not meant to be added. Jobs that were only added because other
     jobs need them have the conditions of those jobs, so checking those jobs
     is enough. This check is done before converting jobs, because converting
     a job with no rule fails, and dependencies are converted first: the error
     would then be about a dependency instead of the job that was added. *)
  ( Fun.flip UID_map.iter graph @@ fun _ {job; only_if; explicit; trigger = _} ->
    let never_included =
      match Condition.encode (condition only_if) with
      | Some [] -> true
      | Some (_ :: _) | None -> false
      | exception Failure _ ->
          (* Reported when converting the job, with a better error message. *)
          false
    in
    if explicit && never_included then
      error
        job.source_location
        "job %s was explicitly added to pipeline %s, in which its condition \
         never holds, so it would never be included: check its ~only_if, and \
         the ~only_if of register_jobs"
        job.name
        pipeline_name ) ;
  (* To build the graph, we take all jobs from [graph], convert them,
     and add them to [result].
     But before we convert a job, we need the converted version of its dependencies.
     So we need to fix those dependencies first.
     [convert_uid] takes the UID of a job, converts its dependencies recursively,
     then converts this job and adds it to [result]. *)
  let result = ref UID_map.empty in
  let rec convert_uid uid =
    match UID_map.find_opt uid !result with
    | Some result_node ->
        (* Job already visited as dependency of another job. *)
        result_node
    | None ->
        let result_node =
          match UID_map.find_opt uid graph with
          | None ->
              (* Not supposed to happen. *)
              assert false
          | Some
              {
                job =
                  {
                    uid = _;
                    source_location;
                    name;
                    stage;
                    description;
                    provider;
                    arch;
                    cpu;
                    storage;
                    tag;
                    image;
                    needs;
                    parallel;
                    only_if = _;
                    component_changeset = _;
                    variables;
                    before_script;
                    script;
                    after_script;
                    artifacts;
                    cache;
                    disable_datadog;
                    allow_failure;
                    retry;
                    timeout;
                    services;
                    id_tokens;
                    environment;
                    resource_group;
                  };
                trigger;
                only_if;
                explicit = _;
              } ->
              (* Convert dependencies recursively. *)
              let dependencies =
                let needs =
                  List.map
                    (fun (need, dep) -> (need, convert_uid dep.uid))
                    needs
                in
                Fun.flip List.map needs @@ fun (need, dep) ->
                match need with
                | Job -> Tezos_ci.Job dep
                | Artifacts -> Tezos_ci.Artifacts dep
              in
              (* Compute [rules] from on the job's fixed changeset,
                 whether this is a merge request pipeline ([merge_request]),
                 and the [trigger]. *)
              let rules =
                let (when_, allow_failure) :
                    Gitlab_ci.Types.when_ option
                    * Gitlab_ci.Types.allow_failure_rule option =
                  match trigger with
                  | Auto | Immediate -> (None, None)
                  | Manual ->
                      ( Some Manual,
                        match allow_failure with
                        | Some No ->
                            (* Make sure that one can disable the [allow_failure: true]
                               that is added by default (by [Gitlab_ci.Util.job_rule])
                               by specifying [~allow_failure: No]. *)
                            Some No
                        | None | Some (Yes | With_exit_codes _) -> None )
                in
                try Condition.encode ?when_ ?allow_failure (condition only_if)
                with Failure message ->
                  error
                    source_location
                    "job %s: %s, either in its ~only_if, in the ~only_if of a \
                     job that needs it, or in the ~only_if of register_jobs"
                    name
                    message
              in
              let interruptible, interruptible_runner =
                match stage with
                | Start | Build | Test ->
                    (* Build and test jobs are canceled if another pipeline starts.
                       This can be overridden by [interruptible_pipeline].
                       The runner itself can always be preempted, to reduce costs.
                       Start jobs cannot be non-interruptible if we want build and test
                       jobs to be interruptible, because a rule of GitLab is that as soon
                       as a non-interruptible job started, the whole pipeline can no
                       longer be interrupted
                       (see https://docs.gitlab.com/ci/yaml/#interruptible).
                       So we use the same interruptibility for the start stage. *)
                    if interruptible_pipeline then (true, None)
                    else (false, None)
                | Publish ->
                    (* Publish jobs are not canceled if another pipeline starts.
                       This is to avoid partial publications.
                       This can be overridden by [interruptible_publish].
                       The runner can be preempted only if the job is interruptible,
                       for the same reason (avoiding partial publications). *)
                    if interruptible_publish then (true, None)
                    else (false, Some false)
              in
              let retry : Gitlab_ci.Types.retry option =
                match retry with
                | Some _ -> retry
                | None -> (
                    match stage with
                    | Start | Build | Test -> None
                    | Publish -> Some Tezos_ci.no_retry)
              in
              let dev_infra =
                match provider with
                | None | Some GCP | Some AWS -> false
                | Some GCP_dev -> true
              in
              Tezos_ci.job
                ~__POS__:source_location
                ~name
                ~stage:(convert_stage trigger stage)
                ~description
                ~dev_infra
                ?arch
                ?cpu
                ?storage
                ?tag
                ?image
                ~dependencies:(Dependent dependencies)
                ?parallel
                ?environment
                ?resource_group
                ?rules
                ?services
                ?id_tokens
                ~interruptible
                ?interruptible_runner
                ?retry
                ?timeout
                ?variables:
                  (match variables with [] -> None | _ :: _ -> Some variables)
                ?artifacts
                ~datadog:(not disable_datadog)
                ?allow_failure
                ?cache:(match cache with [] -> None | _ :: _ -> Some cache)
                ~before_script
                script
                ~after_script
        in
        result := UID_map.add uid result_node !result ;
        result_node
  in
  (* Make sure all jobs from the input [graph] are visited at least once. *)
  UID_map.iter
    (fun uid _ ->
      let _ : Tezos_ci.tezos_job = convert_uid uid in
      ())
    graph ;
  !result

(* Convert user-specified jobs into [Tezos_ci] jobs.
   See GRAPH TRANSFORMATIONS. *)
let convert_jobs ?interruptible_pipeline ?interruptible_publish
    ?with_job_trigger ?merge_request ~pipeline_name
    (jobs : (trigger * Condition.t * job) list) : Tezos_ci.tezos_job list =
  jobs |> make_graph |> fix_graph
  |> (match with_job_trigger with
     | None -> Fun.id
     | Some job_trigger -> add_dependency_on_job_trigger job_trigger)
  |> convert_graph
       ?interruptible_pipeline
       ?interruptible_publish
       ?merge_request
       ~pipeline_name
  |> UID_map.bindings |> List.map snd

let parameterize make =
  let table = Hashtbl.create 8 in
  fun value ->
    match Hashtbl.find_opt table value with
    | None ->
        let result = make value in
        Hashtbl.add table value result ;
        result
    | Some result -> result

module type COMPONENT = sig
  val name : string

  val paths : string list
end

module type COMPONENT_API = sig
  val job :
    __POS__:string * int * int * int ->
    stage:stage ->
    description:string ->
    ?provider:Tezos_ci.Runner.Provider.t ->
    ?arch:Tezos_ci.Runner.Arch.t ->
    ?cpu:Tezos_ci.Runner.CPU.t ->
    ?storage:Tezos_ci.Runner.Storage.t ->
    ?tag:Tezos_ci.Runner.Tag.t ->
    ?image:Tezos_ci.Image.t ->
    ?only_if:Condition.t ->
    ?needs:(need * job) list ->
    ?parallel:Gitlab_ci.Types.parallel ->
    ?environment:Gitlab_ci.Types.environment ->
    ?resource_group:string ->
    ?variables:Gitlab_ci.Types.variables ->
    ?artifacts:Gitlab_ci.Types.artifacts ->
    ?cache:Gitlab_ci.Types.cache list ->
    ?cargo_cache:bool ->
    ?sccache:sccache_config ->
    ?dune_cache:bool ->
    ?disable_datadog:bool ->
    ?allow_failure:Gitlab_ci.Types.allow_failure_job ->
    ?retry:Gitlab_ci.Types.retry ->
    ?timeout:Gitlab_ci.Types.time_interval ->
    ?services:Gitlab_ci.Types.service list ->
    ?id_tokens:Gitlab_ci.Types.id_tokens ->
    ?script:string list ->
    string ->
    job

  type tezt_timeout = No_timeout | Minutes of int

  val tezt_job :
    __POS__:string * int * int * int ->
    pipeline:[`merge_request | `scheduled] ->
    description:string ->
    ?provider:Tezos_ci.Runner.Provider.t ->
    ?arch:Tezos_ci.Runner.Arch.t ->
    ?cpu:Tezos_ci.Runner.CPU.t ->
    ?storage:Tezos_ci.Runner.Storage.t ->
    ?tag:Tezos_ci.Runner.Tag.t ->
    ?only_if:Condition.t ->
    ?needs:(need * job) list ->
    ?disable_datadog:bool ->
    ?allow_failure:Gitlab_ci.Types.allow_failure_job ->
    ?tezt_exe:string ->
    ?global_timeout:tezt_timeout ->
    ?test_timeout:tezt_timeout ->
    ?parallel_jobs:int ->
    ?parallel_tests:int ->
    ?retry_jobs:int ->
    ?retry_tests:int ->
    ?test_selection:Tezt_core.TSL_AST.t ->
    ?before_script:string list ->
    ?select_tezts:bool ->
    string ->
    job

  val register_scheduled_pipeline :
    description:string -> string -> (trigger * job) list -> unit

  val register_dedicated_release_pipeline :
    ?tag_rex:string -> (trigger * job) list -> unit

  val register_dedicated_test_release_pipeline :
    ?tag_rex:string -> (trigger * job) list -> unit

  val register_dedicated_prerelease_pipeline :
    ?tag_rex:string -> (trigger * job) list -> unit

  val register_dedicated_test_prerelease_pipeline :
    ?tag_rex:string -> (trigger * job) list -> unit
end

(* A global pipeline.

   Cacio needs to know [name], [rule], [description], [variables] and
   [auto_cancel] to register the pipeline with CIAO in [close],
   and the other fields to know how to convert the jobs of this pipeline
   (see [get_jobs]).

   [jobs] is the list of jobs that were added with [register_jobs],
   with the condition they were registered with,
   in reverse order of registration.

   This record is defined in its own module because several of its fields
   ([name], [description], [variables]) are also fields of type [job]:
   defining it at toplevel would change how [job] field accesses are
   disambiguated in the rest of this file. *)
module Global_pipeline = struct
  type t = {
    name : string;
    rule : Gitlab_ci.If.t Lazy.t;
    description : string;
    variables : Gitlab_ci.Types.variables option;
    auto_cancel : Gitlab_ci.Types.auto_cancel option;
    interruptible_pipeline : bool option;
    interruptible_publish : bool option;
    merge_request : bool option;
    with_job_trigger : bool;
    with_datadog_pipeline_trace : bool;
    allow_manual_jobs : bool;
    mutable jobs : (trigger * Condition.t * job) list;
  }
end

type global_pipeline = Global_pipeline.t

(* Pipelines that were defined with [new_global_pipeline],
   in reverse order of definition. *)
let global_pipelines : global_pipeline list ref = ref []

(* Whether [close] was called. *)
let closed = ref false

let check_not_closed what =
  if !closed then
    failwith (sf "cannot register %s: Cacio.close has already been called" what)

let new_global_pipeline ?variables ?auto_cancel ?interruptible_pipeline
    ?interruptible_publish ?merge_request ?(with_job_trigger = false)
    ?(with_datadog_pipeline_trace = true) ?(allow_manual_jobs = true)
    ~description name rule =
  check_not_closed (sf "pipeline %s" name) ;
  let pipeline =
    Global_pipeline.
      {
        name;
        rule;
        description;
        variables;
        auto_cancel;
        interruptible_pipeline;
        interruptible_publish;
        merge_request;
        with_job_trigger;
        with_datadog_pipeline_trace;
        allow_manual_jobs;
        jobs = [];
      }
  in
  global_pipelines := pipeline :: !global_pipelines ;
  pipeline

let is_manual =
 fun (mode, _, _) ->
  match mode with Manual -> true | Auto | Immediate -> false

let check_no_manual_jobs pipeline_name
    (jobs : (trigger * Condition.t * job) list) =
  match List.filter is_manual jobs with
  | [] -> ()
  | _ :: _ as manual_jobs ->
      failwith
        (sf
           "the following jobs are manual in the %s pipeline, which does not \
            allow manual jobs: %s"
           pipeline_name
           (String.concat
              ", "
              (List.map (fun (_, _, job) -> job.name) manual_jobs)))

let register_jobs ?(only_if = Condition.true_) (pipeline : global_pipeline) jobs
    =
  let open Global_pipeline in
  check_not_closed "jobs" ;
  let jobs = List.map (fun (trigger, job) -> (trigger, only_if, job)) jobs in
  if not pipeline.allow_manual_jobs then check_no_manual_jobs pipeline.name jobs ;
  pipeline.jobs <- List.rev_append jobs pipeline.jobs

(* The lock file that gives the dune version of the CI images built from
   this commit. *)
let dune_lock_file = "opam/virtual/octez-deps.opam.locked"

(* [dune_minor_version] is the version of dune in [dune_lock_file] without
   its patch number, for instance ["3.24"] for dune 3.24.2. The lock file is
   expected to contain exactly one line that matches [dune_version_rex].

   It is part of the key of the dune caches, because two dune versions
   should not share a cache:
   - they may store their cache in different folders: dune 3.22 moved it
     from [_dune_cache] to [_dune_cache/db]. [dune cache trim] only trims
     the folder of the version that runs it, so the folder of the other
     version stays in the cache forever;
   - they may compute different keys for the same rule: dune 3.23 and 3.25
     changed them. A version then never reuses the entries of the other.

   The patch number is left out so that the caches survive patch upgrades:
   no patch release from dune 3.10 to dune 3.25 changed the keys.

   Lazy, so that the file is read only when a job uses the dune cache. *)
let dune_minor_version =
  lazy
    (let open Tezt_core.Base in
     (* [`Multiline]: [^] and [$] match at the beginning and at the end of
        each line of the file. The group captures the major and minor
        numbers. *)
     let dune_version_rex =
       rex
         ~opts:[`Multiline]
         "^ *\"dune\" *\\{ *= *\"([0-9]+\\.[0-9]+)[0-9.]*\" *} *$"
     in
     match matches (read_file dune_lock_file) dune_version_rex with
     | [minor_version] -> minor_version
     | versions ->
         failwith
           (sf
              "%s: expected exactly one line that matches %s, found %d"
              dune_lock_file
              (show_rex dune_version_rex)
              (List.length versions)))

(* Defined at the end of this module. *)
let job_trigger : job option ref = ref None

(* Defined at the end of this module. *)
let job_datadog_pipeline_trace : job option ref = ref None

let get_jobs (pipeline : global_pipeline) =
  let job_trigger, job_datadog_pipeline_trace =
    match (!job_trigger, !job_datadog_pipeline_trace) with
    | None, _ | _, None ->
        (* [get_jobs] is not supposed to be called before this module
           is fully initialized. *)
        assert false
    | Some a, Some b -> (a, b)
  in
  let open Global_pipeline in
  let jobs = List.rev pipeline.jobs in
  let jobs =
    if pipeline.with_datadog_pipeline_trace then
      (Auto, Condition.true_, job_datadog_pipeline_trace) :: jobs
    else jobs
  in
  let jobs =
    if pipeline.with_job_trigger then
      (Manual, Condition.true_, job_trigger) :: jobs
    else jobs
  in
  convert_jobs
    ?interruptible_pipeline:pipeline.interruptible_pipeline
    ?interruptible_publish:pipeline.interruptible_publish
    ?merge_request:pipeline.merge_request
    ~pipeline_name:pipeline.name
    ?with_job_trigger:
      (if pipeline.with_job_trigger then Some job_trigger else None)
    jobs

(* Register all pipelines that were defined with [new_global_pipeline] with CIAO.

   Pipelines cannot be registered with CIAO as soon as they are defined,
   since CIAO needs the full list of jobs of a pipeline at registration time,
   and components add jobs to global pipelines after those are defined. *)
let close () =
  if !closed then failwith "Cacio.close has already been called" ;
  closed := true ;
  Fun.flip List.iter (List.rev !global_pipelines)
  @@ fun (pipeline : global_pipeline) ->
  let open Global_pipeline in
  Tezos_ci.Pipeline.register
    ?variables:pipeline.variables
    ?auto_cancel:pipeline.auto_cancel
    ~description:pipeline.description
    ~jobs:(get_jobs pipeline)
    pipeline.name
    (Lazy.force pipeline.rule)

let release_tag_rexes = ref String_set.empty

let get_release_tag_rexes () = String_set.elements !release_tag_rexes

(* [job_select_tezts] will be initialized further down. *)
let job_select_tezts = ref None

let declared_jobs = ref String_map.empty

let get_declared_jobs () = !declared_jobs

(* Data to be written using [output_tezt_job_list]. *)
type tezt_job_info = {
  pipeline : [`merge_request | `scheduled];
  component : string option;
  variant : string option;
  parallel_jobs : int;
  parallel_tests : int;
}

let tezt_jobs : tezt_job_info list ref = ref []

let output_tezt_job_list path =
  let ch = open_out path in
  Fun.protect ~finally:(fun () -> close_out ch) @@ fun () ->
  ( Fun.flip List.iter !tezt_jobs
  @@ fun {pipeline; component; variant; parallel_jobs; parallel_tests} ->
    let component = Option.value component ~default:"" in
    let variant = Option.value variant ~default:"" in
    assert (not @@ String.exists (( = ) ',') component) ;
    assert (not @@ String.exists (( = ) ',') variant) ;
    Printf.fprintf
      ch
      "%s,%s,%s,%d,%d\n"
      (match pipeline with
      | `merge_request -> "merge_request"
      | `scheduled -> "scheduled")
      component
      variant
      parallel_jobs
      parallel_tests ) ;
  flush ch

(* We could avoid using a functor if we required the user of this module
   to pass the component's [name] and [paths] to the functions that need them,
   but in practice this would be less convenient since all functions need at least
   one of them. *)
module Make (Component : COMPONENT) : COMPONENT_API = struct
  let component_changeset = Tezos_ci.Changeset.make Component.paths

  let is_a_valid_name =
    String.for_all (function
      | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '-' -> true
      | _ -> false)

  let () =
    if not (is_a_valid_name Component.name) then
      failwith @@ sf "Cacio: invalid component name: %S" Component.name

  (* Users of Cacio just specify a [string] for the [name];
     we don't want them to provide a [string option].
     But in this module, we want the type-checker to force us to check
     whether the name is empty (for the [Shared] module).

     Another solution would be to define two functors:
     - one where the name is optional;
     - a second one where the name is mandatory;
     and to only expose the second one.
     This would encode, in types, the fact that there is a [Shared] component.
     But it would be heavier, and types would still not exactly capture
     the intent, since the empty name would become an invalid value. *)
  module Component = struct
    include Component

    let name = if name = "" then None else Some name
  end

  let make_name name =
    match Component.name with
    | None -> name
    | Some component -> component ^ "." ^ name

  let job ~__POS__:source_location ~stage ~description ?provider ?arch ?cpu
      ?storage ?tag ?image ?(only_if = Condition.component_changes)
      ?(needs = []) ?parallel ?environment ?resource_group ?(variables = [])
      ?artifacts ?(cache = []) ?(cargo_cache = false) ?sccache
      ?(dune_cache = false) ?(disable_datadog = false) ?allow_failure ?retry
      ?timeout ?services ?id_tokens ?(script = []) name =
    let name = make_name name in
    declared_jobs := String_map.add name source_location !declared_jobs ;
    let before_script = [] in
    let after_script = [] in
    (* Check that no dependency is in an ulterior stage. *)
    ( Fun.flip List.iter needs @@ fun (_, dep) ->
      if compare_stages dep.stage stage > 0 then
        error
          source_location
          "job %s, which is in stage '%s', cannot depend on %s, which is in \
           ulterior stage '%s'"
          name
          (show_stage stage)
          dep.name
          (show_stage dep.stage) ) ;
    (* ~dune_cache *)
    let dune_cache_path = "$CI_PROJECT_DIR/_dune_cache" in
    let cache =
      if dune_cache then
        Gitlab_ci.Util.cache
          ~policy:Gitlab_ci.Types.Pull_push
          ~key:
            (sf
               "dune_cache-%s-%s"
               (Lazy.force dune_minor_version)
               Gitlab_ci.Predefined_vars.(show ci_job_name_slug))
          [dune_cache_path]
        :: cache
      else cache
    in
    let variables =
      if dune_cache then
        [
          ("DUNE_CACHE", "enabled");
          ("DUNE_CACHE_STORAGE_MODE", "hardlink");
          ("DUNE_CACHE_ROOT", dune_cache_path);
        ]
        @ variables
      else variables
    in
    let after_script =
      if dune_cache then
        ["eval $(opam env)"; "dune cache trim --size=5GB"] @ after_script
      else after_script
    in
    (* ~cargo_cache *)
    let cache =
      if cargo_cache then
        Gitlab_ci.Util.cache
          ~policy:Gitlab_ci.Types.Pull_push
          ~key:("cargo-" ^ Gitlab_ci.Predefined_vars.(show ci_job_name_slug))
          [
            (* The cache folder contains the .crate (tar.gz) files. *)
            Tezos_ci.Cargo.home // "registry/cache";
            (* The index folder contains the database of all
                 available crates on crates.io. *)
            Tezos_ci.Cargo.home // "registry/index";
            (* The src folder contains the unzipped source code
                 ready for compilation. *)
            Tezos_ci.Cargo.home // "registry/src";
            (* cargo_home // "git/db";
                 These are "bare" git repositories. They contain all
                 the compressed git history and objects. We might
                 agree to add them later *)
          ]
        :: cache
      else cache
    in
    let variables =
      if cargo_cache then [("CARGO_NET_OFFLINE", "false")] @ variables
      else variables
    in
    (* ~sccache *)
    let variables =
      match sccache with
      | None -> variables
      | Some {error_log; log; policy} ->
          List.flatten
            [
              [
                (* force incremental build in cargo

                   see https://github.com/mozilla/sccache?tab=readme-ov-file#known-caveats *)
                ("CARGO_INCREMENTAL", "0");
                (* we use GCP backend in r/w mode *)
                ("SCCACHE_GCS_BUCKET", "$GCP_SCCACHE_BUCKET");
                ( "SCCACHE_GCS_RW_MODE",
                  match policy with
                  | Some Pull | None -> "READ_ONLY"
                  | Some (Pull_push | Push) -> "READ_WRITE" );
                ("SCCACHE_GCS_KEY_PREFIX", "sccache");
                (* if network error, fail over local rust compiler instead of stopping *)
                ("SCCACHE_IGNORE_SERVER_IO_ERROR", "1");
                (* daemon does not stop if no client request *)
                ("SCCACHE_IDLE_TIMEOUT", "0");
              ];
              (match error_log with
              | None -> []
              | Some x -> [("SCCACHE_ERROR_LOG", x)]);
              (match log with None -> [] | Some x -> [("SCCACHE_LOG", x)]);
              variables;
            ]
    in
    let before_script =
      match sccache with
      | None -> before_script
      | Some _ -> ". ./scripts/ci/sccache-start.sh" :: before_script
    in
    let after_script =
      match sccache with
      | None -> after_script
      | Some _ -> "./scripts/ci/sccache-stop.sh" :: after_script
    in
    {
      uid = fresh_uid ();
      source_location;
      name;
      stage;
      description;
      provider;
      arch;
      cpu;
      storage;
      tag;
      image;
      needs;
      parallel;
      only_if = Condition.resolve_component_changes component_changeset only_if;
      component_changeset;
      variables;
      before_script;
      script;
      after_script;
      artifacts;
      cache;
      disable_datadog;
      allow_failure;
      retry;
      timeout;
      services;
      id_tokens;
      environment;
      resource_group;
    }

  module SH = struct
    (* Mini-module to help craft large shell commands. *)

    (* [arguments] is a list of list.
       For instance, it can be [["--verbose"]; ["--log-file"; "logs.txt"]].
       Using a list of list instead of a list allows to
       group related arguments together without ocamlformat ungrouping them.
       It also allows to easily insert optional arguments.

       This does not quote because we sometimes want to insert variables.
       So, use with caution. *)
    let command executable arguments =
      String.concat " " (executable :: List.flatten arguments)

    let redirect_stdout_to path command = command ^ " > " ^ path

    let wrap_with executable arguments cmd =
      command executable arguments ^ " " ^ cmd

    let quote = Filename.quote
  end

  type tezt_timeout = No_timeout | Minutes of int

  let tezt_job ~__POS__:source_location ~pipeline ~description ?provider ?arch
      ?(cpu = Tezos_ci.Runner.CPU.Tezt) ?storage ?tag ?only_if ?(needs = [])
      ?disable_datadog ?allow_failure ?tezt_exe ?(global_timeout = Minutes 30)
      ?(test_timeout = Minutes 9) ?(parallel_jobs = 1) ?(parallel_tests = 1)
      ?retry_jobs ?(retry_tests = 0) ?(test_selection = Tezt_core.TSL_AST.True)
      ?(before_script = []) ?(select_tezts = true) variant =
    if not (is_a_valid_name variant) then
      failwith @@ sf "Cacio.tezt_job: invalid variant name: %S" variant ;
    let select_tezts =
      select_tezts
      && match pipeline with `merge_request -> true | `scheduled -> false
    in
    let record_dir =
      let dir =
        match Component.name with
        | None -> "tezt/records"
        | Some name -> "tezt/records" // name
      in
      if variant = "" then dir else dir // variant
    in
    let junit_xml = "tezt-junit.xml" in
    let variables =
      [
        (* The following variable must be an environment variable
           because it is not only used in the YAML. *)
        ("TEZT_NO_NPX", "true");
      ]
    in
    let variables_to_echo =
      (* Later this could be computed from [variables], but for now we try to reduce
         the diff as much as possible to ease reviewing. *)
      "CI_NODE_INDEX" :: "CI_NODE_TOTAL" :: List.map fst variables
    in
    let cmd_echo_variables =
      let message =
        variables_to_echo
        |> List.map (fun var -> sf {|%s=\"${%s}\"|} var var)
        |> String.concat " "
      in
      "echo \"" ^ message ^ "\""
    in
    (* It would be a good idea to define the arguments that control test selection
       only once, to share the code for both [tezt.sh] invocations,
       as it is important that exactly the same tests are selected.
       But this makes the diff for the merge request that introduces this function
       harder to read, so for now we don't. *)
    let cmd_store_list_of_selected_tests =
      SH.command
        "./scripts/ci/tezt.sh"
        [
          (match tezt_exe with
          | None -> []
          | Some path -> ["--tezt-exe"; SH.quote path]);
          [
            (if select_tezts then "--with-select-tezts"
             else "--without-select-tezts");
          ];
          ["--"];
          ["'" ^ Tezt_core.TSL.show test_selection ^ "'"];
          [
            "--from-record";
            (* Ideally we woud use SH.quote here.
               For now we don't because it makes the diff harder to read. *)
            record_dir;
          ];
          ["--job"; "${CI_NODE_INDEX:-1}/${CI_NODE_TOTAL:-1}"];
          ["--list-tsv"];
        ]
      |> SH.redirect_stdout_to "selected_tezts.tsv"
    in
    let cmd_run_tests =
      let junit_tags =
        (* List of tags to include in JUnit reports that we send to DataDog. *)
        [
          (* Tags that change the job that runs the test.
             Useful to be able to filter on only a specific job type in DataDog. *)
          "flaky";
          "time_sensitive";
          "slow";
          "extra";
          (* Tags that denote the owner of tests.
             Useful in case we want to send alerts to specific teams. *)
          "infrastructure";
          "layer1";
          "tezos2";
          "etherlink";
          (* Tags that change alert thresholds. *)
          "memory_hungry";
        ]
      in
      SH.command
        "./scripts/ci/tezt.sh"
        [
          ["--send-junit"; junit_xml];
          (match Component.name with
          | None -> []
          | Some name -> ["--datadog-service"; name]);
          (match tezt_exe with
          | None -> []
          | Some path -> ["--tezt-exe"; SH.quote path]);
          [
            (if select_tezts then "--with-select-tezts"
             else "--without-select-tezts");
          ];
          ["--"];
          ["'" ^ Tezt_core.TSL.show test_selection ^ "'"];
          ["--color"];
          ["--log-buffer-size"; "5000"];
          ["--log-file"; "tezt.log"];
          (match global_timeout with
          | No_timeout -> []
          | Minutes m -> ["--global-timeout"; string_of_int (60 * m)]);
          (match test_timeout with
          | No_timeout -> []
          | Minutes m -> ["--test-timeout"; string_of_int (60 * m)]);
          ["--on-unknown-regression-files"; "fail"];
          ["--junit"; junit_xml];
          ["--junit-mem-peak"; SH.quote "dd_tags[memory.peak]"];
          [
            "--from-record";
            (* Ideally we woud use SH.quote here.
               For now we don't because it makes the diff harder to read. *)
            record_dir;
          ];
          ["--job"; "${CI_NODE_INDEX:-1}/${CI_NODE_TOTAL:-1}"];
          ["--record"; "tezt-results.json"];
          ["--job-count"; string_of_int parallel_tests];
          ["--retry"; string_of_int retry_tests];
          ["--record-mem-peak"];
          ["--mem-warn"; "5_000_000_000"];
          (match pipeline with
          | `scheduled -> ["--keep-going"]
          | `merge_request -> []);
          ( Fun.flip List.concat_map junit_tags @@ fun tag ->
            ["--junit-tag"; Printf.sprintf "'dd_tags[tezt-tag.%s]=%s'" tag tag]
          );
        ]
    in
    let wrap_with_timeout command =
      (* Wrapping the Tezt call with the [timeout] command allows to avoid GitLab timeouts.
         The latter cause artifacts to be lost.
         See https://gitlab.com/gitlab-org/gitlab/-/issues/19818. *)
      match global_timeout with
      | No_timeout -> command
      | Minutes m ->
          SH.wrap_with
            "timeout"
            [["-k"; "60"]; [string_of_int (60 * (m + 1))]]
            command
    in
    let wrap_with_exit_code = SH.wrap_with "./scripts/ci/exit_code.sh" [] in
    let needs =
      if select_tezts then
        match !job_select_tezts with
        | None -> failwith "job_select_tezts has not been initialized"
        | Some job -> (Artifacts, job) :: needs
      else needs
    in
    let tezt_job_info =
      {
        pipeline;
        component = Component.name;
        variant = (if variant = "" then None else Some variant);
        parallel_jobs;
        parallel_tests;
      }
    in
    tezt_jobs := tezt_job_info :: !tezt_jobs ;
    job
      (if variant = "" then "tezt" else "tezt-" ^ variant)
      ~__POS__:source_location
      ~stage:Test
      ~description
      ?provider
      ?arch
      ~cpu
      ?storage
      ?tag
      ~image:Tezos_ci.Images.Base_images.alpine_e2etest
      ?only_if
      ~needs
      ?parallel:
        (if parallel_jobs > 1 then Some (Vector parallel_jobs) else None)
      ~variables
      ~artifacts:
        (Gitlab_ci.Util.artifacts
           ~reports:(Gitlab_ci.Util.reports ~junit:junit_xml ())
           [
             "selected_tezts.tsv";
             "tezt.log";
             "tezt-*.log";
             "tezt-results.json";
             junit_xml;
           ]
           ~expire_in:(Duration (Days 7))
           ~when_:Always)
      ?disable_datadog
      ?allow_failure
      ?retry:
        (match retry_jobs with
        | None -> None
        | Some max -> Some {max; when_ = []})
      ?timeout:
        (match global_timeout with
        | No_timeout -> None
        | Minutes m -> Some (Minutes (m + 10)))
      ~script:
        (before_script
        @ [
            ". ./scripts/version.sh";
            cmd_echo_variables;
            cmd_store_list_of_selected_tests;
            wrap_with_exit_code (wrap_with_timeout cmd_run_tests);
          ])

  (* Helper for other functions below, that is not exposed to users of this module.
     It is responsible for:
     - prefixing the name of the pipeline with the name of the component;
     - including the DataDog job.
     Returns the pipeline name. *)
  let register_pipeline ?interruptible_pipeline ~description ~jobs name rules =
    check_not_closed (sf "pipeline %s" (make_name name)) ;
    let job_datadog_pipeline_trace =
      match !job_datadog_pipeline_trace with
      | None ->
          (* [register_pipeline] is not supposed to be called before this module
               is fully initialized. *)
          assert false
      | Some a -> a
    in
    Tezos_ci.Pipeline.register
      ~description
      ~jobs:
        (convert_jobs
           ?interruptible_pipeline
           ~pipeline_name:(make_name name)
           (List.map
              (fun (trigger, job) -> (trigger, Condition.true_, job))
              ((Auto, job_datadog_pipeline_trace) :: jobs)))
      (make_name name)
      rules

  let register_scheduled_pipeline ~description name jobs =
    (* Scheduled pipelines are non-interruptible:
       we don't want them to be canceled just because
       a new commit was merged into master. *)
    register_pipeline
      name
      ~description
      ~interruptible_pipeline:false
      ~jobs
      Tezos_ci.Rules.(
        Gitlab_ci.If.(
          scheduled && var "TZ_SCHEDULE_KIND" == str (make_name name)))

  (* Use this function to get the release tag regular expression,
     as it makes sure that it is registered only once. *)
  let get_release_tag_rex component_name requested_tag_rex =
    let result =
      match requested_tag_rex with
      | None -> "/^" ^ String.lowercase_ascii component_name ^ "-v\\d+\\.\\d+$/"
      | Some tag_rex -> tag_rex
    in
    if not (String_set.mem result !release_tag_rexes) then
      release_tag_rexes := String_set.add result !release_tag_rexes ;
    result

  (* Wrap a function with this function to make sure
     the component is an actual component, not [Shared]. *)
  let component_must_not_be_shared name f =
    match Component.name with
    | None -> failwith (name ^ ": not implemented for the Shared component")
    | Some name -> f name

  (* Wrap a function with this function to make sure it is called only once. *)
  let only_once name f =
    let already_called = ref false in
    fun x ->
      if !already_called then
        error
          __POS__
          "component %s called %s twice"
          (match Component.name with None -> "Shared" | Some name -> name)
          name ;
      already_called := true ;
      f x

  let register_dedicated_release_pipeline ?tag_rex =
    only_once "register_dedicated_release_pipeline" @@ fun jobs ->
    component_must_not_be_shared "register_dedicated_release_pipeline"
    @@ fun component_name ->
    let release_tag_rex = get_release_tag_rex component_name tag_rex in
    register_pipeline
      "release"
      ~description:(sf "Release %s." component_name)
      ~jobs
      Tezos_ci.Rules.(
        Gitlab_ci.If.(
          on_tezos_namespace && push && has_tag_match release_tag_rex))

  let register_dedicated_test_release_pipeline ?tag_rex =
    only_once "register_dedicated_test_release_pipeline" @@ fun jobs ->
    component_must_not_be_shared "register_dedicated_release_pipeline"
    @@ fun component_name ->
    let release_tag_rex = get_release_tag_rex component_name tag_rex in
    register_pipeline
      "test_release"
      ~description:(sf "Release %s (test)." component_name)
      ~jobs
      Tezos_ci.Rules.(
        Gitlab_ci.If.(
          not_on_tezos_namespace && push && has_tag_match release_tag_rex))

  let register_dedicated_prerelease_pipeline ?tag_rex =
    only_once "register_dedicated_prerelease_pipeline" @@ fun jobs ->
    component_must_not_be_shared "register_dedicated_prerelease_pipeline"
    @@ fun component_name ->
    let release_tag_rex = get_release_tag_rex component_name tag_rex in
    register_pipeline
      "prerelease"
      ~description:(sf "Prerelease %s." component_name)
      ~jobs
      Tezos_ci.Rules.(
        Gitlab_ci.If.(
          on_tezos_namespace && push && has_tag_match release_tag_rex))

  let register_dedicated_test_prerelease_pipeline ?tag_rex =
    only_once "register_dedicated_test_prerelease_pipeline" @@ fun jobs ->
    component_must_not_be_shared "register_dedicated_test_prerelease_pipeline"
    @@ fun component_name ->
    let release_tag_rex = get_release_tag_rex component_name tag_rex in
    register_pipeline
      "test_prerelease"
      ~description:(sf "Prerelease %s (test)." component_name)
      ~jobs
      Tezos_ci.Rules.(
        Gitlab_ci.If.(
          not_on_tezos_namespace && push && has_tag_match release_tag_rex))
end

module Shared = Make (struct
  (* The empty name causes common jobs to not be prefixed by a component name. *)
  let name = ""

  let paths = []
end)

(* Initialize [job_trigger]. *)
let () =
  job_trigger :=
    Some
      (Shared.job
         "trigger"
         ~__POS__
         ~description:"Manual job that does nothing but guard other jobs."
         ~image:Tezos_ci.Images.datadog_ci
         ~stage:Start
         ~timeout:(Minutes 10)
         ~allow_failure:No
         ~only_if:Condition.true_
         ~script:
           [
             "echo 'Trigger pipeline!'";
             "CI_MERGE_REQUEST_IID=${CI_MERGE_REQUEST_IID:-none}";
             "DATADOG_SITE=datadoghq.eu datadog-ci tag --level pipeline --tags \
              pipeline_type:$PIPELINE_TYPE --tags \
              mr_number:$CI_MERGE_REQUEST_IID";
           ])

(* Initialize [job_pipeline_trace]. *)
let () =
  job_datadog_pipeline_trace :=
    Some
      (Shared.job
         "datadog_pipeline_trace"
         ~__POS__
         ~description:"Send the initial pipeline information to DataDog."
         ~allow_failure:Yes
         ~image:Tezos_ci.Images.datadog_ci
         ~stage:Start
         ~only_if:Condition.true_
         ~script:
           [
             "CI_MERGE_REQUEST_IID=${CI_MERGE_REQUEST_IID:-none}";
             "DATADOG_SITE=datadoghq.eu datadog-ci tag --level pipeline --tags \
              pipeline_type:$PIPELINE_TYPE --tags \
              mr_number:$CI_MERGE_REQUEST_IID";
           ])

(* Initialize [job_select_tezts]. *)
let () =
  (* This job needs the following executables from its [~image]:
     - Git (to run git diff)
     - ocamlyacc, ocamllex and ocamlc (to build manifest/manifest) *)
  job_select_tezts :=
    Some
      (Shared.job
         "select_tezts"
         ~__POS__
         ~description:"Run Manifezt to select the set of Tezt tests to run."
         ~image:Tezos_ci.Images.Base_images.alpine_prebuild
         ~stage:Build
         ~artifacts:
           (Gitlab_ci.Util.artifacts
              ~expire_in:(Duration (Days 3))
              ~when_:Always
              ["selected_tezts.tsl"])
         ~allow_failure:(With_exit_codes [17])
         ~script:
           [
             "./scripts/ci/take_ownership.sh";
             "eval $(opam env)";
             "scripts/ci/select_tezts.sh || exit $?";
           ])
