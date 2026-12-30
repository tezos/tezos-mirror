(*****************************************************************************)
(*                                                                           *)
(* Open Source License                                                       *)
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

type launch_mode = Socket | Local | Http

module Parameters = struct
  type persistent_state = {
    runner : Runner.t option;
    base_dir : string;
    uri : Uri.t;
    launch_mode : launch_mode option;
    keys : Account.key list;
    magic_byte : string option;
    check_highwatermark : bool;
    allow_list_known_keys : bool;
    allow_to_prove_possession : bool;
    require_authentication : bool;
    mutable pending_ready : unit option Lwt.u list;
  }

  type session_state = {mutable ready : bool}

  let base_default_name = "signer"

  let default_http_uri () =
    Uri.make ~scheme:"http" ~host:Constant.default_host ~port:(Port.fresh ()) ()

  let default_tcp_uri () =
    Uri.make ~scheme:"tcp" ~host:Constant.default_host ~port:(Port.fresh ()) ()

  let unix_socket_id = Atomic.make 0

  let default_unix_uri () =
    (* [Temp.file] returns the same path for the same base name, so the
       counter is needed to separate signers running in the same test.
       Keep the base name short: the resulting path must fit in the
       [sockaddr_un] limit of 108 bytes. *)
    let path =
      Temp.file (sf "%d.socket" (Atomic.fetch_and_add unix_socket_id 1))
    in
    Uri.make ~scheme:"unix" ~path ()

  let default_colors =
    Log.Color.
      [|BG.yellow ++ FG.blue; BG.yellow ++ FG.gray; BG.yellow ++ FG.blue|]
end

open Parameters
include Daemon.Make (Parameters)

let uri signer = signer.persistent_state.uri

let base_dir signer = signer.persistent_state.base_dir

let trigger_ready signer value =
  let pending = signer.persistent_state.pending_ready in
  signer.persistent_state.pending_ready <- [] ;
  List.iter (fun pending -> Lwt.wakeup_later pending value) pending

let set_ready signer =
  (match signer.status with
  | Not_running -> ()
  | Running status -> status.session_state.ready <- true) ;
  trigger_ready signer (Some ())

let handle_readiness signer (event : event) =
  if
    event.name = "signer_listening.v0"
    || event.name = "accepting_tcp_requests.v0"
    || event.name = "accepting_unix_requests.v0"
  then set_ready signer

let base_dir_arg client = ["--base-dir"; client.base_dir]

let spawn_command ?(env = String_map.empty) ?hooks signer command =
  let env =
    (* Set disclaimer to "Y" if unspecified, otherwise use given value *)
    String_map.update
      "TEZOS_CLIENT_UNSAFE_DISABLE_DISCLAIMER"
      (fun o -> Option.value ~default:"Y" o |> Option.some)
      env
  in
  Process.spawn ~name:signer.name ~color:signer.color ~env ?hooks signer.path
  @@ base_dir_arg signer.persistent_state
  @ command

let passfile = ref ""

let spawn_import_secret_key signer (key : Account.key) =
  let sk_uri =
    match key.secret_key with
    | Unencrypted sk -> "unencrypted:" ^ sk
    | Encrypted _ | Remote _ ->
        Test.fail "[spawn_import_secret_key] expected an unencrypted key"
  in
  spawn_command signer ["import"; "secret"; "key"; key.alias; sk_uri]

let import_secret_key signer (key : Account.key) =
  spawn_import_secret_key signer key |> Process.check

let add_authorized_key signer (key : Account.key) =
  spawn_command
    signer
    ["add"; "authorized"; "key"; key.public_key; "--name"; key.alias]
  |> Process.check

let id = Atomic.make 0

let fresh_alias () = sf "signer_%d" (Atomic.fetch_and_add id 1)

let spawn_gen_keys ?alias ?sig_alg signer =
  let alias = Option.value ~default:(fresh_alias ()) alias in
  let sig_args = match sig_alg with Some s -> ["--sig"; s] | None -> [] in
  spawn_command signer (["gen"; "keys"; alias] @ sig_args)

let gen_keys ?alias ?sig_alg signer =
  let alias = Option.value ~default:(fresh_alias ()) alias in
  let* () = spawn_gen_keys ~alias ?sig_alg signer |> Process.check in
  return alias

let spawn_show_address ~alias signer =
  spawn_command signer ["show"; "address"; alias; "--show-secret"]

let show_address ~alias signer =
  let* output =
    spawn_show_address ~alias signer |> Process.check_and_read_stdout
  in
  match output =~* rex "Hash: (\\S+)" with
  | Some pkh -> return pkh
  | None ->
      Test.fail "Could not extract public key hash from show address output"

let spawn_bls_prove_possession ?override_pk ~sk_uri signer =
  let args = ["create"; "bls"; "proof"; "for"; sk_uri] in
  let args =
    match override_pk with
    | None -> args
    | Some pk -> args @ ["--override-public-key"; pk]
  in
  spawn_command signer args

let bls_prove_possession ?override_pk ~sk_uri signer =
  let* output =
    spawn_bls_prove_possession ?override_pk ~sk_uri signer
    |> Process.check_and_read_stdout
  in
  return (String.trim output)

let create ?binary_source ?path ?name ?color ?event_pipe ?base_dir ?launch_mode
    ?uri ?runner ?(check_highwatermark = true) ?magic_byte
    ?(allow_list_known_keys = false) ?(allow_to_prove_possession = false)
    ?(require_authentication = false) ?(keys = [Constant.bootstrap1]) () =
  let path = Binary_source.resolve ?path ?binary_source Constant.octez_signer in
  let name = match name with None -> fresh_name () | Some name -> name in
  let base_dir =
    match base_dir with None -> Temp.dir name | Some dir -> dir
  in
  let uri =
    match uri with
    | Some uri -> uri
    | None -> (
        match launch_mode with
        | None | Some Http -> Parameters.default_http_uri ()
        | Some Socket -> Parameters.default_tcp_uri ()
        | Some Local -> Parameters.default_unix_uri ())
  in
  let signer =
    create
      ~path
      ?name:(Some name)
      ?color
      ?event_pipe
      ?runner
      {
        runner;
        base_dir;
        launch_mode;
        uri;
        keys;
        pending_ready = [];
        check_highwatermark;
        magic_byte;
        allow_list_known_keys;
        allow_to_prove_possession;
        require_authentication;
      }
  in
  on_event signer (handle_readiness signer) ;
  let* () = Lwt_list.iter_s (import_secret_key signer) keys in
  return signer

let run signer =
  (match signer.status with
  | Not_running -> ()
  | Running _ -> Test.fail "signer %s is already running" signer.name) ;
  let runner = signer.persistent_state.runner in
  let base_dir_arg = ["--base-dir"; signer.persistent_state.base_dir] in
  let require_authentication_args =
    if signer.persistent_state.require_authentication then
      ["--require-authentication"]
    else []
  in
  let host_args =
    match Uri.host signer.persistent_state.uri with
    | None -> []
    | Some address -> ["--address"; address]
  in
  let port_args =
    match Uri.port signer.persistent_state.uri with
    | None -> []
    | Some port -> ["--port"; Int.to_string port]
  in
  let launch_mode_args =
    match signer.persistent_state.launch_mode with
    | None | Some Http -> ["launch"; "http"; "signer"] @ host_args @ port_args
    | Some Socket -> ["launch"; "socket"; "signer"] @ host_args @ port_args
    | Some Local ->
        let socket_args =
          match Uri.path signer.persistent_state.uri with
          | "" -> []
          | path -> ["--socket"; path]
        in
        ["launch"; "local"; "signer"] @ socket_args
  in
  let check_highwatermark_args =
    if signer.persistent_state.check_highwatermark then
      ["--check-high-watermark"]
    else []
  in
  let magic_bytes_args =
    match signer.persistent_state.magic_byte with
    | None -> []
    | Some magic_byte -> ["--magic-bytes"; magic_byte]
  in
  let allow_list_known_keys_args =
    if signer.persistent_state.allow_list_known_keys then
      ["--allow-list-known-keys"]
    else []
  in
  let allow_to_prove_possession_args =
    if signer.persistent_state.allow_to_prove_possession then
      ["--allow-to-prove-possession"]
    else []
  in
  let arguments =
    base_dir_arg @ require_authentication_args @ launch_mode_args
    @ check_highwatermark_args @ magic_bytes_args @ allow_list_known_keys_args
    @ allow_to_prove_possession_args
  in
  let arguments =
    if !passfile = "" then arguments
    else ["--password-filename"; !passfile] @ arguments
  in
  let on_terminate _ =
    (* Cancel all [Ready] event listeners. *)
    trigger_ready signer None ;
    unit
  in
  run signer {ready = false} arguments ~on_terminate ?runner

let check_event ?where signer name promise =
  let* result = promise in
  match result with
  | None ->
      raise
        (Terminated_before_event {daemon = signer.name; event = name; where})
  | Some x -> return x

let wait_for_ready signer =
  match signer.status with
  | Running {session_state = {ready = true; _}; _} -> unit
  | Not_running | Running {session_state = {ready = false; _}; _} ->
      let promise, resolver = Lwt.task () in
      signer.persistent_state.pending_ready <-
        resolver :: signer.persistent_state.pending_ready ;
      check_event signer "Signer started." promise

let init ?binary_source ?path ?name ?color ?event_pipe ?base_dir ?launch_mode
    ?uri ?runner ?keys ?check_highwatermark ?magic_byte ?allow_list_known_keys
    ?allow_to_prove_possession ?require_authentication () =
  let* signer =
    create
      ?binary_source
      ?path
      ?name
      ?color
      ?event_pipe
      ?base_dir
      ?launch_mode
      ?uri
      ?runner
      ?keys
      ?check_highwatermark
      ?magic_byte
      ?allow_list_known_keys
      ?allow_to_prove_possession
      ?require_authentication
      ()
  in
  let* () = run signer in
  let* () = wait_for_ready signer in
  return signer

let restart signer =
  let* () = terminate signer in
  let* () = run signer in
  wait_for_ready signer
