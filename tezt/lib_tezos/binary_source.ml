(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2025-2026 Nomadic Labs <contact@nomadic-labs.com> *)
(*                                                                           *)
(*****************************************************************************)

open Tezt_wrapper
open Base

type t = {root : string; label : string}

let label t = t.label

let root t = t.root

let of_local_dir ?(label = "local") dir =
  let dir =
    if Filename.is_relative dir then Filename.concat project_root dir else dir
  in
  if not (Sys.file_exists dir && Sys.is_directory dir) then
    Test.fail "Binary source directory '%s' is not a directory" dir ;
  {root = Unix.realpath dir; label}

let realpath_opt path =
  try Some (Unix.realpath path) with Unix.Unix_error _ -> None

let path t uses =
  let name = Uses.basename uses in
  let path = Filename.concat t.root name in
  (match Unix.access path [X_OK] with
  | () when Sys.is_directory path ->
      Test.fail
        "Executable '%s' of binary source '%s' is a directory: %s"
        name
        t.label
        path
  | () -> ()
  | exception Unix.Unix_error (error, _, _) ->
      Test.fail
        "Executable '%s' of binary source '%s' is not usable (%s): %s"
        name
        t.label
        path
        (Unix.error_message error)) ;
  (* A source can point at the build tree, e.g. [of_local_dir project_root].
     The test then does depend on the locally built executable: record the
     use, so that [~uses] and test selection stay accurate. *)
  if realpath_opt path = realpath_opt (Filename.concat project_root name) then
    ignore (Uses.path uses : string) ;
  path

let resolve ?path:explicit_path ?binary_source uses =
  match (explicit_path, binary_source) with
  | Some explicit_path, _ -> explicit_path
  | None, Some source -> path source uses
  | None, None -> Uses.path uses

let cache_root () =
  match Sys.getenv_opt "TEZT_BINARY_CACHE" with
  | Some dir -> dir
  | None ->
      let home =
        match Sys.getenv_opt "HOME" with
        | Some home -> home
        | None ->
            Test.fail "Binary_source: neither TEZT_BINARY_CACHE nor HOME set"
      in
      Filename.concat (Filename.concat home ".cache") "tezt-binaries"

let rec mkdir_p dir =
  if not (Sys.file_exists dir) then (
    mkdir_p (Filename.dirname dir) ;
    (* Another process may create [dir] concurrently. *)
    try Unix.mkdir dir 0o755 with Unix.Unix_error (EEXIST, _, _) -> ())

let sha256 file =
  let module SHA256 = Tezos_crypto.Hacl.Hash.SHA256 in
  let state = SHA256.init () in
  let chunk = Bytes.create 1_048_576 in
  In_channel.with_open_bin file (fun channel ->
      let rec loop () =
        match In_channel.input channel chunk 0 (Bytes.length chunk) with
        | 0 -> ()
        | length ->
            SHA256.update state (Bytes.sub chunk 0 length) ;
            loop ()
      in
      loop ()) ;
  Hex.show (Hex.of_bytes (SHA256.finish state))

let is_sha256 digest =
  String.length digest = 64
  && String.for_all
       (function '0' .. '9' | 'a' .. 'f' -> true | _ -> false)
       digest

let check_entry entry =
  (* Do not follow a link to a directory outside the cache. *)
  if
    not
      (try (Unix.lstat entry).st_kind = Unix.S_DIR
       with Unix.Unix_error _ -> false)
  then Test.fail "Binary source cache entry '%s' is not a directory" entry

(* The single top-level directory of an extracted archive, if any. *)
let content_root extracted =
  match Sys.readdir extracted with
  | [|single|]
    when (Unix.lstat (Filename.concat extracted single)).st_kind = Unix.S_DIR ->
      Filename.concat extracted single
  | _ -> extracted

(* Staging directories are named [.<checksum>.staging.<random>]. *)
let staging_prefix checksum = sf ".%s.staging." checksum

let is_staging_name ~checksum name =
  let prefix = staging_prefix checksum in
  String.starts_with ~prefix name
  && String.length name = String.length prefix + 16
  && String.for_all
       (function '0' .. '9' | 'a' .. 'f' -> true | _ -> false)
       (String.sub name (String.length prefix) 16)

(* Downloads and extractions keep modifying their staging directory, so one
   that has not been modified for this long (in seconds) was left behind by a
   killed process, whatever the machine or PID namespace of this process. *)
let stale_staging_age = 86_400.

(* Create a staging directory with a fresh name, so that it cannot be shared
   with another process, even in another PID namespace. *)
let rec make_staging ~cache_dir ~checksum ?(attempts = 10) random =
  let name =
    sf
      "%s%016Lx"
      (staging_prefix checksum)
      (Random.State.int64 random Int64.max_int)
  in
  let dir = Filename.concat cache_dir name in
  match Unix.mkdir dir 0o755 with
  | () -> dir
  | exception Unix.Unix_error (EEXIST, _, _) when attempts > 1 ->
      make_staging ~cache_dir ~checksum ~attempts:(attempts - 1) random
  | exception Unix.Unix_error (error, _, _) ->
      Test.fail
        "Cannot create a staging directory in %s: %s"
        cache_dir
        (Unix.error_message error)

(* Latest modification time of [dir] and of its direct children. *)
let last_modification dir =
  Array.fold_left
    (fun latest name ->
      Float.max latest (Unix.lstat (Filename.concat dir name)).st_mtime)
    (Unix.lstat dir).st_mtime
    (Sys.readdir dir)

let is_stale ~now dir =
  match last_modification dir with
  | latest -> now -. latest > stale_staging_age
  | exception (Unix.Unix_error _ | Sys_error _) ->
      (* Removed concurrently: nothing to do. *)
      false

let cleanup_staging dir =
  let* () =
    Lwt.catch
      (fun () -> Process.run "chmod" ["-R"; "u+rwX"; dir])
      (function
        | (Out_of_memory | Stack_overflow) as exn -> Lwt.fail exn
        | _ -> Lwt.return_unit)
  in
  Lwt.catch
    (fun () -> Process.run "rm" ["-rf"; dir])
    (function
      | (Out_of_memory | Stack_overflow) as exn -> Lwt.fail exn
      | exn ->
          Log.warn
            "Could not remove binary source staging directory %s: %s"
            dir
            (Printexc.to_string exn) ;
          Lwt.return_unit)

let remove_stale_staging ~cache_dir ~checksum =
  let now = Unix.gettimeofday () in
  Sys.readdir cache_dir |> Array.to_list
  |> List.filter (fun name ->
         is_staging_name ~checksum name
         && is_stale ~now (Filename.concat cache_dir name))
  |> Lwt_list.iter_s (fun name ->
         let dir = Filename.concat cache_dir name in
         cleanup_staging dir)

(* Download [url] into [archive] and verify its checksum. *)
let fetch ~label ~checksum ~url archive =
  Log.info "Downloading binary source '%s' from %s" label url ;
  let* () =
    Process.run
      "curl"
      [
        "--fail";
        "--silent";
        "--show-error";
        "--location";
        "--output";
        archive;
        "--url";
        url;
      ]
  in
  let digest = sha256 archive in
  if not (String.equal checksum digest) then
    Test.fail
      "Checksum mismatch for binary source '%s' downloaded from %s: expected \
       %s, got %s"
      label
      url
      checksum
      digest ;
  unit

(* Unpack [archive] into [extracted] and publish the result as [entry]. *)
let unpack ~archive ~extracted entry =
  Unix.mkdir extracted 0o755 ;
  let* () = Process.run "tar" ["-xf"; archive; "-C"; extracted] in
  let* () = Process.run "chmod" ["-R"; "u+rwX"; extracted] in
  let content = content_root extracted in
  (match Unix.rename content entry with
  | () -> ()
  | exception Unix.Unix_error ((EEXIST | ENOTEMPTY), _, _) ->
      (* Another process published the entry first. *)
      ()
  | exception Unix.Unix_error (error, _, _) ->
      Test.fail
        "Cannot publish binary source cache entry %s: %s"
        entry
        (Unix.error_message error)) ;
  unit

(* Download and unpack into a staging directory next to [entry], then rename
   the unpacked tree to [entry]. [rename] is atomic on a single file system:
   other processes see either no entry or a complete one. *)
let download ~label ~checksum ~url ~cache_dir entry =
  let staging =
    make_staging ~cache_dir ~checksum (Random.State.make_self_init ())
  in
  Lwt.finalize
    (fun () ->
      let archive = Filename.concat staging "archive" in
      let* () = fetch ~label ~checksum ~url archive in
      unpack ~archive ~extracted:(Filename.concat staging "extracted") entry)
    (fun () -> cleanup_staging staging)

let from_url ?label ?cache_dir ~checksum ~url () =
  let checksum = String.lowercase_ascii checksum in
  if not (is_sha256 checksum) then
    invalid_arg
      (sf "Binary_source.from_url: invalid SHA-256 checksum %S" checksum) ;
  let label = Option.value label ~default:(String.sub checksum 0 12) in
  let cache_dir = Option.value cache_dir ~default:(cache_root ()) in
  mkdir_p cache_dir ;
  let cache_dir = Unix.realpath cache_dir in
  let* () = remove_stale_staging ~cache_dir ~checksum in
  let entry = Filename.concat cache_dir checksum in
  let* () =
    (* [lstat], unlike [Sys.file_exists], does not follow symbolic links: a
       dangling link is an existing entry, rejected by [check_entry]. *)
    match Unix.lstat entry with
    | _ -> unit
    | exception Unix.Unix_error (ENOENT, _, _) ->
        download ~label ~checksum ~url ~cache_dir entry
  in
  check_entry entry ;
  return {root = Unix.realpath entry; label}
