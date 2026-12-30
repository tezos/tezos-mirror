(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2025-2026 Nomadic Labs <contact@nomadic-labs.com> *)
(*                                                                           *)
(*****************************************************************************)

(** Directories from which Tezt can take Octez executables other than the
    ones built in the repository, e.g. a released static bundle.

    Wrappers such as {!Node.create} or {!Client.create} take an optional
    [?binary_source]. When given, the executable is looked up by its file name
    (e.g. ["octez-node"]) in the source directory, and {!Uses.path} is
    {e not} called, unless the file found is the locally built executable
    (e.g. with [of_local_dir project_root]). A test that only runs released
    executables thus does not need the local build and should not declare it
    in its [~uses] (typically pass [~uses_node:false]); a test that also runs
    locally built executables declares them as usual.

    Executables are looked up by the file name of the corresponding
    {!Uses.t}. To run an executable that has another name in a release (e.g.
    a protocol-specific baker), declare a {!Uses.t} for it at toplevel, like
    the ones of {!Constant} (never inside a running test, since {!Uses.make}
    registers it globally), then resolve it explicitly and pass it as
    [~path]:
    {[
      let octez_baker_ptparis =
        Uses.make ~tag:"baker_ptparis" ~path:"./octez-baker-PtParisB" ()

      (* In the test: *)
      let path = Binary_source.path release octez_baker_ptparis in
      Agnostic_baker.create ~path node client
    ]}

    A toplevel [Uses.make] also adds an entry to the "meta: list runtime
    dependencies" regression test. Update that test's reference output when
    adding such an executable.

    Executables are resolved and checked on the machine running Tezt.
    With a remote [?runner], the same absolute path must exist on the remote
    host: sources are not deployed to runners and this module is not
    integrated with Tezt cloud agents.

    Released executables may not support every command-line option that the
    wrappers of the current version pass. *)

(** {2 Example}

    Running a released node next to the locally built one.

    {[
      let* release =
        Binary_source.from_url
          ~label:"v23.2"
          ~url:"https://example.com/octez-v23.2-linux-x86_64.tar.gz"
          ~checksum:"<sha256 of the archive>"
          ()
      in
      let* old_node =
        Node.init ~binary_source:release ~name:"old-node" [Connections 0]
      in
      (* Without [~binary_source], the locally built executable is used. *)
      let* new_node = Node.init ~name:"new-node" [Connections 0] in
      ...
    ]} *)

(** A directory containing executables. *)
type t

(** Human-readable name of the source, used in logs and error messages. *)
val label : t -> string

(** Absolute path of the directory that holds the executables. *)
val root : t -> string

(** Use the executables of an existing directory (another worktree, a locally
    unpacked bundle...). A relative [dir] is relative to {!Base.project_root}.

    [label] defaults to ["local"].

    Fails with {!Test.fail} if [dir] is not a directory. *)
val of_local_dir : ?label:string -> string -> t

(** Path of the executable of a source with the same file name as [uses].

    Calls {!Uses.path} only if this file is the locally built executable, i.e.
    has the same real path as the file with the same name in
    {!Base.project_root}, so that the use is recorded. This covers the
    executables of all wrappers taking [?binary_source], which are at the root
    of the build tree; uses with a nested path (e.g. {!Constant.yes_wallet})
    are not recorded.
    Fails with {!Test.fail} if the file does not exist, is a directory, or is
    not executable. *)
val path : t -> Uses.t -> string

(** Path to use for an executable in a wrapper:
    - [path] if given;
    - [path binary_source uses] if [binary_source] is given;
    - [Uses.path uses] otherwise.

    An explicit [path] takes precedence over [binary_source]. *)
val resolve : ?path:string -> ?binary_source:t -> Uses.t -> string

(** Hexadecimal SHA-256 digest of the contents of a file. *)
val sha256 : string -> string

(** Default directory under which {!from_url} unpacks archives:
    [$TEZT_BINARY_CACHE] if set, [$HOME/.cache/tezt-binaries] otherwise. *)
val cache_root : unit -> string

(** Download an archive of executables and unpack it into
    [<cache_dir>/<checksum>], unless this entry already exists.

    - [checksum] is the required SHA-256 hex digest of the archive. It is
      checked after download. On subsequent calls, the unpacked entry is
      trusted like the rest of the local file system and is not hashed again.
      Different URLs with the same checksum share an entry.
    - [url] is passed to [curl], so [file://] URLs are supported.
    - [label] defaults to the first 12 hex digits of [checksum].
    - [cache_dir] defaults to {!cache_root}[ ()].

    If the archive contains a single top-level directory, the entry is that
    directory. The entry is published atomically (by renaming a fully unpacked
    staging directory), so an interrupted run or concurrent calls on the same
    filesystem do not expose a partial entry. The test covers concurrent
    calls in one process; cross-process and cross-machine use is not tested.
    Staging directories are hidden
    ([.<checksum>.staging.*]); those whose directory and direct children
    have not been modified for a day were left by killed processes and are
    removed by the next call with the same [checksum]. This assumes that
    downloading or extracting an archive never stalls for a day.

    The archive is hashed synchronously, blocking other promises while it is
    read.

    Fails with {!Test.fail} if the download or the extraction fails, if the
    checksum does not match, or if an existing entry is not a directory.

    @raise Invalid_argument if [checksum] is malformed. *)
val from_url :
  ?label:string ->
  ?cache_dir:string ->
  checksum:string ->
  url:string ->
  unit ->
  t Lwt.t
