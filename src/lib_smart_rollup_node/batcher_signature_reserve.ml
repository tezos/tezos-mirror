(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Trilitech <contact@trili.tech>               *)
(*                                                                           *)
(*****************************************************************************)

type t = {
  mutable extra : int;
  mutable sequence : int;
      (** Incremented when a read starts and when the protocol changes: a
          read only applies its result if it is still the latest. *)
  mutable in_flight : bool;
  mutable needs_refresh : bool;
  mutable new_head : bool;
      (** A head came since the last read started: the keys of the
          operators may have changed. *)
}

let create ~max =
  {
    extra = max;
    sequence = 0;
    in_flight = false;
    needs_refresh = true;
    new_head = false;
  }

let extra t = t.extra

let needs_refresh t = t.needs_refresh

let reset t ~max =
  t.extra <- max ;
  t.sequence <- t.sequence + 1 ;
  t.needs_refresh <- true

let new_head t = t.new_head <- true

let start t =
  if (not t.in_flight) && (t.needs_refresh || t.new_head) then (
    t.new_head <- false ;
    t.in_flight <- true ;
    t.sequence <- t.sequence + 1 ;
    Some t.sequence)
  else None

let finish t token result =
  (* A single read is in flight at a time: [token] is that read. *)
  t.in_flight <- false ;
  if token = t.sequence then
    match result with
    | Ok extra ->
        t.extra <- extra ;
        t.needs_refresh <- false
    | Error () -> t.needs_refresh <- true

(* The callbacks only report (events): their non-fatal exceptions are
   ignored, so that they cannot reach [Lwt.async_exception_hook]. *)
let report f x =
  Lwt.catch
    (fun () -> f x)
    (function
      | (Out_of_memory | Stack_overflow) as exn -> Lwt.reraise exn
      | _ -> Lwt.return_unit)

let refresh t ~timeout ~read ~on_success ~on_failure =
  match start t with
  | None -> ()
  | Some token ->
      Lwt.dont_wait
        (fun () ->
          let open Lwt_syntax in
          let* result =
            Lwt.pick
              [
                Lwt.catch read (function
                  | (Out_of_memory | Stack_overflow) as exn -> Lwt.reraise exn
                  | exn -> return (error_with_exn exn));
                (let+ () = Lwt_unix.sleep timeout in
                 error_with "no answer after %.0f seconds" timeout);
              ]
          in
          (* A read made stale by a protocol change is dropped, and not
             reported. *)
          let current = token = t.sequence in
          match result with
          | Ok extra ->
              finish t token (Ok extra) ;
              if current then report on_success extra else return_unit
          | Error error ->
              finish t token (Error ()) ;
              if current then report on_failure error else return_unit)
        (* Only fatal exceptions reach here: by default, the hook exits. *)
        (fun exn -> !Lwt.async_exception_hook exn)
