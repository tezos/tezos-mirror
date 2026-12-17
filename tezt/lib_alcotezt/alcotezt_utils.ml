(*****************************************************************************)
(*                                                                           *)
(* Open Source License                                                       *)
(* Copyright (c) 2023 Nomadic Labs <contact@nomadic-labs.com>                *)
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

open Tezt_core.Base

(* Do not modify: it is automatically updated with [scripts/snapshot_alpha.sh]. *)
let is_proto_test file =
  match file =~* rex "^src/proto_(\\w+)/" with
  | None -> []
  | Some "alpha" -> ["alpha"]
  | Some "022_PsRiotum" -> ["r022"]
  | Some "023_PtSeouLo" -> ["s023"] (* frozen protocol, kept for test_helpers *)
  | Some "024_PtTALLiN" -> ["t024"] (* frozen protocol, kept for test_helpers *)
  | Some "025_PsUshuai" -> ["u025"] (* frozen protocol, kept for test_helpers *)
  | Some "026_PtUSHuai" -> ["u026"]
  | Some "027_PsVienna" -> ["v027"]
  | Some _ -> assert false
