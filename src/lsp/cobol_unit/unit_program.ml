(**************************************************************************)
(*                                                                        *)
(*                        SuperBOL OSS Studio                             *)
(*                                                                        *)
(*  Copyright (c) 2022-2023 OCamlPro SAS                                  *)
(*                                                                        *)
(* All rights reserved.                                                   *)
(* This source code is licensed under the GNU Affero General Public       *)
(* License version 3 found in the LICENSE.md file in the root directory   *)
(* of this source tree.                                                   *)
(*                                                                        *)
(**************************************************************************)

(** Utilities to deal with COBOL compilation units *)

open Unit_types
open Cobol_common.Srcloc.INFIX

module NEL = Cobol_common.Basics.NEL

let unit_path u : unit_path =
  List.fold_right (fun p path -> NEL.(~&p :: path))
    u.unit_parent_names (NEL.One ~&(u.unit_name))

(** [sub_unit_path parent name] is the path of a unit named [name] that is
    contained in the unit at path [parent], or that is not contained in any
    unit if [parent] is [None]. *)
let sub_unit_path (parent: unit_path option) name : unit_path =
  match parent with
  | None -> NEL.One name
  | Some path -> NEL.append path (NEL.One name)

let is_nested u =
  u.unit_parent_names <> []

let pp_unit_path: unit_path Pretty.printer =
  Fmt.(using NEL.to_list (list ~sep:(any "/") string))
