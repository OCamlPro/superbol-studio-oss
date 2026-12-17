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

(** Utilities to deal with sections/paragraphs of PROCEDURE DIVISIONs *)

open Unit_types
open Cobol_common.Srcloc.TYPES
open Cobol_common.Srcloc.INFIX

let rec find
    ?(enclosing_section: section option)
    (procedure_name: Cobol_ptree.procedure_name)
    (procedure: procedure)
  : procedure_block =
  match enclosing_section with
  | None ->
      Unit_resolver_map.find procedure_name procedure.procedure_blocks
  | Some { section_paragraphs; _ } ->
      try
        Paragraph (Unit_resolver_map.find procedure_name section_paragraphs.named)
      with Not_found -> find procedure_name procedure

let rec full_qn
    ?(enclosing_section: section option)
    (procedure_name: Cobol_ptree.procedure_name)
    (procedure: procedure)
  =
  match enclosing_section with
  | None ->
      (Unit_resolver_map.find_binding procedure_name
         procedure.procedure_blocks).full_qn
  | Some { section_paragraphs; _ } ->
      try
        (Unit_resolver_map.find_binding procedure_name section_paragraphs.named).full_qn
      with Not_found -> full_qn procedure_name procedure

let block_name: procedure_block -> Cobol_ptree.qualname with_loc option = function
  | Paragraph { payload = p; _ } -> p.paragraph_name
  | Section { payload = s; _ } -> Option.map (fun s -> Cobol_ptree.Name s &@<- s) s.section_name
