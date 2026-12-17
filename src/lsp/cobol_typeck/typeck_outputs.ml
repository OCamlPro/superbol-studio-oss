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

open Cobol_common.Srcloc.TYPES
open Cobol_common.Srcloc.INFIX
module LIST = Cobol_common.Basics.LIST

(** Contains the locations of syntactic occurences for each qualified name *)
type qualrefmap = srcloc list Cobol_unit.Qual.MAP.t
type references_in_unit =
  {
    data_refs: qualrefmap;
    proc_refs: qualrefmap;
    (* TODO: const_refs, prog_refs?, others... *)
    (* TODO atm data_refs and proc_refs contains BOTH direct references and indirect references
       e.g.: DISPLAY B IN A result in
       - a direct reference to B
       - a indirect reference to A
         In the future we may need/want to split those 2 kind of references
    *)
  }
type references_in_group = references_in_unit Cobol_unit.Collections.MAP.t

type artifacts =
  {
    references: references_in_group;
  }

type outputs =
  {
    ptree: Cobol_ptree.compilation_group;
    (** Parse tree (AST without typing information) copied in the typechecker output
        to ease its direct use by further passes in the analysis pipeline and queries
        in the LSP server. *)

    group: Cobol_unit.Types.group; (** The typed AST view as an unordered set of cobol_unit *)
    artifacts: artifacts; (** Other typing artifacts *)
  }
type t = outputs

(* An accumulator used to collect references in procedures *)
type references_acc =
  {
    current_section: Cobol_unit.Types.section option;
    refs: references_in_unit;
    inherited_refs: qualrefmap Cobol_unit.Collections.PATH_MAP.t;
    (** references to global items, by program that declares them *)
    diags: Typeck_diagnostics.t;
  }

(* --- *)

let no_refs =
  {
    data_refs = Cobol_unit.Qual.MAP.empty;
    proc_refs = Cobol_unit.Qual.MAP.empty;
  }

let no_artifacts: artifacts =
  {
    references = Cobol_unit.Collections.MAP.empty;
  }

let none: t =
  {
    ptree = Cobol_ptree.{ control_division = None;
                          compilation_units = [] };
    group = Cobol_unit.Group.empty;
    artifacts = no_artifacts;
  }

let merge_qualrefmaps: qualrefmap -> qualrefmap -> qualrefmap =
  Cobol_unit.Qual.MAP.union (fun _ a b -> Some (LIST.append ~loc:__LOC__ b a))   (* keep reversed order *)

let register_qualref qn ~loc refs =
  Cobol_unit.Qual.MAP.update qn
    (function None -> Some [loc] | Some l -> Some (loc :: l)) refs

let register_data_qualref qn ~loc refs =
  { refs with data_refs = register_qualref qn ~loc refs.data_refs }

let register_inherited_data_qualref qn ~from ~loc refs =
  Cobol_unit.Collections.PATH_MAP.update from begin fun prev ->
    Option.value prev ~default:Cobol_unit.Qual.MAP.empty |>
    register_qualref qn ~loc |>
    Option.some
  end refs

(** Assigns references to global items to the units that declare them. *)
let assign_inherited_refs inherited_refs references =
  Cobol_unit.Collections.PATH_MAP.fold begin fun path refs acc ->
    let unit, unit_refs = Cobol_unit.Collections.MAP.find_by_path path acc in
    let data_refs = merge_qualrefmaps unit_refs.data_refs refs in
    Cobol_unit.Collections.MAP.add unit { unit_refs with data_refs } acc
  end inherited_refs references

let register_proc_qualref qn ~loc refs =
  { refs with proc_refs = register_qualref qn ~loc refs.proc_refs }

let register_procedure_ref ~loc block refs =
  match Cobol_unit.Procedure.block_name block with
  | None -> refs
  | Some qn -> register_proc_qualref ~&qn ~loc refs
