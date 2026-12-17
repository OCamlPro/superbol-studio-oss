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

open Cobol_unit.Types
open Cobol_common.Srcloc.TYPES
open Cobol_common.Srcloc.INFIX

module Visitor = Cobol_common.Visitor
module CUs = Cobol_unit.Collections.SET
module CUMap = Cobol_unit.Collections.MAP

type acc =
  {
    parent_names: string with_loc list;                   (* outermost first *)
    parent_env: unit_env option;
    inherited: inherited_data list;                      (* innermost first *)
    cus: CUs.t;                                                    (* = group *)
    artifacts: Typeck_outputs.artifacts;
    diags: Typeck_diagnostics.diagnostics;
  }

let init =
  {
    parent_names = [];
    parent_env = None;
    inherited = [];
    cus = CUs.empty;
    artifacts = Typeck_outputs.no_artifacts;
    diags = Typeck_diagnostics.none;
  }

let result ptree acc =
  Typeck_results.with_diags
    Typeck_outputs.{
      ptree;
      group = acc.cus;
      artifacts = acc.artifacts;
    }
    acc.diags

let program_mode: Cobol_ptree.compilation_unit -> _ = function
  | Program { program_level = ProgramDefinition { mode; _ }; _ } -> mode
  | _ -> None

let build_units ~(options: Typeck_config.options) = object
  inherit [acc] Cobol_ptree.Visitor.folder

  method! fold_compilation_unit' cu 
      ({ parent_names; parent_env; inherited; _ } as acc) =

    let unit_env, unit_env_diags
      = Typeck_env.of_compilation_unit ~options ?parent_env cu in

    let unit_data, unit_data_diags
      = Typeck_data_items.of_compilation_unit ~options ~inherited unit_env cu in

    let unit_procedure, unit_procedure_diags
      = Typeck_procedure.of_compilation_unit cu
        ~data_definitions:unit_data.definitions
    in

    let unit =
      {
        unit_name = Typeck_name.of_compilation_unit ~&cu;
        unit_parent_names = parent_names;
        unit_program_mode = program_mode ~&cu;
        unit_env;
        unit_data = unit_data.definitions;
        unit_procedure = unit_procedure.procedure;
      } &@<- cu
    in

    let references =
      CUMap.add unit { unit_procedure.references with
                       data_refs = Typeck_outputs.merge_qualrefmaps
                           unit_data.references
                           unit_procedure.references.data_refs }
        acc.artifacts.references |>
      Typeck_outputs.assign_inherited_refs unit_procedure.inherited_references
    in

    let acc =
      {
        parent_names = parent_names @ [~&unit.unit_name];
        parent_env = Some unit_env;
        inherited = { inherited_from = Cobol_unit.Program.unit_path ~&unit;
                      inherited_items = unit_data.globals } :: inherited;
        cus = CUs.add unit acc.cus;
        artifacts = { references };
        diags =
          Typeck_diagnostics.(union acc.diags @@
                              union unit_env_diags @@
                              union unit_data_diags @@ unit_procedure_diags);
      }
    in

    (* Proceed with nested progs, if any, and then restore what
       relates to parents: *)
    Visitor.do_children_and_then acc
      (fun acc -> { acc with parent_names; parent_env; inherited })

  (* skip some divisions/sections/paragraphs *)
  method! fold_informational_paragraphs _ = Visitor.skip
  method! fold_options_paragraph' _ = Visitor.skip
  method! fold_environment_division' _ = Visitor.skip
  method! fold_data_division' _ = Visitor.skip
  method! fold_procedure_division' _ = Visitor.skip
end


(** This function builds the internal representation of full compilation
    groups. *)
let of_compilation_group
  : options:Typeck_config.options ->
    Cobol_ptree.compilation_group ->
    Typeck_outputs.t Typeck_results.with_diags =
  fun ~options compilation_group_ptree ->
  Cobol_ptree.Visitor.fold_compilation_group
    (build_units ~options) compilation_group_ptree init |>
  result compilation_group_ptree
