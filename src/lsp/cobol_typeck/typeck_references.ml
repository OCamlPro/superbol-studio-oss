(**************************************************************************)
(*                                                                        *)
(*                        SuperBOL OSS Studio                             *)
(*                                                                        *)
(*  Copyright (c) 2022-2026 OCamlPro SAS                                  *)
(*                                                                        *)
(* All rights reserved.                                                   *)
(* This source code is licensed under the GNU Affero General Public       *)
(* License version 3 found in the LICENSE.md file in the root directory   *)
(* of this source tree.                                                   *)
(*                                                                        *)
(**************************************************************************)

open Typeck_outputs                                     (* for references_acc *)
open Typeck_procedure_diagnostics
open Cobol_procedure.Types
open Cobol_common.Srcloc.TYPES
open Cobol_common.Srcloc.INFIX

module Resolver_map = Cobol_unit.Resolver_map

let empty_accumulator =
  {
    current_section = None;
    refs = Typeck_outputs.no_refs;
    inherited_refs = Cobol_unit.Collections.PATH_MAP.empty;
    diags = Typeck_diagnostics.none;
  }

let error acc err =
  { acc with diags = Proc_error err :: acc.diags }

let baseloc_of_qualname: Cobol_ptree.qualname -> srcloc = function
  | Name name
  | Qual (name, _) -> ~@name

(** [origin] is the path of the containing program that declares the item, if
    the latter is inherited. *)
let register_data_qualref ~loc ~origin full_qn acc =
  match origin with
  | None ->
      { acc with
        refs = Typeck_outputs.register_data_qualref ~loc full_qn acc.refs }
  | Some from ->
      { acc with
        inherited_refs =
          Typeck_outputs.register_inherited_data_qualref ~from ~loc full_qn
            acc.inherited_refs }

(** Registers the references to the qualifiers of [qn], e.g, [A] in [B IN A]
    (see {!Typeck_outputs.references_in_unit}).  Qualifiers are looked up in
    [resolved], the fully qualified name of the item that [qn] references and
    its origin, if known; otherwise, they are resolved on their own, and silently ignored if
    this resolution fails: only [qn] needs to be unambiguous. *)
let rec register_qualifiers ~data_definitions ?resolved
    (qn: Cobol_ptree.qualname) acc =
  match qn with
  | Name _ ->
      acc
  | Qual (_, qn') ->
      let resolve_alone () =
        try
          let bnd, origin = Cobol_unit.Data.find_binding qn' data_definitions in
          Some (bnd.full_qn, origin)
        with Not_found | Resolver_map.Ambiguous _ -> None
      in
      let resolved =
        match resolved with
        | None -> resolve_alone ()
        | Some (full_qn, origin) ->
            match Cobol_unit.Qual.qual_of full_qn with
            | None -> resolve_alone ()
            | Some full_qn ->
                Option.map (fun full_qn -> full_qn, origin) @@
                Cobol_unit.Qual.suffix_named qn' full_qn
      in
      Option.fold resolved ~none:acc ~some:(fun (full_qn, origin) ->
          register_data_qualref full_qn acc ~origin
            ~loc:(baseloc_of_qualname qn'))
      |> register_qualifiers ~data_definitions ?resolved qn'

(** Emits a warning diagnostic on undefined data-name unless
    [assume_partial_data_definitions] is explictly set to [true].
    The reference is registered at the location of the base name of [qn], along
    with references to its qualifiers. *)
let resolve_data_qualname ~data_definitions
    ?(assume_partial_data_definitions = false)
    qn acc =
  let resolved, acc, full_qn_n_origin =
    match Cobol_unit.Data.find_binding ~&qn data_definitions with
    | bnd, origin ->
        let loc = baseloc_of_qualname ~&qn in
        Ok bnd.value,
        register_data_qualref ~loc ~origin bnd.full_qn acc,
        Some (bnd.full_qn, origin)
    | exception Not_found ->
        Error (),
        (if assume_partial_data_definitions
         then acc                              (* skip "undefined" diagnostic *)
         else error acc @@ Undefined_data_name qn),
        None
    | exception Resolver_map.Ambiguous (lazy matching_qualnames) ->
        Error (),
        error acc @@ Ambiguous_data_name { given_qualname = qn;
                                           matching_qualnames },
        None
  in
  { resolved_name = qn; resolved },
  register_qualifiers ~data_definitions ?resolved:full_qn_n_origin ~&qn acc

let resolve_record_name ~data_definitions ?(assume_partial_data_definitions = false)
    name acc =
  let res, acc =
    resolve_data_qualname (Cobol_ptree.Name name &@<- name) acc
      ~data_definitions ~assume_partial_data_definitions
  in
  let resolved, acc = match res.resolved with
    | Error () -> Error (), acc
    | Ok (Data_field { record; def; _ } as data_def) ->
        begin match ~&(record.record_item) with
          | Field root_field when ~&def == root_field -> Ok record, acc
          | Table root_table when ~&def == ~&(root_table.table_field) -> Ok record, acc
          | _ -> Error (), error acc @@ Not_a_toplevel_record { name; data_def }
        end
    | Ok data_def -> Error (), error acc @@ Not_a_toplevel_record { name; data_def }
  in
  { resolved; resolved_name = name },
  acc

let register_data_qualname ~data_definitions qn' acc =
  snd @@
  resolve_data_qualname ~data_definitions qn' acc
    ~assume_partial_data_definitions:true (* ignore missing defs until we
                                             process all the DATA DIVISION. *)

let register_name ~data_definitions name acc =
  register_data_qualname (Cobol_ptree.Name name &@<- name) acc
    ~data_definitions
