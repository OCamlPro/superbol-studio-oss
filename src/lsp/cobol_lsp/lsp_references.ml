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

open Cobol_common.Srcloc.INFIX
open Lsp_imports
open Lsp_lookup.TYPES

module TYPES = struct

  type resolution_error =
    | Unknown
    | Ambiguous of Cobol_ptree.qualname Cobol_common.Basics.NEL.t

  type resolved_data =
    {
      data_full_qn: Cobol_ptree.qualname;
      data_unit_path: Cobol_unit.Types.unit_path;
    }

end
include TYPES

(* --- Resolution of names --- *)

let resolve ~lookup qn =
  try Ok (lookup qn) with
  | Not_found ->
      Error Unknown
  | Cobol_unit.Resolver_map.Ambiguous (lazy matching_qualnames) ->
      Error (Ambiguous matching_qualnames)

let resolve_data_qn qn (cu: Cobol_unit.Types.cobol_unit) =
  resolve qn ~lookup:begin fun qn ->
    let binding, origin = Cobol_unit.Data.find_binding qn cu.unit_data in
    { data_full_qn = binding.full_qn;
      data_unit_path =
        Option.value origin ~default:(Cobol_unit.Program.unit_path cu) }
  end

let resolve_proc_qn ?enclosing_section qn (cu: Cobol_unit.Types.cobol_unit) =
  resolve qn ~lookup:begin fun qn ->
    Cobol_unit.Procedure.full_qn ?enclosing_section qn cu.unit_procedure
  end

(* Notifies the client of resolution errors. *)
let notify_resolution_error ~kind qn = function
  | Ok full_qn ->
      Some full_qn
  | Error Unknown ->
      Lsp_notify.unknown kind qn;
      None
  | Error Ambiguous matching_qualnames ->
      Lsp_notify.ambiguous kind qn ~matching_qualnames;
      None

let find_full_qn ~kind qn cu =
  Option.map (fun { data_full_qn; _ } -> data_full_qn) @@
  notify_resolution_error ~kind qn @@ resolve_data_qn qn cu

let find_proc_qn ~kind qn ?enclosing_section cu =
  notify_resolution_error ~kind qn @@ resolve_proc_qn ?enclosing_section qn cu

(* --- Definitions --- *)

let focus_on_name_in_defintions = true

let data_definition Lsp_position.{ location_of; location_of_srcloc }
    ?(allow_notifications = true)
    (qn: Cobol_ptree.qualname) (cu: Cobol_unit.Types.cobol_unit) =
  match Cobol_unit.Data.find qn cu.unit_data with
  | Data_field { def = { loc; _ }; _ }
  | Data_renaming { def = { loc; _ }; _ }
  | Data_condition { def = { loc; _ }; _ }
  | Table_index { table = { loc; _ }; _ }
    when not focus_on_name_in_defintions ->
      [location_of_srcloc loc]
  | Data_field { def; _ } ->
      Option.(to_list @@ map location_of ~&def.field_qualname)
  | Data_renaming { def; _ } ->
      [location_of ~&def.renaming_name]
  | Data_condition { def; _ } ->
      [location_of ~&def.condition_name_qualname]
  | Table_index { qualname; _ } ->
      [location_of qualname]
  | exception Not_found
  | exception Cobol_unit.Resolver_map.Ambiguous _
    when not allow_notifications ->
      []
  | exception Not_found ->
      (* Note: we keep that for ourselves for now as not all of the DATA DIV. is
         analyzed. *)
      (* Lsp_notify.unknown "data-name" qn; *)
      []
  | exception Cobol_unit.Resolver_map.Ambiguous (lazy matching_qualnames) ->
      Lsp_notify.ambiguous "data-name" qn ~matching_qualnames;
      []

let proc_definition
    Lsp_position.{ location_of; _ }
    ?(allow_notifications = true)
    ?(enclosing_section: Cobol_unit.Types.section option)
    (qn: Cobol_ptree.qualname) (cu: Cobol_unit.Types.cobol_unit) =
  match Cobol_unit.Procedure.find ?enclosing_section qn cu.unit_procedure with
  | Paragraph { payload = { paragraph_name = Some qn; _ }; _ }
    when focus_on_name_in_defintions ->
      [location_of qn]
  | Section { payload = { section_name = Some n; _ } ; _ }
    when focus_on_name_in_defintions ->
      [location_of n]
  | Paragraph p ->
      [location_of p]
  | Section p ->
      [location_of p]
  | exception Not_found
  | exception Cobol_unit.Resolver_map.Ambiguous _
    when not allow_notifications ->
      []
  | exception Not_found ->
      Lsp_notify.unknown "procedure-name" qn;
      []
  | exception Cobol_unit.Resolver_map.Ambiguous (lazy matching_qualnames) ->
      Lsp_notify.ambiguous "procedure-name" qn ~matching_qualnames;
      []

(* --- References --- *)


let ppenv_var_reference_locs (loc_translator: Lsp_position.translator)
    ~(doc: Lsp_document.t)
    (ppvar_def: Cobol_preproc.Env.var_definition) =
  List.filter_map begin fun (event: Cobol_preproc.Trace.log_entry) ->
    match ppvar_def, event with
    | Compilation_var compvar_def,
      (* | Variable_definition _ / filter out definition locs *)
      (Variable_substitution { loc; def; _ } |
       Variable_evaluation { loc; def = Some Compilation_var def; _ }) ->
        if def == compvar_def (* Note: assumes sharing btw map and log entries *)
        then Some (loc_translator.location_of_srcloc loc)
        else None
    | Preproc_var ppvar_def,
      Variable_evaluation { loc; def = Some Preproc_var def; _ } ->
        if def == ppvar_def   (* Note: assumes sharing btw map and log entries *)
        then Some (loc_translator.location_of_srcloc loc)
        else None
    | _ ->
        None
  end (Cobol_preproc.Trace.events doc.artifacts.pplog)

let data_references (cu_refs: Cobol_typeck.Outputs.references_in_unit) qn =
  try Cobol_unit.Qual.MAP.find qn cu_refs.data_refs with Not_found -> []

let proc_references (cu_refs: Cobol_typeck.Outputs.references_in_unit) qn =
  try Cobol_unit.Qual.MAP.find qn cu_refs.proc_refs with Not_found -> []

(** [locations ~doc loc_translator ?cu_path element references] gives the
    locations of all references to [element] (excluding its definition), using
    the [references] computed by the typechecker for [doc].  [cu_path] is the
    name of the compilation unit that encloses [element]. *)
let locations ~(doc: Lsp_document.t)
    (Lsp_position.{ location_of_srcloc; _ } as loc_translator)
    ?cu_path element (references: Cobol_typeck.Outputs.references_in_group) =
  let data_refs (cu_refs: Cobol_typeck.Outputs.references_in_unit) qn =
    List.rev_map location_of_srcloc
      (Cobol_unit.Qual.MAP.find qn cu_refs.data_refs)
  and proc_refs (cu_refs: Cobol_typeck.Outputs.references_in_unit) qn =
    List.rev_map location_of_srcloc
      (Cobol_unit.Qual.MAP.find qn cu_refs.proc_refs)
  in
  let[@local] with_cu_n_refs f =
    match cu_path with
    | None ->
        []
    | Some cu_path ->
        try f @@ CUMap.find_by_path cu_path references
        with Not_found -> []
  in
  match element with
  | Data_full_name qn
  | Data_item { full_qn = Some qn; _ } ->
      Lsp_debug.message "Lsp_references.find_references: \
                         Data_full_name...";
      with_cu_n_refs @@ fun (_cu, cu_refs) ->
      data_refs cu_refs qn
  | Data_item { full_qn = None; _ } ->
      Lsp_debug.message "Lsp_references.find_references: \
                         Data_item...";
      []
  | Data_name qn ->
      Lsp_debug.message "Lsp_references.find_references: \
                         Data_name...";
      with_cu_n_refs @@ fun (cu, cu_refs) ->
      Option.fold ~none:[] ~some:(data_refs cu_refs) @@
      find_full_qn qn ~&cu ~kind:"data-name"
  | Proc_name { qn; enclosing_section } ->
      Lsp_debug.message "Lsp_references.find_references: \
                         Proc_name...";
      with_cu_n_refs @@ fun (cu, cu_refs) ->
      Option.fold ~none:[] ~some:(proc_refs cu_refs) @@
      find_proc_qn qn ?enclosing_section ~&cu ~kind:"procedure-name"
  | Preproc_or_compilation_variable_ref { def; _ } ->
      ppenv_var_reference_locs ~doc loc_translator def
