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

(** References to elements of documents. *)

module TYPES: sig

  type resolution_error =
    | Unknown
    | Ambiguous of Cobol_ptree.qualname Cobol_common.Basics.NEL.t
    (** with the qualified names that match *)

  (** Data item (or condition-name, renaming, table index) that a name
      designates, with the path of the program that declares it: [cu], or a
      program that contains [cu] for GLOBAL items.  References to the item are
      recorded in the unit at that path. *)
  type resolved_data =
    {
      data_full_qn: Cobol_ptree.qualname;
      data_unit_path: Cobol_unit.Types.unit_path;
    }

end
include module type of TYPES
  with type resolution_error = TYPES.resolution_error
   and type resolved_data = TYPES.resolved_data

(** {1 Resolution of names} *)

(** [resolve_data_qn qn cu] gives the data item that [qn] designates in [cu],
    among those of [cu] and the GLOBAL items of the programs that contain it. *)
val resolve_data_qn
  : Cobol_ptree.qualname
  -> Cobol_unit.Types.cobol_unit
  -> (resolved_data, resolution_error) result

(** [resolve_proc_qn ?enclosing_section qn cu] gives the fully qualified name of
    the paragraph or section of [cu] that [qn] designates, from
    [enclosing_section] if given. *)
val resolve_proc_qn
  : ?enclosing_section: Cobol_unit.Types.section
  -> Cobol_ptree.qualname
  -> Cobol_unit.Types.cobol_unit
  -> (Cobol_ptree.qualname, resolution_error) result

(** {1 Definitions} *)

(** [data_definition loc_translator ?allow_notifications qn cu] gives the
    location of the name in the definition of the data item [qn] of [cu], or of
    a GLOBAL item of a program that contains [cu].
    Ambiguous names are reported to the client, unless [allow_notifications] is
    [false] (it is [true] by default). *)
val data_definition
  : Lsp_position.translator
  -> ?allow_notifications: bool
  -> Cobol_ptree.qualname
  -> Cobol_unit.Types.cobol_unit
  -> Lsp.Types.Location.t list

(** [proc_definition loc_translator ?allow_notifications ?enclosing_section qn
    cu] gives the location of the name of the paragraph or section [qn] of
    [cu].  Unknown and ambiguous names are reported to the client, unless
    [allow_notifications] is [false] (it is [true] by default). *)
val proc_definition
  : Lsp_position.translator
  -> ?allow_notifications: bool
  -> ?enclosing_section: Cobol_unit.Types.section
  -> Cobol_ptree.qualname
  -> Cobol_unit.Types.cobol_unit
  -> Lsp.Types.Location.t list

(** {1 References} *)

(** [data_references refs full_qn] gives the locations of the references to the
    data item named [full_qn] (fully qualified) in [refs], including its uses
    as a qualifier.  Locations may be in copybooks. *)
val data_references
  : Cobol_typeck.Outputs.references_in_unit
  -> Cobol_ptree.qualname
  -> Cobol_common.Srcloc.srcloc list

(** [proc_references refs full_qn] is the same as {!data_references}, for the
    paragraph or section named [full_qn]. *)
val proc_references
  : Cobol_typeck.Outputs.references_in_unit
  -> Cobol_ptree.qualname
  -> Cobol_common.Srcloc.srcloc list

(** [locations ~doc loc_translator ?cu_path element references] gives the
    locations of all references to [element] (excluding its definition), using
    the [references] computed by the typechecker for [doc].  [cu_path] is the
    name of the compilation unit that encloses [element]. *)
val locations
  : doc:Lsp_document.t
  -> Lsp_position.translator
  -> ?cu_path:Cobol_unit.Types.unit_path
  -> Lsp_lookup.TYPES.element_in_context
  -> Cobol_typeck.Outputs.references_in_group
  -> Lsp.Types.Location.t list
