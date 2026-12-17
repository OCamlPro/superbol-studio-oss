(**************************************************************************)
(*                                                                        *)
(*                        SuperBOL OSS Studio                             *)
(*                                                                        *)
(*  Copyright (c) 2026 OCamlPro SAS                                       *)
(*                                                                        *)
(* All rights reserved.                                                   *)
(* This source code is licensed under the GNU Affero General Public       *)
(* License version 3 found in the LICENSE.md file in the root directory   *)
(* of this source tree.                                                   *)
(*                                                                        *)
(**************************************************************************)

(** Links of source files to other files: the copybooks they include, and the
    programs they call.

    Like symbols ({!Lsp_workspace_symbols}), links of a document are a small
    table that holds no closure, cached apart from the analysis they are
    computed from, so that the links of documents that are not open can be
    retrieved without restoring their analysis.  They make it possible to tell
    which programs a change to a copybook, or to the interface of a program,
    may affect. *)

(** {1 Links} *)

module TYPES: sig
  (** A COPY directive.  Lines are 0-based. *)
  type copy =
    {
      copybook: string;     (** absolute name of the copybook, if [found]; or
                                else the name given in the directive *)
      found: bool;
      copy_file: string;    (** absolute name of the file that holds the COPY
                                directive: the program, or another copybook *)
      copy_line: int;       (** line of the directive in [copy_file] *)
      program_line: int;    (** line in the program of the COPY that brings
                                in the directive: that of the directive
                                itself, unless it is in another copybook *)
    }

  type call_target =
    | Static of string                          (** literal name of a program *)
    | Dynamic of string                    (** identifier that holds the name *)

  (** A CALL statement.  Lines are 0-based. *)
  type call =
    {
      caller: string;                      (** name of the program that calls *)
      target: call_target;
      call_file: string;    (** absolute name of the file that holds the
                                statement: the program, or a copybook *)
      call_line: int;
      call_program_line: int;                (** as [program_line] for copies *)
    }

  (** A program, or an alternative entry point (ENTRY statement), that other
      programs may call by its name.  Lines are 0-based. *)
  type entry =
    {
      entry_name: string;
      entry_program: string;    (** name of the program; [entry_name] itself for
                                    programs *)
      entry_line: int;          (** line of the name in the program file *)
    }

  (** Links of one document. *)
  type t =
    {
      entries: entry array;              (** programs come before ENTRY names *)
      copies: copy array;                      (** in the order of the source *)
      calls: call array;                       (** in the order of the source *)
    }
end

include module type of TYPES
  with type copy = TYPES.copy
   and type call_target = TYPES.call_target
   and type call = TYPES.call
   and type entry = TYPES.entry
   and type t = TYPES.t

(** [of_analysis ~rootdir ~filename ~pplog ptree] collects the links of the
    document [filename], from the log of its preprocessing, and its parse tree.
    Relative file names in source locations are relative to [rootdir]. *)
val of_analysis
  : rootdir: string
  -> filename: string
  -> pplog: Cobol_preproc.Trace.log
  -> Cobol_ptree.compilation_group
  -> t

(** {1 Caching} *)

(** [store cache ~keys ~label links] records [links] in [cache], as
    {!Lsp_workspace_symbols.store} does for symbols. *)
val store
  : Superbol_cache.Cache.t
  -> keys: Superbol_project.Analysis.keys
  -> label: string
  -> t
  -> unit

(** [lookup cache ~keys ~resolve] retrieves the links of the document [keys]
    are for from [cache]. *)
val lookup
  : Superbol_cache.Cache.t
  -> keys: Superbol_project.Analysis.keys
  -> resolve: (Superbol_cache.Types.witness -> bool)
  -> t option

(** [store_for_analysis cache ~keys ~rootdir ~filename ~label ?fresh analysis]
    stores the links of [analysis] (for the document [filename]) in [cache],
    as {!Lsp_workspace_symbols.store_for_analysis} does for symbols. *)
val store_for_analysis
  : Superbol_cache.Cache.t
  -> keys: Superbol_project.Analysis.keys
  -> rootdir: string
  -> filename: string
  -> label: string
  -> ?fresh: bool
  -> Superbol_project.Analysis.for_lsp
  -> unit
