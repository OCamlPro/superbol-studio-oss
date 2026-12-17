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

open EzCompat                                                    (* StringMap *)
open Cobol_ptree

open Cobol_common.Srcloc.INFIX

module ANALYSIS = Superbol_project.Analysis
module CACHE = Superbol_cache.Cache
module CACHING = Superbol_cache.Caching
module LIST = Cobol_common.Basics.LIST
module WITNESS = Superbol_cache.Witness
module SRCLOC = Cobol_common.Srcloc
module VISITOR = Cobol_common.Visitor

module TYPES = struct
  type copy =
    {
      copybook: string;
      found: bool;
      copy_file: string;
      copy_line: int;
      program_line: int;
    }

  type call_target =
    | Static of string
    | Dynamic of string

  type call =
    {
      caller: string;
      target: call_target;
      call_file: string;
      call_line: int;
      call_program_line: int;
    }

  type entry =
    {
      entry_name: string;
      entry_program: string;
      entry_line: int;
    }

  type t =
    {
      entries: entry array;
      copies: copy array;
      calls: call array;
    }
end
include TYPES

(* --- Collecting --- *)

let absolute = Lsp_position.pseudo_normalized_path

(* File and line of [loc]. *)
let line_of ~rootdir loc =
  let Lexing.{ pos_fname; pos_lnum; _ }, _ = SRCLOC.as_lexloc loc in
  absolute ~rootdir pos_fname, pos_lnum - 1

(* COPY directives of [pplog], in the order of the log.  Their locations in the
   log are those in the files that hold them, so their lines in [main] are
   worked out from the log itself: it holds the COPY directives of a copybook
   right before the one that brings it in.  Going through it backwards, the
   last COPY seen that reads a given copybook is therefore the one that brings
   in the COPY directives this copybook holds. *)
let copies ~rootdir ~main pplog =
  let rec aux ~program_lines acc = function
    | [] ->
        acc
    | Cobol_preproc.Trace.FileCopy { copyloc; status } :: events ->
        let copybook, found, read =
          match status with
          | CopyDone lib ->
              absolute ~rootdir lib, true, true
          | CyclicCopy lib | UnreadableCopy lib ->
              absolute ~rootdir lib, true, false
          | MissingCopy { lookup_libname; _ } ->
              lookup_libname, false, false
        in
        let copy_file, copy_line = line_of ~rootdir copyloc in
        let program_line =
          if copy_file = main then copy_line
          else Option.value ~default:copy_line
              (StringMap.find_opt copy_file program_lines)
        in
        let program_lines =
          if read
          then StringMap.add copybook program_line program_lines
          else program_lines
        in
        aux ~program_lines
          ({ copybook; found; copy_file; copy_line; program_line } :: acc)
          events
    | _ :: events ->
        aux ~program_lines acc events
  in
  aux ~program_lines:StringMap.empty []
    (LIST.rev (Cobol_preproc.Trace.events pplog))

let string_of_name_or_lit (n: name_or_literal) =
  match n with
  | Name n -> ~&n
  | Alphanum { str; _ } -> str
  | _ -> Pretty.to_string "%a" pp_term n

let call_target (t: ident_or_strlit) =
  match t with
  | Alphanum { str; _ } -> Static str
  | t -> Dynamic (Pretty.to_string "@[<h>%a@]" pp_ident_or_strlit t)

type acc =
  {
    entries: entry list;
    calls: call list;
    programs: string list;             (* enclosing programs, innermost first *)
  }

let of_analysis ~rootdir ~filename ~pplog ptree : t =
  let main = absolute ~rootdir filename in
  let copies = copies ~rootdir ~main pplog in
  let line_in_file loc =
    try
      let Lexing.{ pos_lnum; _ }, _ = SRCLOC.lexloc_in ~filename loc in
      pos_lnum - 1
    with Invalid_argument _ | Not_found -> 0
  in
  let program acc = Option.value ~default:"" (List.nth_opt acc.programs 0) in
  let acc =
    Cobol_ptree.Visitor.fold_compilation_group object
      inherit [acc] Cobol_ptree.Visitor.folder

      method! fold_program_unit' { payload = u; _ } acc =
        let name = string_of_name_or_lit ~&(u.program_name) in
        let entry = { entry_name = name; entry_program = name;
                      entry_line = line_in_file ~@(u.program_name) } in
        VISITOR.do_children_and_then
          { acc with entries = entry :: acc.entries;
                     programs = name :: acc.programs }
          (fun acc' -> { acc' with programs = acc.programs })

      method! fold_call' { loc; payload = c } acc =
        VISITOR.skip_children @@
        match c.call_target with
        | CallGeneral t | CallProto { called = Some t; _ } ->
            let call_file, call_line = line_of ~rootdir loc in
            let call_program_line = line_in_file loc in
            { acc with
              calls = { caller = program acc; target = call_target t;
                        call_file; call_line; call_program_line }
                      :: acc.calls }
        | CallProto { called = None; _ } ->
            acc

      method! fold_entry' { loc; payload = e } acc =
        VISITOR.skip_children @@
        let name = match e with
          | EntrySimple name | EntryForGoTo name
          | EntryUsing { entry_name = name; _ } ->
              (~&name).str
        in
        { acc with
          entries = { entry_name = name; entry_program = program acc;
                      entry_line = line_in_file loc } :: acc.entries }

    end ptree { entries = []; calls = []; programs = [] }
  in
  let programs, others =
    List.partition (fun e -> e.entry_name = e.entry_program)
      (LIST.rev acc.entries)
  in
  {
    entries = Array.of_list (LIST.append programs others);
    copies = Array.of_list copies;
    calls = Array.of_list (LIST.rev acc.calls);
  }

(* --- Caching --- *)

(* Links depend on the analysis for the LSP they are computed from, as symbols
   do.  The format of links takes part in their key, so that changing it only
   misses the links. *)
let format_version = "1"

let key keys =
  CACHE.shallow_key ~label:"workspace-links"
    ~inputs:(Digest.string format_version :: ANALYSIS.inputs keys)

let slot keys =
  ANALYSIS.slot ~label:"workspace-links" keys

let store cache ~keys ~label (links: t) =
  let key = key keys in
  match
    CACHE.store cache ~key ~label
      ~witnesses:[WITNESS.sub (ANALYSIS.key_for_lsp keys)]
      ~write_item:CACHING.write_item links
  with
  | Ok () ->
      (* Failing to supersede only leaves the previous version behind. *)
      ignore @@ CACHE.supersede cache ~slot:(slot keys) [key]
  | Error _ ->
      ()

let lookup cache ~keys ~resolve : t option =
  match
    CACHE.lookup cache ~key:(key keys) ~resolve ~read_item:CACHING.read_item
  with
  | Ok result -> result
  | Error _ -> None

let mem cache ~keys =
  Option.is_some (lookup cache ~keys ~resolve:(fun _ -> true))

let store_for_analysis cache ~keys ~rootdir ~filename ~label ?(fresh = false)
    (analysis: ANALYSIS.for_lsp) =
  match analysis with
  | { lsp_copybook = true; _ } | { lsp_checked = None; _ } ->
      ()
  | { lsp_checked = Some { ptree; _ }; lsp_pplog = pplog; _ } ->
      if fresh || not (mem cache ~keys) then
        store cache ~keys ~label (of_analysis ~rootdir ~filename ~pplog ptree)
