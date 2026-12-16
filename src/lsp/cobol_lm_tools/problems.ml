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

(** Tool [superbol_cobol_diagnostics] ([#cobolProblems] in prompts): the
    problems that SuperBOL reports on COBOL source files. *)

open Lsp.Types
open Cobol_lsp.Types
open Lm_tools_types

module LSP = Cobol_lsp
module CACHED_DIAGS = Superbol_project.Cached_diagnostics

(** Diagnostics of every file, as the server reports them: those of open
    documents, and the cached ones of other source files.  Copybooks show the
    diagnostics that the programs that include them report. *)
let all_diagnostics registry : Diagnostic.t list URIMap.t =
  let union = URIMap.union (fun _ a b -> Some (List.rev_append a b)) in
  let translate ~project ~uri diags =
    let rootdir = LSP.Project.(string_of_rootdir @@ rootdir project) in
    LSP.Diagnostics.translate diags ~uri ~rootdir ~focus_on_main_doc:false
  in
  let of_open_docs =
    URIMap.fold begin fun _ (LSP.Document.{ project; _ } as doc) acc ->
      union acc @@
      translate ~project ~uri:(LSP.Document.uri doc)
        (LSP.Document.diagnostics doc)
    end registry.docs URIMap.empty
  in
  let is_open = LSP.Server.is_open_file registry in
  LSP.Project.SET.fold begin fun project acc ->
    Superbol_project.Walk.source_files project ~platform:LSP.Platform.record
      ~layout:registry.params.config.lsp_project_layout |>
    List.filter (fun f -> not (is_open f)) |>
    LSP.Project_cache.cached_diagnostics ~params:registry.params project |>
    List.fold_left begin fun acc -> function
      | _, None ->
          acc
      | filename, Some cached ->
          union acc @@
          translate ~project ~uri:(Lsp.Uri.of_path filename)
            (CACHED_DIAGS.diagnostics cached)
    end acc
  end registry.projects of_open_docs |>
  (* A copybook included by several programs may get a same diagnostic from each
     of them. *)
  URIMap.map (List.sort_uniq Stdlib.compare)

let severity_rank : DiagnosticSeverity.t option -> int = function
  | Some Error -> 0
  | Some Warning -> 1
  | Some Information -> 2
  | Some Hint | None -> 3

let severity_name : DiagnosticSeverity.t option -> string = function
  | Some Error -> "error"
  | Some Warning -> "warning"
  | Some Information -> "info"
  | Some Hint | None -> "hint"

(** Tells whether the file at [uri], that is not open, is a copybook, and
    whether the cache holds its up-to-date diagnostics. *)
let status_on_disk { params; projects; _ } uri =
  match LSP.Project.SET.for_ ~uri projects with
  | exception Not_found ->
      `Not_analyzed
  | project ->
      let filename = LSP.Utils.path_of_uri uri in
      let contents = Superbol_project.read_source project filename
          ~platform:LSP.Platform.record in
      if LSP.Project.detect_copybook ~uri ~contents project then `Copybook else
        match LSP.Project_cache.cached_diagnostics ~params project [filename] with
        | [_, Some _] -> `Analyzed
        | _ -> `Not_analyzed

(** Makes sure that the diagnostics of the file at [uri] are known, by analyzing
    it if [env] allows it.  Copybooks are only analyzed as part of the programs
    that include them. *)
let ensure_analyzed env uri =
  match Tool.find_doc env.registry uri with
  | Some { copybook; _ } ->
      if copybook then `Copybook else `Analyzed
  | None ->
      let path = LSP.Utils.path_of_uri uri in
      if not (Sys.file_exists path) || Sys.is_directory path then
        Tool.fail "There is no file %s." path;
      match status_on_disk env.registry uri with
      | `Copybook | `Analyzed as status ->
          status
      | `Not_analyzed when not env.open_files ->
          Tool.fail "SuperBOL has not analyzed %s in its current state, so its \
                     problems are unknown.  Opening it in the editor analyzes \
                     it." (Tool.display_path env.registry uri)
      | `Not_analyzed ->
          match Tool.open_doc env uri with
          | Some { copybook = true; _ } -> `Copybook
          | Some _ -> `Analyzed
          | None -> Tool.fail "Unable to analyze %s."
                      (Tool.display_path env.registry uri)

let with_copybook_note env text =
  Tool.with_coverage env @@
  text ^ "This file is a copybook: SuperBOL only checks it as part of the \
          analyzed programs that include it.\n"

let diagnostics env args =
  let uri =
    Option.map LSP.Diagnostics.normalize_uri (Tool.file_uri env.registry args) in
  let complete =
    match Option.map (ensure_analyzed env) uri with
    | None -> Tool.with_coverage env
    | Some `Copybook -> with_copybook_note env
    | Some `Analyzed -> Fun.id
  in
  let registry = env.registry in
  let all = all_diagnostics registry in
  let scope, diags =
    match uri with
    | None ->
        "in the workspace", URIMap.bindings all
    | Some uri ->
        "in " ^ Tool.display_path registry uri,
        [uri, Option.value ~default:[] (URIMap.find_opt uri all)]
  in
  complete @@
  let diags =
    List.concat_map (fun (uri, ds) ->
        let path = Tool.display_path registry uri in
        List.map (fun d -> path, d) ds) diags |>
    List.stable_sort begin fun (p1, (d1: Diagnostic.t)) (p2, d2) ->
      Stdlib.compare
        (severity_rank d1.severity, p1, d1.range.start.line)
        (severity_rank d2.severity, p2, d2.range.start.line)
    end
  in
  match diags with
  | [] ->
      Fmt.str "SuperBOL reports no problems %s.\n" scope
  | diags ->
      let count sev =
        List.length (List.filter (fun (_, (d: Diagnostic.t)) ->
            d.severity = Some sev) diags) in
      let buf = Buffer.create 4096 in
      let ppf = Fmt.with_buffer buf in
      let errors = count Error and warnings = count Warning in
      Fmt.pf ppf "SuperBOL reports %d %s and %d %s %s (lines and columns are \
                  1-based):@\n" errors (Tool.plural errors "error")
        warnings (Tool.plural warnings "warning") scope;
      List.iteri begin fun i (path, (d: Diagnostic.t)) ->
        if i < Tool.max_output_lines then
          Fmt.pf ppf "%s:%d:%d: %s: %s@\n" path
            (d.range.start.line + 1) (d.range.start.character + 1)
            (severity_name d.severity)
            (String.concat " " @@ String.split_on_char '\n' d.message)
      end diags;
      let total = List.length diags in
      if total > Tool.max_output_lines then
        Fmt.pf ppf "... %d more problems omitted.@\n"
          (total - Tool.max_output_lines);
      Fmt.flush ppf ();
      Buffer.contents buf

let definition ~with_editor:_ =
  {
    name = "superbol_cobol_diagnostics";
    display_name = "COBOL Problems";
    reference_name = "cobolProblems";
    icon = "$(warning)";
    user_description = "Errors and warnings that SuperBOL reports on COBOL \
                        files.";
    model_description = "List the errors and warnings that the SuperBOL \
                         language server reports on COBOL source files (syntax \
                         errors, unknown or ambiguous names, invalid clauses, \
                         missing copybooks, ...), with their 1-based line and \
                         column.  Use it after editing COBOL code to check that \
                         it is still valid, or to find what to fix.  It \
                         fails on a file that SuperBOL has not analyzed and \
                         cannot analyze.  Copybooks are only checked as part \
                         of the programs that include them.  Without a \
                         file, it lists the problems of every COBOL file of \
                         the workspace that SuperBOL has analyzed, and tells \
                         how many of the programs of the workspace that is.";
    input_schema = Tool.schema [
        Tool.file_path_property ()
          ~default:"every analyzed file of the workspace";
      ];
  }

let tool = { definition; run = diagnostics }
