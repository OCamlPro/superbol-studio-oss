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

(** What tools for language models share: helpers to read their inputs,
    format their outputs, and find the documents they work on. *)

open Lsp.Types
open Cobol_lsp.Types
open Lm_tools_types

module LSP = Cobol_lsp

(* --- Inputs --- *)

let fail fmt = Fmt.kstr (fun msg -> raise (Tool_error msg)) fmt

let string_arg name (args: arguments) =
  match List.assoc_opt name args with
  | None | Some `Null -> None
  | Some (`String s) -> Some s
  | Some _ -> fail "`%s` must be a string." name

let int_arg name (args: arguments) =
  match List.assoc_opt name args with
  | None | Some `Null -> None
  | Some (`Int i) -> Some i
  | Some (`Float f) when Float.is_integer f -> Some (int_of_float f)
  | Some _ -> fail "`%s` must be an integer." name

let file_path_arg = "filePath"

(** URI of the file given as argument, which should be absolute, but may be
    relative to the root directory of the only project. *)
let file_uri registry args =
  match string_arg file_path_arg args with
  | None ->
      None
  | Some path when not (Filename.is_relative path) ->
      Some (Lsp.Uri.of_path path)
  | Some path ->
      match LSP.Project.SET.elements registry.projects with
      | [project] ->
          let rootdir = LSP.Project.(string_of_rootdir @@ rootdir project) in
          Some (Lsp.Uri.of_path (Filename.concat rootdir path))
      | _ ->
          fail "%S is not an absolute path." path

let required_file_uri registry args =
  match file_uri registry args with
  | Some uri -> uri
  | None -> fail "No file was given (`%s`)." file_path_arg

(* --- Outputs --- *)

(** Path of [uri], relative to the root directory of its project if it is in
    one. *)
let display_path registry uri =
  match LSP.Project.SET.for_ ~uri registry.projects with
  | project -> LSP.Project.relative_path_for ~uri project
  | exception Not_found -> LSP.Utils.path_of_uri uri

(** 1-based line range, from 0-based line numbers. *)
let pp_lines ppf (first, last) =
  if first = last
  then Fmt.pf ppf "[L%d]" (first + 1)
  else Fmt.pf ppf "[L%d-%d]" (first + 1) (last + 1)

let range_lines (r: Range.t) = r.start.line, r.end_.line

(** Maximum number of lines in outputs, so as to spare the context of language
    models on very large programs or workspaces. *)
let max_output_lines = 2000

let plural n word = if n = 1 then word else word ^ "s"

(** [pp_coverage ~with_editor ppf registry] tells how many of the COBOL
    programs of the workspace the results of cross-file tools cover, and how to
    analyze the others, if any. *)
let pp_coverage ~with_editor ppf registry =
  match LSP.Server.workspace_coverage registry with
  | None | Some { programs = 0; _ } ->
      ()
  | Some { programs; analyzed } when analyzed >= programs ->
      Fmt.pf ppf "Covers all %d COBOL %s of the workspace (copybooks are covered \
                  through the programs that include them).@\n"
        programs (plural programs "program")
  | Some { programs; analyzed } ->
      Fmt.pf ppf "Covers only %d of the %d COBOL programs of the workspace \
                  (copybooks are covered through the programs that include \
                  them): the others have not been analyzed yet, so results may \
                  be incomplete.  " analyzed programs;
      if with_editor
      then Fmt.pf ppf "The user can analyze them with the VS Code command \
                       `SuperBOL: Analyze Every COBOL File in the Workspace`.@\n"
      else Fmt.pf ppf "Running `superbol-free cache analyze --project-root \
                       . --walk-project` from the root directory of the \
                       workspace analyzes them (it may take a while on a large \
                       workspace); give it the same `--client-settings`, \
                       `--encoding` and `--storage-directory` options as this \
                       MCP server, if any.@\n"

let with_coverage { registry; with_editor; _ } text =
  Fmt.str "%s%a" text (pp_coverage ~with_editor) registry

let pp_settings_problem ~with_editor project ppf
    LSP.Project.{ problem_origin; problem_fallback; problem_cause } =
  let pp_origin ppf = function
    | LSP.Project.Project_file ->
        Fmt.pf ppf "the settings in %s" LSP.Project.(project.config_filename)
    | Client_setting key ->
        Fmt.pf ppf "setting `superbol.cobol.%s` for %s" key
          LSP.Project.(string_of_rootdir @@ rootdir project)
  and pp_fallback ppf = function
    | LSP.Project.Project_file, LSP.Project.Default_settings ->
        Fmt.pf ppf "default settings instead, including for the dialect, the \
                    source format, and copybooks"
    | Project_file, Previous_settings ->
        Fmt.pf ppf "the last valid ones instead"
    | Client_setting _, _ ->
        Fmt.pf ppf "its last valid value, or the default one, instead"
  in
  Fmt.pf ppf "Warning: SuperBOL could not apply %a, and uses %a.  Results may \
              be wrong until the user fixes this%s.  Cause: %s@\n"
    pp_origin problem_origin pp_fallback (problem_origin, problem_fallback)
    (match problem_origin with
     | Client_setting _ when not with_editor ->
         " (changing the client settings of this MCP server takes a restart)"
     | Client_setting _ | Project_file ->
         "")
    problem_cause

(** Warnings about settings that could not be applied, in the project of the
    file given as argument, or else in every project. *)
let settings_warnings { registry; with_editor; _ } args =
  let projects =
    match file_uri registry args with
    | Some uri ->
        (match LSP.Project.SET.for_ ~uri registry.projects with
         | project -> [project]
         | exception Not_found -> [])
    | None | exception Tool_error _ ->
        LSP.Project.SET.elements registry.projects
  in
  List.concat_map (fun project ->
      List.map (Fmt.str "%a" (pp_settings_problem ~with_editor project))
        (LSP.Project.settings_problems_of project)) projects |>
  String.concat ""

(* --- Documents --- *)

(** The open document at [uri], analyzed.  Documents are looked up by their
    canonical paths, as the client may spell their URIs differently. *)
let find_doc registry uri =
  let path =
    Superbol_cache.Witness.canonical_path @@ LSP.Utils.path_of_uri uri in
  URIMap.fold begin fun doc_uri doc found ->
    match found with
    | Some _ -> found
    | None ->
        if Superbol_cache.Witness.canonical_path
            (LSP.Utils.path_of_uri doc_uri) = path
        then Some doc else None
  end registry.docs None

(** [open_doc env uri] opens the document at [uri] from disk, if [env] allows
    it. *)
let open_doc env uri =
  let path = LSP.Utils.path_of_uri uri in
  if not env.open_files then
    fail "%s is not open in the editor." (display_path env.registry uri)
  else if not (Sys.file_exists path) || Sys.is_directory path then
    fail "There is no file %s." path
  else begin
    env.registry <- LSP.Server.open_from_disk ~uri env.registry;
    env.opened <- uri :: env.opened;
    find_doc env.registry uri
  end

(** [analyzed_doc env uri] is the document at [uri], with its analysis, or
    [`Copybook] if it is a copybook. *)
let analyzed_doc env uri =
  let registry = env.registry in
  match
    match find_doc registry uri with
    | None -> open_doc env uri
    | found -> found
  with
  | None ->
      fail "Unable to analyze %s." (display_path registry uri)
  | Some doc ->
      match LSP.Document.checked doc with
      | checked -> `Program (doc, checked)
      | exception LSP.Document.Copybook _ ->
          `Copybook
      | exception LSP.Document.Unparseable _ ->
          fail "%s could not be parsed." (display_path registry uri)

let checked_doc env uri =
  match analyzed_doc env uri with
  | `Program doc_n_checked ->
      doc_n_checked
  | `Copybook ->
      fail "%s is a copybook: it is only analyzed as part of the programs that \
            include it." (display_path env.registry uri)

(** [source_line env] gives the text of line [n] (0-based) of the file at a
    given URI: its contents as open, or else as on disk. *)
let source_line env =
  let files = Hashtbl.create 3 in
  let lines_of uri =
    let path = LSP.Utils.path_of_uri uri in
    match Hashtbl.find_opt files path with
    | Some lines -> lines
    | None ->
        let text =
          match find_doc env.registry uri with
          | Some doc ->
              Lsp.Text_document.text doc.textdoc
          | None ->
              try
                match LSP.Project.SET.for_ ~uri env.registry.projects with
                | project -> LSP.Project.read_source project path
                | exception Not_found -> LSP.Platform.record.read_text_file path
              with Sys_error _ -> ""
        in
        let lines = Array.of_list (String.split_on_char '\n' text) in
        Hashtbl.add files path lines;
        lines
  in
  fun uri n ->
    let lines = lines_of uri in
    if n < 0 || n >= Array.length lines then "" else
      let line = String.trim lines.(n) in
      if String.length line <= 160 then line
      else String.sub line 0 157 ^ "..."

(* --- Definitions --- *)

let schema ?(required = []) properties : Yojson.Safe.t =
  `Assoc ([
      "type", `String "object";
      "properties", `Assoc (List.map (fun (name, typ, description) ->
          name, `Assoc ["type", `String typ;
                        "description", `String description]) properties);
    ] @ match required with
    | [] -> []
    | r -> ["required", `List (List.map (fun s -> `String s) r)])

let file_path_property ?default () =
  file_path_arg, "string",
  match default with
  | None -> "Absolute path of the COBOL source file."
  | Some default ->
      Fmt.str "Absolute path of the COBOL source file. Defaults to %s."
        default

(* Tools on a single file default to the one of the active editor, if any. *)
let single_file_schema ~with_editor ?(required = []) properties =
  if with_editor
  then schema ~required (file_path_property () ~default:"the file shown in \
                                                         the active editor"
                         :: properties)
  else schema ~required:(file_path_arg :: required)
      (file_path_property () :: properties)
