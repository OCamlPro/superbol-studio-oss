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

(** Tool [superbol_cobol_project_settings] ([#cobolSettings] in prompts):
    the settings of the project that holds a COBOL file. *)

open Lm_tools_types

module LSP = Cobol_lsp

let project_settings { registry; _ } args =
  let uri, config =
    match Tool.file_uri registry args,
          LSP.Project.SET.elements registry.LSP.Server.projects with
    | Some uri, _ ->
        uri, LSP.Server.get_project_config_command uri registry
    | None, project :: _ ->
        let rootdir = LSP.Project.(string_of_rootdir @@ rootdir project) in
        Lsp.Uri.of_path rootdir, LSP.Project.get_project_config project
    | None, [] ->
        Tool.fail "No file was given (`%s`), and there is no project."
          Tool.file_path_arg
  in
  let buf = Buffer.create 1024 in
  let ppf = Fmt.with_buffer buf in
  Fmt.pf ppf "SuperBOL settings of the project that holds %s:@\n"
    (Tool.display_path registry uri);
  (match config with
   | `Assoc fields ->
       List.iter (fun (key, value) ->
           Fmt.pf ppf "%s: %s@\n" key (Yojson.Safe.to_string value)) fields
   | json ->
       Fmt.pf ppf "%s@\n" (Yojson.Safe.to_string json));
  Fmt.flush ppf ();
  Buffer.contents buf

let definition ~with_editor =
  {
    name = "superbol_cobol_project_settings";
    display_name = "COBOL Project Settings";
    reference_name = "cobolSettings";
    icon = "$(settings-gear)";
    user_description = "SuperBOL settings of a COBOL project: dialect, source \
                        format, copybook paths.";
    model_description = "Get the SuperBOL settings of the project that holds a \
                         COBOL file: COBOL dialect, source format \
                         (e.g. `fixed`, with code in columns 8-72, or `free`), \
                         source formats by file extension, directories and \
                         extensions used to find copybooks, and excluded \
                         directories.  Use it before writing COBOL code, so \
                         that it follows the expected format and dialect, or \
                         to find where the copybooks of a program are.";
    input_schema = Tool.schema [
        Tool.file_path_property () ~default:
          (if with_editor
           then "the file shown in the active editor, or else the first \
                 workspace folder"
           else "the first project of the workspace");
      ];
  }

let tool = { definition; run = project_settings }
