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

(** Client settings that the LSP server saves in projects. *)

open Ez_file.V1
open Ez_file.FileString.OP
open Lsp_caching                         (* layout, server, write, open_doc... *)

module LSP = Cobol_lsp
module COMMANDS = Superbol_free_lib.Project_commands

let saved = "_superbol" // "client-settings.json"

let print_saved ~projdir =
  let file = projdir // saved in
  if Sys.file_exists file
  then print_string (EzFile.read_file file)
  else print_endline "no saved settings"

(** Opens [prog.cob] with a server for the workspace folder [folder] ([projdir]
    by default).  The client answers requests for settings with [reply]. *)
let session ?folder ~projdir ~output reply =
  let folder = Option.value folder ~default:projdir in
  let server =
    server () ~enable_client_configs:true
      ~workspace_folders:[Lsp.Uri.of_path folder] in
  let server = open_doc server ~projdir "prog.cob" in
  let requests = output () in
  let rec ids pos =
    match Str.search_forward request_id_regexp requests pos with
    | exception Not_found -> []
    | _ ->
        let id = int_of_string (Str.matched_group 1 requests) in
        id :: ids (Str.match_end ())
  in
  List.fold_left
    (fun server id -> LSP.Server.on_client_response id (`List reply) server)
    server (List.sort_uniq compare (ids 0)) |> ignore;
  ignore (output ())

let settings : Yojson.Safe.t = `Assoc client_settings

let write_windows1252 ~projdir =
  ignore (write ~projdir "prog.cob" windows1252_program)

(** Analyzes [prog.cob] as [superbol-free cache analyze] does. *)
let analyze ?client_settings ?encoding ~projdir () =
  Hashtbl.reset COMMANDS.saved_settings;             (* as in a new process *)
  Hashtbl.reset COMMANDS.configured_projects;
  let setup =
    COMMANDS.lsp_like_setup () ?client_settings
      ?encoding:(Option.map (fun e -> Result.get_ok (TE.of_name e)) encoding)
  in
  let common = fst (Superbol_free_lib.Common_args.get ()) () in
  let { hit; _ }: _ COMMANDS.analyzed_file =
    COMMANDS.analyze_file_for_lsp ~setup common (projdir // "prog.cob") in
  print_endline (if hit then "found by the CLI" else "analyzed by the CLI")

let%expect_test "the server saves the settings of its client" =
  let projdir = setup_unconfigured () in
  let output () = [%expect.output] in
  session ~projdir ~output [settings; `String "windows1252"; `Null];
  print_saved ~projdir;
  [%expect {|
    {
      "superbol.cobol": { "sourceFormat": "fixed", "copyexts": [ "cpy" ] },
      "files.encoding": "windows1252"
    } |}];
  (* New settings replace them, or remove them if empty. *)
  session ~projdir ~output [`Assoc []; `String "utf8"; `Null];
  print_saved ~projdir;
  [%expect {| { "superbol.cobol": {}, "files.encoding": "utf8" } |}];
  session ~projdir ~output [`Null; `Null; `Null];
  print_saved ~projdir;
  [%expect {| no saved settings |}];
  cleanup projdir;;

let%expect_test "only the encoding is saved along with a configuration file" =
  let projdir = setup_unconfigured () in
  ignore (write ~projdir layout.project_config_filename "");
  session ~projdir ~output:(fun () -> [%expect.output])
    [`String "windows1252"; `Null];
  print_saved ~projdir;
  cleanup projdir;
  [%expect {| { "files.encoding": "windows1252" } |}];;

let%expect_test "nothing is saved out of the workspace" =
  let projdir = setup_unconfigured () in
  let folder = projdir // "folder" in
  EzFile.make_dir folder;
  session ~folder ~projdir ~output:(fun () -> [%expect.output])
    [settings; `String "windows1252"; `Null];
  print_saved ~projdir;
  print_saved ~projdir:folder;
  cleanup projdir;
  [%expect {|
    no saved settings
    {
      "superbol.cobol": { "sourceFormat": "fixed", "copyexts": [ "cpy" ] },
      "files.encoding": "windows1252"
    } |}];;

let%expect_test "the CLI and servers without client use saved settings" =
  let projdir = setup_unconfigured () in
  write_windows1252 ~projdir;
  session ~projdir ~output:(fun () -> [%expect.output])
    [settings; `String "windows1252"; `Null];
  analyze ~projdir ~client_settings ~encoding:"windows1252" ();
  analyze ~projdir ();
  [%expect {|
    analyzed by the CLI
    found by the CLI |}];
  let server = server () ~workspace_folders:[Lsp.Uri.of_path projdir] in
  ignore (open_doc server ~projdir "prog.cob"
            ~decode:(vscode_decode "windows1252"));
  report [%expect.output];
  [%expect {| restored from cache |}];
  (* Options take precedence. *)
  analyze ~projdir ~client_settings:[] ();
  analyze ~projdir ~client_settings ~encoding:"cp850" ();
  cleanup projdir;
  [%expect {|
    analyzed by the CLI
    analyzed by the CLI |}];;

let%expect_test "the MCP server finds what the CLI analyzed with saved \
                 settings" =
  let projdir = setup_unconfigured () in
  write_windows1252 ~projdir;
  ignore (write ~projdir saved
            {|{ "superbol.cobol": { "sourceFormat": "fixed" },
                "files.encoding": "windows1252" }|});
  analyze ~projdir ();
  let find ?client_file_encoding () =
    LSP.IO.set_output (Messages_to Format.str_formatter);
    Fun.protect ~finally:(fun () -> LSP.IO.set_output Client) begin fun () ->
      let server =
        Superbol_free_lib.Command_mcp.mcp_server ~workspace:projdir
          ~log:ignore ?client_file_encoding
          { enable_caching = true; force_syntax_diagnostics = true;
            storage_directory = None }
      in
      Lsp_mcp.session server [
        {|{"jsonrpc":"2.0","id":1,"method":"tools/call","params":{"name":"superbol_cobol_find_symbol","arguments":{"query":"prog"}}}|}
      ]
    end
  in
  find ();
  find ~client_file_encoding:(Result.get_ok (TE.of_name "cp850")) ();
  cleanup projdir;
  [%expect {|
    analyzed by the CLI
    Symbols matching "prog", best matches first (lines are 1-based):
    program prog: prog.cob [L2-10]
    Covers all 1 COBOL program of the workspace (copybooks are covered through the programs that include them).

    No symbol matches "prog".
    Covers only 0 of the 1 COBOL programs of the workspace (copybooks are covered through the programs that include them): the others have not been analyzed yet, so results may be incomplete.  Running `superbol-free cache analyze --project-root . --walk-project` from the root directory of the workspace analyzes them (it may take a while on a large workspace); give it the same `--client-settings`, `--encoding` and `--storage-directory` options as this MCP server, if any. |}];;

let%expect_test "invalid saved settings are ignored" =
  let projdir = setup_unconfigured () in
  ignore (write ~projdir saved "{ \"superbol.cobol\": 1 }");
  let project =
    LSP.Project.in_existing_dir projdir ~layout in
  ignore [%expect.output];
  begin match LSP.Client_settings.load project
            ~platform:Superbol_platform.record ~layout with
    | Ok _ -> print_endline "loaded"
    | Error msg ->
        print_endline @@                (* Windows paths may mix separators *)
        String.map (function '\\' -> '/' | c -> c) @@
        Str.global_replace (Str.regexp_string projdir) "PROJDIR" msg
  end;
  cleanup projdir;
  [%expect {| PROJDIR/_superbol/client-settings.json: superbol.cobol: expected an object |}];;

let%expect_test "settings are only accessed through the platform" =
  let projdir = setup_unconfigured () in
  let project = LSP.Project.in_existing_dir projdir ~layout in
  ignore [%expect.output];
  let settings =
    LSP.Client_settings.{ none with cobol_settings = Some client_settings } in
  let save platform =
    match LSP.Client_settings.save ~platform ~layout settings project with
    | Ok () -> print_endline "saved"
    | Error _ -> print_endline "not saved"
  and load platform =
    match LSP.Client_settings.load ~platform ~layout project with
    | Ok loaded when loaded = settings -> print_endline "loaded"
    | Ok loaded when loaded = LSP.Client_settings.none -> print_endline "none"
    | Ok _ | Error _ -> print_endline "unexpected"
  in
  save Cobol_common.Platform.innocuous;
  print_saved ~projdir;
  save Superbol_platform.record;
  load Superbol_platform.record;
  load Cobol_common.Platform.innocuous;
  (* No temporary file is left. *)
  Array.iter print_endline (Sys.readdir (projdir // "_superbol"));
  cleanup projdir;
  [%expect {|
    not saved
    no saved settings
    saved
    loaded
    none
    client-settings.json |}];;

let%expect_test "nothing is saved or loaded without a working directory" =
  let projdir = setup_unconfigured () in
  let project = LSP.Project.in_existing_dir projdir ~layout in
  ignore [%expect.output];
  let settings =
    LSP.Client_settings.{ none with cobol_settings = Some client_settings }
  and platform = Superbol_platform.record
  and global = Superbol_project.Layout.create ()
      ~shared_storage_directory:(projdir // "storage") in
  let save ~layout =
    Result.get_ok @@ LSP.Client_settings.save ~platform ~layout settings project
  in
  save ~layout:global;
  print_saved ~projdir;
  save ~layout;
  let loaded =
    LSP.Client_settings.load ~platform ~layout:global project in
  print_endline @@
  if loaded = Ok LSP.Client_settings.none then "none" else "unexpected";
  cleanup projdir;
  [%expect {|
    no saved settings
    none |}];;
