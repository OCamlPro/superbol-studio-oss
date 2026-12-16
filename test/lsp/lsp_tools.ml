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

(** Tests of the tools for language models. *)

open Lsp_testing

module TOOLS = Cobol_lm_tools

let prog = {cobol|
       IDENTIFICATION DIVISION.
       PROGRAM-ID. PAYROLL.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01 WS-REC.
          05 WS-AMOUNT   PIC 9(5)V99.
          05 WS-STATUS   PIC X.
             88 WS-OK    VALUE "Y".
       77 WS-COUNT       PIC 9(3) VALUE 0.
       PROCEDURE DIVISION.
       MAIN-SECTION SECTION.
       MAIN-PARA.
           PERFORM INIT-PARA
           PERFORM CALC-TAX
           IF WS-OK
              GO TO END-PARA
           END-IF.
       NEXT-PARA.
           ADD 1 TO WS-COUNT.
       END-PARA.
           CALL "SUB" STOP RUN.
       WORK-SECTION SECTION.
       INIT-PARA.
           MOVE 0 TO WS-AMOUNT.
       CALC-TAX.
           COMPUTE WS-AMOUNT = WS-AMOUNT * 2.
|cobol}

let broken = {cobol|
       IDENTIFICATION DIVISION.
       PROGRAM-ID. BROKEN.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01 X PIC 9(3.
       PROCEDURE DIVISION.
           STOP RUN.
|cobol}

(** Calls the tool [name] with [arguments], and prints its result; gives the
    resulting server. *)
let call ?extensions ?open_files ?with_editor server name arguments =
  let TOOLS.Types.{ text; is_error }, server =
    TOOLS.call ?extensions ?open_files ?with_editor server ~name ~arguments in
  Printf.printf "### %s%s\n%s\n" name (if is_error then " (error)" else "") text;
  server

(** Enters a new directory, whose name is spelled as in messages of the
    server. *)
let make_projdir () =
  normalize_filename @@ Superbol_testutils.Tempdir.make_n_enter "superbol-tools"

let file projdir name = "filePath", `String (Filename.concat projdir name)

let%expect_test "tools on open documents" =
  let { end_with_postproc; projdir }, server = make_lsp_project () in
  let server, _ = add_cobol_doc server ~projdir "payroll.cob" prog in
  let server, _ = add_cobol_doc server ~projdir "broken.cob" broken in
  let server = call server "superbol_cobol_outline" [file projdir "payroll.cob"] in
  let server = call server "superbol_cobol_outline"
      [file projdir "payroll.cob"; "maxDepth", `Int 3] in
  let server = call server "superbol_cobol_find_symbol"
      ["query", `String "ws"; "limit", `Int 3] in
  let server = call server "superbol_cobol_diagnostics" [] in
  let server = call server "superbol_cobol_diagnostics"
      [file projdir "payroll.cob"] in
  let server = call server "superbol_cobol_project_settings"
      [file projdir "payroll.cob"] in
  let server = call server "superbol_cobol_outline" [] in
  let server = call server "superbol_cobol_find_symbol" ["query", `Int 3] in
  let _server = call server "nope" [] in
  end_with_postproc [%expect.output];
  [%expect {|
    {"params":{"diagnostics":[],"uri":"file://__rootdir__/payroll.cob"},"method":"textDocument/publishDiagnostics","jsonrpc":"2.0"}
    {"params":{"diagnostics":[{"message":"Missing <picture character string> .","range":{"end":{"character":19,"line":5},"start":{"character":19,"line":5}},"severity":4},{"message":"Invalid syntax","range":{"end":{"character":20,"line":5},"start":{"character":19,"line":5}},"severity":1}],"uri":"file://__rootdir__/broken.cob"},"method":"textDocument/publishDiagnostics","jsonrpc":"2.0"}
    ### superbol_cobol_outline
    Outline of payroll.cob (lines are 1-based; indentation shows nesting):
    PROGRAM-ID. PAYROLL  [L2-27]
      DATA DIVISION  [L4-10]
        WORKING-STORAGE SECTION  [L5-10]
          01 WS-REC  [L6-9]
            05 WS-AMOUNT  [L7]
            05 WS-STATUS  [L8-9]
              88 WS-OK  [L9]
          77 WS-COUNT  [L10]
      PROCEDURE DIVISION  [L11-27]
        MAIN-SECTION SECTION  [L12-22]
          MAIN-PARA  [L13-18]
          NEXT-PARA  [L19-20]
          END-PARA  [L21-22]
        WORK-SECTION SECTION  [L23-27]
          INIT-PARA  [L24-25]
          CALC-TAX  [L26-27]
    ### superbol_cobol_outline
    Outline of payroll.cob (lines are 1-based; indentation shows nesting):
    PROGRAM-ID. PAYROLL  [L2-27]
      DATA DIVISION  [L4-10]
        WORKING-STORAGE SECTION  [L5-10]  (5 nested symbols hidden)
      PROCEDURE DIVISION  [L11-27]
        MAIN-SECTION SECTION  [L12-22]  (3 nested symbols hidden)
        WORK-SECTION SECTION  [L23-27]  (2 nested symbols hidden)
    ### superbol_cobol_find_symbol
    Symbols matching "ws", best matches first (lines are 1-based):
    data item WS-AMOUNT (in PAYROLL): payroll.cob [L7]
    data item WS-COUNT (in PAYROLL): payroll.cob [L10]
    condition-name WS-OK (in PAYROLL): payroll.cob [L9]
    ... more matches omitted; refine the query, or raise `limit`.
    Covers all 2 COBOL programs of the workspace (copybooks are covered through the programs that include them).
    ### superbol_cobol_diagnostics
    SuperBOL reports 1 error and 0 warnings in the workspace (lines and columns are 1-based):
    broken.cob:6:20: error: Invalid syntax
    broken.cob:6:20: hint: Missing <picture character string> .
    Covers all 2 COBOL programs of the workspace (copybooks are covered through the programs that include them).
    ### superbol_cobol_diagnostics
    SuperBOL reports no problems in payroll.cob.
    {"params":{"message":"Getting configuration for project of file://__rootdir__/payroll.cob","type":3},"method":"window/logMessage","jsonrpc":"2.0"}
    ### superbol_cobol_project_settings
    SuperBOL settings of the project that holds payroll.cob:
    cobol.dialect: "default"
    cobol.sourceFormat: "auto"
    cobol.sourceFormatByExtension: {}
    cobol.copybooks: [{"dir":"."}]
    cobol.copyexts: ["cpy","cbl","cob"]
    cobol.excludeDirs: ["_build","_opam","node_modules"]
    cobol.mfComment: false
    ### superbol_cobol_outline (error)
    No file was given (`filePath`).
    ### superbol_cobol_find_symbol (error)
    `query` must be a string.
    ### nope (error)
    Unknown tool: nope |}]

let%expect_test "tools on documents that are not open" =
  let { end_with_postproc; projdir }, server = make_lsp_project () in
  let server, _ = add_cobol_doc server ~projdir "payroll.cob" prog in
  let server =
    LSP.Server.did_close { textDocument = { uri = Lsp.Uri.of_path @@
                                            Filename.concat projdir
                                              "payroll.cob" } } server in
  let server = call server "superbol_cobol_outline"
      [file projdir "payroll.cob"; "maxDepth", `Int 2] in
  let server = call ~open_files:true server "superbol_cobol_outline"
      [file projdir "payroll.cob"; "maxDepth", `Int 2] in
  (* The document was closed again. *)
  let server = call server "superbol_cobol_outline"
      [file projdir "payroll.cob"] in
  let _server = call ~open_files:true server "superbol_cobol_outline"
      [file projdir "missing.cob"] in
  end_with_postproc [%expect.output];
  [%expect {|
    {"params":{"diagnostics":[],"uri":"file://__rootdir__/payroll.cob"},"method":"textDocument/publishDiagnostics","jsonrpc":"2.0"}
    ### superbol_cobol_outline (error)
    payroll.cob is not open in the editor.
    {"params":{"diagnostics":[],"uri":"file://__rootdir__/payroll.cob"},"method":"textDocument/publishDiagnostics","jsonrpc":"2.0"}
    ### superbol_cobol_outline
    Outline of payroll.cob (lines are 1-based; indentation shows nesting):
    PROGRAM-ID. PAYROLL  [L2-27]
      DATA DIVISION  [L4-10]  (6 nested symbols hidden)
      PROCEDURE DIVISION  [L11-27]  (7 nested symbols hidden)
    ### superbol_cobol_outline (error)
    payroll.cob is not open in the editor.
    ### superbol_cobol_outline (error)
    There is no file __rootdir__/missing.cob. |}]

let%expect_test "coverage of the workspace" =
  (* With a cache, unlike [make_lsp_project]. *)
  let projdir = make_projdir () in
  let write = Lsp_caching.write ~projdir in
  ignore (write Lsp_caching.layout.project_config_filename "");
  ignore (write "payroll.cob" prog);
  ignore (write "broken.cob" broken);
  ignore (write "rec.cpy" "       01 REC PIC X.\n");
  (* Only one of the programs is open, and none has been analyzed before. *)
  let server = Lsp_caching.(open_doc (server ()) ~projdir "payroll.cob") in
  let call ?open_files ?with_editor server name arguments =
    ignore [%expect.output];
    call ?open_files ?with_editor server name arguments
  in
  let server = call server "superbol_cobol_find_symbol"
      ["query", `String "payroll"] in
  [%expect {|
    ### superbol_cobol_find_symbol
    Symbols matching "payroll", best matches first (lines are 1-based):
    program PAYROLL: payroll.cob [L2-27]
    Covers only 1 of the 2 COBOL programs of the workspace (copybooks are covered through the programs that include them): the others have not been analyzed yet, so results may be incomplete.  The user can analyze them with the VS Code command `SuperBOL: Analyze Every COBOL File in the Workspace`. |}];
  let server = call ~with_editor:false server "superbol_cobol_find_symbol"
      ["query", `String "nope"] in
  [%expect {|
    ### superbol_cobol_find_symbol
    No symbol matches "nope".
    Covers only 1 of the 2 COBOL programs of the workspace (copybooks are covered through the programs that include them): the others have not been analyzed yet, so results may be incomplete.  Running `superbol-free cache analyze --project-root . --walk-project` from the root directory of the workspace analyzes them (it may take a while on a large workspace); give it the same `--client-settings`, `--encoding` and `--storage-directory` options as this MCP server, if any. |}];
  let server = call ~with_editor:false server "superbol_cobol_diagnostics" [] in
  [%expect {|
    ### superbol_cobol_diagnostics
    SuperBOL reports no problems in the workspace.
    Covers only 1 of the 2 COBOL programs of the workspace (copybooks are covered through the programs that include them): the others have not been analyzed yet, so results may be incomplete.  Running `superbol-free cache analyze --project-root . --walk-project` from the root directory of the workspace analyzes them (it may take a while on a large workspace); give it the same `--client-settings`, `--encoding` and `--storage-directory` options as this MCP server, if any. |}];
  (* No coverage for a single file. *)
  let server = call server "superbol_cobol_diagnostics"
      [file projdir "payroll.cob"] in
  [%expect {|
    ### superbol_cobol_diagnostics
    SuperBOL reports no problems in payroll.cob. |}];
  (* A tool that opens the other program analyzes it, which completes the
     coverage once it is closed again. *)
  let server = call ~open_files:true server "superbol_cobol_outline"
      [file projdir "broken.cob"; "maxDepth", `Int 1] in
  let _server = call server "superbol_cobol_find_symbol"
      ["query", `String "broken"] in
  [%expect {|
    ### superbol_cobol_find_symbol
    Symbols matching "broken", best matches first (lines are 1-based):
    program BROKEN: broken.cob [L2-8]
    Covers all 2 COBOL programs of the workspace (copybooks are covered through the programs that include them). |}]

let%expect_test "problems of a file that is not open" =
  let projdir = make_projdir () in
  let write name text = ignore (Lsp_caching.write ~projdir name text) in
  write Lsp_caching.layout.project_config_filename "";
  write "payroll.cob" prog;
  write "broken.cob" broken;
  write "rec.cpy" "       01 REC PIC X.\n";
  let server = Lsp_caching.(open_doc (server ()) ~projdir "payroll.cob") in
  let problems ?open_files server name =
    let server =
      call ?open_files ~with_editor:(open_files <> Some true) server
        "superbol_cobol_diagnostics" [file projdir name] in
    (* Only show the output of the tool, without messages of the server. *)
    let output = [%expect.output] in
    let start = Str.search_forward (Str.regexp_string "###") output 0 in
    print_string @@
    Str.global_replace (Str.regexp_string projdir) "__rootdir__" @@
    Str.string_after output start;
    server
  in
  (* Never analyzed, and the tool may not open it. *)
  let server = problems server "broken.cob" in
  [%expect {|
    ### superbol_cobol_diagnostics (error)
    SuperBOL has not analyzed broken.cob in its current state, so its problems are unknown.  Opening it in the editor analyzes it. |}];
  let server = problems ~open_files:true server "broken.cob" in
  [%expect {|
    ### superbol_cobol_diagnostics
    SuperBOL reports 1 error and 0 warnings in broken.cob (lines and columns are 1-based):
    broken.cob:6:20: error: Invalid syntax
    broken.cob:6:20: hint: Missing <picture character string> . |}];
  (* Its diagnostics are now cached. *)
  let server = problems server "broken.cob" in
  [%expect {|
    ### superbol_cobol_diagnostics
    SuperBOL reports 1 error and 0 warnings in broken.cob (lines and columns are 1-based):
    broken.cob:6:20: error: Invalid syntax
    broken.cob:6:20: hint: Missing <picture character string> . |}];
  (* They are out-dated once the file changes. *)
  write "broken.cob" prog;
  let server = problems server "broken.cob" in
  [%expect {|
    ### superbol_cobol_diagnostics (error)
    SuperBOL has not analyzed broken.cob in its current state, so its problems are unknown.  Opening it in the editor analyzes it. |}];
  let server = problems ~open_files:true server "broken.cob" in
  [%expect {|
    ### superbol_cobol_diagnostics
    SuperBOL reports no problems in broken.cob. |}];
  let server = problems ~open_files:true server "rec.cpy" in
  [%expect {|
    ### superbol_cobol_diagnostics
    SuperBOL reports no problems in rec.cpy.
    This file is a copybook: SuperBOL only checks it as part of the analyzed programs that include it.
    Covers all 2 COBOL programs of the workspace (copybooks are covered through the programs that include them). |}];
  let _server = problems ~open_files:true server "missing.cob" in
  [%expect {|
    ### superbol_cobol_diagnostics (error)
    There is no file __rootdir__/missing.cob. |}]

let%expect_test "settings that could not be applied" =
  let projdir = make_projdir () in
  let write name text = ignore (Lsp_caching.write ~projdir name text) in
  let config = Lsp_caching.layout.project_config_filename in
  write config "[cobol]\nsource-format = \"bogus\"\n";
  write "payroll.cob" prog;
  let server = Lsp_caching.(open_doc (server ()) ~projdir "payroll.cob") in
  let call server name arguments =
    let server = call server name arguments in
    let output = [%expect.output] in
    let start = Str.search_forward (Str.regexp_string "###") output 0 in
    (* Without the directories where dialects are searched. *)
    print_string @@
    Str.global_replace (Str.regexp " (search path: [^)]*)") "" @@
    Str.global_replace (Str.regexp_string projdir) "__rootdir__" @@
    Str.string_after output start;
    server
  in
  let problems server =
    call server "superbol_cobol_diagnostics" [file projdir "payroll.cob"] in
  let server = problems server in
  [%expect {|
    ### superbol_cobol_diagnostics
    Warning: SuperBOL could not apply the settings in __rootdir__/superbol.toml, and uses default settings instead, including for the dialect, the source format, and copybooks.  Results may be wrong until the user fixes this.  Cause: Unknown reference source-format: `bogus'
    SuperBOL reports no problems in payroll.cob. |}];
  let server = call server "superbol_cobol_project_settings" [] in
  [%expect {|
    ### superbol_cobol_project_settings
    Warning: SuperBOL could not apply the settings in __rootdir__/superbol.toml, and uses default settings instead, including for the dialect, the source format, and copybooks.  Results may be wrong until the user fixes this.  Cause: Unknown reference source-format: `bogus'
    SuperBOL settings of the project that holds __rootdir__:
    cobol.dialect: "default"
    cobol.sourceFormat: "auto"
    cobol.sourceFormatByExtension: {}
    cobol.copybooks: [{"dir":"."}]
    cobol.copyexts: ["cpy","cbl","cob"]
    cobol.excludeDirs: ["_build","_opam","node_modules"]
    cobol.mfComment: false |}];
  let project = LSP.Project.SET.choose server.projects in
  (* Fixed, then broken again: the last valid settings remain. *)
  write config "[cobol]\nsource-format = \"fixed\"\n";
  ignore (LSP.Project.reload_project_config project);
  let server = problems server in
  [%expect {|
    ### superbol_cobol_diagnostics
    SuperBOL reports no problems in payroll.cob. |}];
  let saves_project () =
    ignore [%expect.output];
    LSP.Server.save_project_caches server;
    let output = [%expect.output] in
    match Str.search_forward (Str.regexp_string "Wrote cache") output 0 with
    | _ -> true
    | exception Not_found -> false
  in
  Printf.printf "saved: %b" (saves_project ());
  [%expect {| saved: true |}];
  write config "[cobol]\ndialect = \"nope\"\n";
  ignore (LSP.Project.reload_project_config project);
  Printf.printf "saved: %b" (saves_project ());
  [%expect {| saved: false |}];
  let server = problems server in
  [%expect {|
    ### superbol_cobol_diagnostics
    Warning: SuperBOL could not apply the settings in __rootdir__/superbol.toml, and uses the last valid ones instead.  Results may be wrong until the user fixes this.  Cause: Configuration file `nope.conf' not found
    SuperBOL reports no problems in payroll.cob. |}];
  write config "";
  ignore (LSP.Project.reload_project_config project);
  (* From the client. *)
  let update settings =
    ignore (LSP.Project.update_project_config settings project) in
  update ["dialect", `String "nope"; "mfComment", `String "yes"];
  let server = problems server in
  [%expect {|
    ### superbol_cobol_diagnostics
    Warning: SuperBOL could not apply setting `superbol.cobol.mfComment` for __rootdir__, and uses its last valid value, or the default one, instead.  Results may be wrong until the user fixes this.  Cause: Invalid value: "yes"
    Warning: SuperBOL could not apply setting `superbol.cobol.dialect` for __rootdir__, and uses its last valid value, or the default one, instead.  Results may be wrong until the user fixes this.  Cause: Configuration file `nope.conf' not found
    SuperBOL reports no problems in payroll.cob. |}];
  update ["dialect", `String "default"];
  let _server = problems server in
  [%expect {|
    ### superbol_cobol_diagnostics
    SuperBOL reports no problems in payroll.cob. |}]

let%expect_test "definitions without editor" =
  List.iter begin fun TOOLS.Types.{ name; input_schema; _ } ->
    Printf.printf "%s: %s\n" name
      (Yojson.Safe.to_string @@ Yojson.Safe.Util.member "required" input_schema)
  end (TOOLS.definitions ~with_editor:false ());
  [%expect {|
    superbol_cobol_outline: ["filePath"]
    superbol_cobol_find_symbol: ["query"]
    superbol_cobol_diagnostics: null
    superbol_cobol_project_settings: null |}]

(* A tool given by an extension, that greets whom it is told to. *)
let greet : TOOLS.Types.implementation =
  {
    definition = begin fun ~with_editor ->
      {
        name = "test_greet";
        display_name = "Greet";
        reference_name = "greet";
        icon = "$(smiley)";
        user_description = "Greets someone.";
        model_description =
          if with_editor then "Greets someone, in the editor."
          else "Greets someone.";
        input_schema =
          TOOLS.Tool.schema ~required:["who"]
            ["who", "string", "Whom to greet."];
      }
    end;
    run = begin fun _env arguments ->
      match TOOLS.Tool.string_arg "who" arguments with
      | Some who -> "Hello, " ^ who ^ "!"
      | None -> TOOLS.Tool.fail "Whom should I greet?"
    end;
  }

let%expect_test "tools of extensions" =
  let extensions = TOOLS.Types.{ additional_tools = [greet] } in
  List.iter begin fun TOOLS.Types.{ name; model_description; _ } ->
    if name = "test_greet" then print_endline model_description
  end (TOOLS.definitions ~extensions ~with_editor:false ());
  Printf.printf "%d tools, %d without extensions\n"
    (List.length @@ TOOLS.definitions ~extensions ~with_editor:true ())
    (List.length @@ TOOLS.definitions ~with_editor:true ());
  let { end_with_postproc; _ }, server = make_lsp_project () in
  let server = call ~extensions server "test_greet" ["who", `String "COBOL"] in
  let server = call ~extensions server "test_greet" [] in
  let _server = call server "test_greet" ["who", `String "COBOL"] in
  end_with_postproc [%expect.output];
  [%expect {|
    Greets someone.
    5 tools, 4 without extensions
    ### test_greet
    Hello, COBOL!
    ### test_greet (error)
    Whom should I greet?
    ### test_greet (error)
    Unknown tool: test_greet |}]
