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

(** A session with the MCP server of [superbol-free mcp]. *)

open Lsp_testing

open Ez_file.FileString.OP

module JSON = Yojson.Safe.Util

let prog = {cobol|
       IDENTIFICATION DIVISION.
       PROGRAM-ID. PAYROLL.
       PROCEDURE DIVISION.
       MAIN-PARA.
           PERFORM CALC-TAX
           STOP RUN.
       CALC-TAX.
           DISPLAY "TAX".
|cobol}

(** Feeds each line to [server], and prints the text of results, or the
    replies themselves. *)
let session server lines =
  List.iter begin fun line ->
    let packet = Jsonrpc.Packet.t_of_yojson (Yojson.Safe.from_string line) in
    match Ez_mcp.Server.handle_packet server packet with
    | Some (Response { result = Ok json; _ }) ->
        begin match JSON.member "content" json, JSON.member "tools" json with
          | _, _ when JSON.member "protocolVersion" json <> `Null ->
              Printf.printf "initialized: %s, %s\n"
                (JSON.to_string @@ JSON.member "protocolVersion" json)
                (JSON.to_string @@ JSON.member "name" @@
                 JSON.member "serverInfo" json)
          | `List (text :: _), _ ->
              Printf.printf "%s%s\n"
                (if JSON.member "isError" json = `Bool true
                 then "(error) " else "")
                (JSON.to_string @@ JSON.member "text" text)
          | _, `List tools ->
              List.iter (fun t ->
                  Printf.printf "tool %s, requires %s\n"
                    (JSON.to_string @@ JSON.member "name" t)
                    (Yojson.Safe.to_string @@
                     JSON.member "required" @@
                     JSON.member "inputSchema" t)) tools
          | _ ->
              print_endline (Yojson.Safe.to_string json)
        end
    | Some reply ->
        print_endline @@ Yojson.Safe.to_string @@
        Jsonrpc.Packet.yojson_of_t reply
    | None ->
        ()
  end lines

let%expect_test "mcp session" =
  let { end_with_postproc; projdir }, _ = make_lsp_project () in
  Ez_file.V1.EzFile.write_file (Filename.concat projdir "payroll.cob") prog;
  Cobol_lsp.IO.set_output (Messages_to Format.std_formatter);
  Fun.protect ~finally:(fun () -> Cobol_lsp.IO.set_output Client) begin fun () ->
    let server =
      Superbol_free_lib.Command_mcp.mcp_server ~workspace:projdir
        ~log:print_endline
        { enable_caching = false; force_syntax_diagnostics = true;
          storage_directory = None }
    in
    let call id name args =
      Printf.sprintf {|{"jsonrpc":"2.0","id":%d,"method":"tools/call","params":{"name":"%s","arguments":%s}}|}
        id name args
    in
    let file = Printf.sprintf {|{"filePath":"%s/payroll.cob"}|} projdir in
    session server [
      {|{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"2025-06-18","capabilities":{},"clientInfo":{"name":"test","version":"0"}}}|};
      {|{"jsonrpc":"2.0","method":"notifications/initialized"}|};
      {|{"jsonrpc":"2.0","id":2,"method":"tools/list"}|};
      call 3 "superbol_cobol_outline" file;
      call 4 "superbol_cobol_outline" "{}";
    ]
  end;
  end_with_postproc [%expect.output];
  [%expect {|
    initialized: 2025-06-18, superbol
    tool superbol_cobol_outline, requires ["filePath"]
    tool superbol_cobol_find_symbol, requires ["query"]
    tool superbol_cobol_diagnostics, requires null
    tool superbol_cobol_project_settings, requires null
    Outline of payroll.cob (lines are 1-based; indentation shows nesting):
    PROGRAM-ID. PAYROLL  [L2-9]
      PROCEDURE DIVISION  [L4-9]
        MAIN-PARA  [L5-7]
        CALC-TAX  [L8-9]
    (error) No file was given (`filePath`). |}]

let%expect_test "changes to the configuration file in a session" =
  let { end_with_postproc; projdir }, _ = make_lsp_project () in
  let path name = projdir // name in            (* no backslash in JSON *)
  let write name = Ez_file.V1.EzFile.write_file (path name) in
  write "payroll.cob" prog;
  Sys.remove (path "superbol.toml");
  (* Messages of the LSP server are not shown. *)
  Cobol_lsp.IO.set_output (Messages_to (Format.make_formatter
                                          (fun _ _ _ -> ()) ignore));
  Fun.protect ~finally:(fun () -> Cobol_lsp.IO.set_output Client) begin fun () ->
    let server =
      Superbol_free_lib.Command_mcp.mcp_server ~workspace:projdir
        ~client_cobol_settings:["sourceFormat", `String "fixed";
                                "mfComment", `String "yes"]
        ~log:print_endline
        { enable_caching = false; force_syntax_diagnostics = true;
          storage_directory = None }
    in
    let show step =
      Printf.printf "--- %s\n" step;
      session server [
        {|{"jsonrpc":"2.0","id":1,"method":"tools/call","params":{"name":"superbol_cobol_project_settings","arguments":{}}}|};
      ]
    in
    session server [
      {|{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"2025-06-18","capabilities":{},"clientInfo":{"name":"test","version":"0"}}}|};
      {|{"jsonrpc":"2.0","method":"notifications/initialized"}|};
      Printf.sprintf {|{"jsonrpc":"2.0","id":2,"method":"tools/call","params":{"name":"superbol_cobol_outline","arguments":{"filePath":"%s","maxDepth":1}}}|}
        (path "payroll.cob");
    ];
    show "client settings";
    write "superbol.toml" "[cobol]\nsource-format = \"free\"\n";
    show "created";
    write "superbol.toml" "[cobol]\nsource-format = \"bogus\"\n";
    show "invalid setting";
    show "still invalid";
    write "superbol.toml" "[cobol\n";
    show "invalid file";
    write "superbol.toml" "[cobol]\nsource-format = \"cobolx\"\n";
    show "repaired";
    Sys.remove (path "superbol.toml");
    show "deleted";
  end;
  end_with_postproc [%expect.output];
  [%expect {|
    initialized: 2025-06-18, superbol
    Warning: SuperBOL could not apply setting `superbol.cobol.mfComment` for __rootdir__, and uses its last valid value, or the default one, instead.  Results may be wrong until the user fixes this (changing the client settings of this MCP server takes a restart).  Cause: Invalid value: "yes"
    Outline of payroll.cob (lines are 1-based; indentation shows nesting):
    PROGRAM-ID. PAYROLL  [L2-9]  (3 nested symbols hidden)
    --- client settings
    Warning: SuperBOL could not apply setting `superbol.cobol.mfComment` for __rootdir__, and uses its last valid value, or the default one, instead.  Results may be wrong until the user fixes this (changing the client settings of this MCP server takes a restart).  Cause: Invalid value: "yes"
    SuperBOL settings of the project that holds __rootdir__:
    cobol.dialect: "default"
    cobol.sourceFormat: "fixed"
    cobol.sourceFormatByExtension: {}
    cobol.copybooks: [{"dir":"."}]
    cobol.copyexts: ["cpy","cbl","cob"]
    cobol.excludeDirs: ["_build","_opam","node_modules"]
    cobol.mfComment: false
    --- created
    SuperBOL settings of the project that holds __rootdir__:
    cobol.dialect: "default"
    cobol.sourceFormat: "free"
    cobol.sourceFormatByExtension: {}
    cobol.copybooks: [{"dir":"."}]
    cobol.copyexts: ["cpy","cbl","cob"]
    cobol.excludeDirs: ["_build","_opam","node_modules"]
    cobol.mfComment: false
    --- invalid setting
    Warning: SuperBOL could not apply the settings in __rootdir__/superbol.toml, and uses the last valid ones instead.  Results may be wrong until the user fixes this.  Cause: Unknown reference source-format: `bogus'
    SuperBOL settings of the project that holds __rootdir__:
    cobol.dialect: "default"
    cobol.sourceFormat: "free"
    cobol.sourceFormatByExtension: {}
    cobol.copybooks: [{"dir":"."}]
    cobol.copyexts: ["cpy","cbl","cob"]
    cobol.excludeDirs: ["_build","_opam","node_modules"]
    cobol.mfComment: false
    --- still invalid
    Warning: SuperBOL could not apply the settings in __rootdir__/superbol.toml, and uses the last valid ones instead.  Results may be wrong until the user fixes this.  Cause: Unknown reference source-format: `bogus'
    SuperBOL settings of the project that holds __rootdir__:
    cobol.dialect: "default"
    cobol.sourceFormat: "free"
    cobol.sourceFormatByExtension: {}
    cobol.copybooks: [{"dir":"."}]
    cobol.copyexts: ["cpy","cbl","cob"]
    cobol.excludeDirs: ["_build","_opam","node_modules"]
    cobol.mfComment: false
    --- invalid file
    Warning: SuperBOL could not apply the settings in __rootdir__/superbol.toml, and uses the last valid ones instead.  Results may be wrong until the user fixes this.  Cause: File "__rootdir__/superbol.toml", line 1-2, characters 6-0: Parse error
    SuperBOL settings of the project that holds __rootdir__:
    cobol.dialect: "default"
    cobol.sourceFormat: "free"
    cobol.sourceFormatByExtension: {}
    cobol.copybooks: [{"dir":"."}]
    cobol.copyexts: ["cpy","cbl","cob"]
    cobol.excludeDirs: ["_build","_opam","node_modules"]
    cobol.mfComment: false
    --- repaired
    SuperBOL settings of the project that holds __rootdir__:
    cobol.dialect: "default"
    cobol.sourceFormat: "cobolx"
    cobol.sourceFormatByExtension: {}
    cobol.copybooks: [{"dir":"."}]
    cobol.copyexts: ["cpy","cbl","cob"]
    cobol.excludeDirs: ["_build","_opam","node_modules"]
    cobol.mfComment: false
    --- deleted
    Warning: SuperBOL could not apply setting `superbol.cobol.mfComment` for __rootdir__, and uses its last valid value, or the default one, instead.  Results may be wrong until the user fixes this (changing the client settings of this MCP server takes a restart).  Cause: Invalid value: "yes"
    SuperBOL settings of the project that holds __rootdir__:
    cobol.dialect: "default"
    cobol.sourceFormat: "fixed"
    cobol.sourceFormatByExtension: {}
    cobol.copybooks: [{"dir":"."}]
    cobol.copyexts: ["cpy","cbl","cob"]
    cobol.excludeDirs: ["_build","_opam","node_modules"]
    cobol.mfComment: false |}]
