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

(** Tools for language models (e.g. AI agents): what they are, and their
    outputs, as text meant for language models.  See the interface. *)

open Lm_tools_types

module Types = Lm_tools_types
module Tool = Tool

let default_extensions =
  {
    additional_tools = [];
  }

let builtin_tools = [
  Outline.tool;
  Symbol_search.tool;
  Problems.tool;
  Project_settings.tool;
]

let tools { additional_tools } =
  builtin_tools @ additional_tools

let definitions ?(extensions = default_extensions) () =
  List.map (fun { definition; _ } -> definition) (tools extensions)

let find_tool extensions name =
  List.find_opt (fun { definition; _ } -> definition.name = name)
    (tools extensions)

let call ?(extensions = default_extensions) registry ~name ~arguments =
  match find_tool extensions name with
  | None ->
      { text = Fmt.str "Unknown tool: %s" name; is_error = true }
  | Some { run; _ } ->
      match run registry arguments with
      | text ->
          { text; is_error = false }
      | exception Tool_error text ->
          { text; is_error = true }
      | exception (Jsonrpc.Response.Error.E { message; _ }) ->
          { text = message; is_error = true }
      | exception e ->
          Cobol_lsp.IO.log_error "Tool %s failed: %a" name Fmt.exn e;
          { text = Fmt.str "Internal error of tool %s." name; is_error = true }

(* --- Requests of language servers --- *)

(* Params: [{ "name": tool, "arguments": { ... } }]; reply: [{ "text": text,
   "isError": bool }]. *)
let handle_call_tool extensions registry params =
  let params = Jsonrpc.Structured.yojson_of_t params in
  match Yojson.Safe.Util.(to_string @@ member "name" params,
                          member "arguments" params) with
  | name, (`Assoc _ | `Null as arguments) ->
      let arguments = match arguments with `Assoc a -> a | _ -> [] in
      let { text; is_error } = call ~extensions registry ~name ~arguments in
      `Assoc ["text", `String text; "isError", `Bool is_error]
  | _ | exception Yojson.Safe.Util.Type_error _ ->
      Cobol_lsp.Error.invalid_params "param = %s (object with \"name\" and \
                                      \"arguments\" keys expected)"
        (Yojson.Safe.to_string params)

let request_handler ?(extensions = default_extensions) () =
  let h (type r) (request: r Lsp.Client_request.t) registry
    : (r * Cobol_lsp.Server.t, r Cobol_lsp.Server.error) Stdlib.result =
    match request with
    | UnknownRequest { meth = "superbol/callTool"; params = Some params } ->
        Ok (handle_call_tool extensions registry params, registry)
    | UnknownRequest { meth; _ } ->
        Error (Cobol_lsp.Server.UnknownRequest meth)
    | request ->
        Error (Cobol_lsp.Server.UnhandledRequest request)
  in
  Cobol_lsp.Request.TYPES.{ h }

let extend ?extensions (lsp_extensions: Cobol_lsp.extensions) =
  Cobol_lsp.{
    alternate_request_handers =
      lsp_extensions.alternate_request_handers @
      [request_handler ?extensions ()];
  }
