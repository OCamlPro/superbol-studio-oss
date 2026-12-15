(**************************************************************************)
(*                                                                        *)
(*                        SuperBOL OSS Studio                             *)
(*                                                                        *)
(*                                                                        *)
(*  Copyright (c) 2026 OCamlPro SAS                                       *)
(*                                                                        *)
(*  All rights reserved.                                                  *)
(*  This source code is licensed under the MIT license found in the       *)
(*  LICENSE.md file in the root directory of this source tree.            *)
(*                                                                        *)
(*                                                                        *)
(**************************************************************************)

open Promise.Syntax

(* Tools are implemented by the LSP server (see [Cobol_lm_tools]), that also
   gives their declarations in the manifest: the extension only registers
   them, resolves the files they work on, and forwards their calls.  Other
   tools may be registered, e.g. those of extensions of [Cobol_lm_tools]. *)

let outline_tool_name = "superbol_cobol_outline"
let find_symbol_tool_name = "superbol_cobol_find_symbol"
let diagnostics_tool_name = "superbol_cobol_diagnostics"
let project_settings_tool_name = "superbol_cobol_project_settings"

let file_path_field = "filePath"

(* --- Inputs --- *)

let input_fields input =
  match Jsonoo.t_of_js input |> Jsonoo.Decode.(dict id) with
  | fields -> fields
  | exception Jsonoo.Decode_error _ -> Hashtbl.create 1

let input_string name input =
  match Hashtbl.find_opt (input_fields input) name with
  | Some json -> (try Some (Jsonoo.Decode.string json)
                  with Jsonoo.Decode_error _ -> None)
  | None -> None

type file_requirement =
  | No_file
  | Default_to_active_editor
  | Open_file

(** A tool to register, with how it gets its file, and the message shown while
    it runs. *)
type tool =
  {
    name: string;
    file: file_requirement;
    invocation_message: Ojs.t -> string;
  }

(** Resolves a path given by a language model, which should be absolute, but
    may be relative to the (single) workspace folder.  Only needed to open
    files: the server resolves the paths it is given. *)
let resolve_path path =
  if not (Filename.is_relative path)
  then Ok (Vscode.Uri.file path)
  else match Vscode.Workspace.workspaceFolders () with
    | [folder] ->
        Ok (Vscode.Uri.joinPath (Vscode.WorkspaceFolder.uri folder)
              ~pathSegments:[path])
    | _ ->
        Error (Printf.sprintf "%S is not an absolute path." path)

let open_cobol_document uri : (unit, string) result Promise.t =
  Promise.catch
    ~rejected:(fun _ ->
        Promise.return @@ Error (Printf.sprintf "Unable to open %s."
                                   (Vscode.Uri.fsPath uri)))
    (let+ doc = Vscode.Workspace.openTextDocument (`Uri uri) in
     match Vscode.TextDocument.languageId doc with
     | "cobol" ->
         Ok ()
     | lang ->
         Error (Printf.sprintf "%s is not a COBOL source file (language: %s)."
                  (Vscode.Uri.fsPath uri) lang))

(** Arguments to send to the server: those of the language model, with the
    file of the active editor for tools that default to it, and with the
    absolute path of the file for tools that need it open. *)
let arguments ~file input : (Jsonoo.t, string) result Promise.t =
  let fields = input_fields input in
  let encode () = Jsonoo.Encode.dict Fun.id fields in
  let set_file uri =
    Hashtbl.replace fields file_path_field
      (Jsonoo.Encode.string (Vscode.Uri.fsPath uri))
  in
  let given_path = input_string file_path_field input in
  match file, given_path with
  | No_file, _ | Default_to_active_editor, Some _ ->
      Promise.return (Ok (encode ()))
  | Default_to_active_editor, None ->
      Option.iter set_file (Superbol_instance.current_document_uri ());
      Promise.return (Ok (encode ()))
  | Open_file, _ ->
      match
        match given_path with
        | Some path -> Result.map Option.some (resolve_path path)
        | None -> Ok (Superbol_instance.current_document_uri ())
      with
      | Error msg ->
          Promise.return (Error msg)
      | Ok None ->
          Promise.return (Error "No file was given, and no editor is active.")
      | Ok (Some uri) ->
          (* The server only analyzes the documents it was sent. *)
          open_cobol_document uri >>|
          Result.map (fun () -> set_file uri; encode ())

(* --- Calls --- *)

let error_message err =
  match Ojs.get_prop_ascii (Promise.error_to_js err) "message" with
  | m when Ojs.type_of m = "string" -> Ojs.string_of_js m
  | _ | exception _ -> "unknown error"

let call_tool instance ~name ~file input : string Promise.t =
  arguments ~file input >>= function
  | Error msg ->
      Promise.return msg
  | Ok arguments ->
      let data = Jsonoo.Encode.(object_ ["name", string name;
                                         "arguments", arguments]) in
      Promise.catch
        ~rejected:(fun err ->
            Promise.return @@
            Error ("The language server failed to answer: " ^
                   error_message err))
        (Superbol_instance.lsp_request instance ~meth:"superbol/callTool"
           ~data >>| Result.map_error Superbol_printer.show_error)
      >>| function
      | Ok json ->
          (try Jsonoo.Decode.(field "text" string) json
           with Jsonoo.Decode_error msg ->
             "Invalid answer from the language server: " ^ msg)
      | Error msg ->
          msg

(* --- Registration --- *)

let file_or_editor input =
  match input_string file_path_field input with
  | Some path -> Filename.basename path
  | None -> "the active editor"

(** Built-in tools. *)
let builtin_tools : tool list =
  [
    { name = outline_tool_name; file = Open_file;
      invocation_message =
        (fun i -> "Outlining " ^ file_or_editor i) };
    { name = find_symbol_tool_name; file = No_file;
      invocation_message =
        (fun i -> match input_string "query" i with
           | Some q -> Printf.sprintf "Searching COBOL symbols for %S" q
           | None -> "Searching COBOL symbols") };
    { name = diagnostics_tool_name; file = No_file;
      invocation_message =
        (fun i -> match input_string file_path_field i with
           | Some path -> "Listing problems in " ^ Filename.basename path
           | None -> "Listing COBOL problems") };
    { name = project_settings_tool_name; file = Default_to_active_editor;
      invocation_message =
        (fun _ -> "Reading SuperBOL project settings") };
  ]

let tool instance ~name ~file ~invocation_message =
  Vscode.LanguageModelTool.create ()
    ~prepareInvocation:begin fun ~options ~token:_ ->
      let input =
        Vscode.LanguageModelToolInvocationPrepareOptions.input options in
      `Value (Some (Vscode.PreparedToolInvocation.create ()
                     ~invocationMessage:(`String (invocation_message input))))
    end
    ~invoke:begin fun ~options ~token:_ ->
      let input = Vscode.LanguageModelToolInvocationOptions.input options in
      `Promise (call_tool instance ~name ~file input >>| fun text ->
                Some (Vscode.LanguageModelToolResult.of_text text))
    end

let register ?(additional_tools = []) instance =
  let builtin_names = List.map (fun { name; _ } -> name) builtin_tools in
  let additional_tools =
    List.filter (fun { name; _ } -> not (List.mem name builtin_names))
      additional_tools
  in
  if Vscode.Lm.tools_available () then
    List.iter begin fun { name; file; invocation_message } ->
      Superbol_instance.subscribe_disposable instance @@
      Vscode.Lm.registerTool ~name
        ~tool:(tool instance ~name ~file ~invocation_message)
    end (builtin_tools @ additional_tools)
