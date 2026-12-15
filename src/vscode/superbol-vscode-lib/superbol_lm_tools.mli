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

(** Tools that language models may invoke, e.g. in agent mode.  Every tool
    registered here must be declared in the [languageModelTools] contribution
    point of the extension manifest, with the same name.  The LSP server
    implements them (see the [superbol/callTool] request). *)

(** Names of the tools. *)

val outline_tool_name: string
val find_symbol_tool_name: string
val diagnostics_tool_name: string
val project_settings_tool_name: string

(** {2 Tools of extensions} *)

(** How a tool gets the file it works on. *)
type file_requirement =
  | No_file                                  (** none, or the one it is given *)
  | Default_to_active_editor       (** the one it is given, or the active one *)
  | Open_file        (** same as above, opened so that the server analyzes it *)

(** A tool to register.  The LSP server must implement it (e.g. as one of the
    [additional_tools] of an extension of [Cobol_lm_tools]), and the manifest
    declare it.  [invocation_message input] is the message shown while it runs
    on [input]. *)
type tool =
  {
    name: string;
    file: file_requirement;
    invocation_message: Ojs.t -> string;
  }

(** [input_string field input] is the string [field] of [input], if any. *)
val input_string: string -> Ojs.t -> string option

(** [file_or_editor input] names the file that a tool works on: the base name
    of the ["filePath"] of [input], or "the active editor". *)
val file_or_editor: Ojs.t -> string

(** {2 Registration} *)

(** [register ?additional_tools instance] registers every tool, built-in or in
    [additional_tools] (but for those named as built-in ones), unless the
    editor lacks the corresponding API. *)
val register: ?additional_tools: tool list -> Superbol_instance.t -> unit
