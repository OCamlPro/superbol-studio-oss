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

(** Tools for language models (e.g. AI agents), built on what the language
    server knows of the workspace.  Clients expose them, e.g. as language model
    tools in VS Code, or through an MCP server.  Extension libraries may add
    tools (see {!Types.extensions}). *)

(** Types of tools. *)
module Types = Lm_tools_types

(** Helpers shared by tools, also for extension libraries to define their
    own. *)
module Tool = Tool

open Types

(** {2 Extensions} *)

(** No additional tools. *)
val default_extensions: extensions

(** {2 Tools} *)

(** Every tool, built-in or from [extensions].  Unless [with_editor] holds,
    descriptions do not mention an editor, and tools that work on a file
    require its path. *)
val definitions
  : ?extensions: extensions
  -> with_editor: bool
  -> unit
  -> tool list

(** [call ?extensions ?open_files ?with_editor registry ~name ~arguments] runs
    the tool [name] with [arguments], and gives the resulting server, which may
    have loaded projects.  Tools that work on a file need it to be open, unless
    [open_files] holds (default [false]): they then open it from disk, and
    close it once done.  [with_editor] (default [true]) is as in
    {!definitions}, and also bears on the advice outputs give. *)
val call
  : ?extensions: extensions
  -> ?open_files: bool
  -> ?with_editor: bool
  -> Cobol_lsp.Server.t
  -> name: string
  -> arguments: (string * Yojson.Safe.t) list
  -> result * Cobol_lsp.Server.t

(** {2 Requests of language servers} *)

(** [request_handler ?extensions ()] handles [superbol/callTool] requests, by
    which clients such as the VS Code extension run tools.  Params: [{ "name":
    tool, "arguments": { ... } }]; reply: [{ "text": text, "isError": bool }],
    as {!call} gives them with default options. *)
val request_handler
  : ?extensions: extensions
  -> unit
  -> Cobol_lsp.Request.TYPES.alternate_handler

(** [extend ?extensions lsp_extensions] adds [request_handler ?extensions ()]
    to the handlers of [lsp_extensions], after those it already has. *)
val extend
  : ?extensions: extensions
  -> Cobol_lsp.extensions
  -> Cobol_lsp.extensions
