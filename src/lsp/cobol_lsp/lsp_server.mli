(**************************************************************************)
(*                                                                        *)
(*                        SuperBOL OSS Studio                             *)
(*                                                                        *)
(*  Copyright (c) 2022-2023 OCamlPro SAS                                  *)
(*                                                                        *)
(* All rights reserved.                                                   *)
(* This source code is licensed under the GNU Affero General Public       *)
(* License version 3 found in the LICENSE.md file in the root directory   *)
(* of this source tree.                                                   *)
(*                                                                        *)
(**************************************************************************)

open Lsp_imports

module TYPES: sig

  type registry = private {
    projects: Lsp_project.SET.t;
    docs: Lsp_document.t URIMap.t;
    indirect_diags: Lsp_diagnostics.t URIMap.t;
    pending_tasks: pending_tasks;
    sub_state: sub_state;
    params: Lsp_types.params;
  }

  and sub_state
  and pending_tasks

  type state =
    | NotInitialized of Lsp_types.lsp_config
    | Initialized of Lsp_types.params
    | Running of registry
    | ShuttingDown
    | Exit of exit_status

  and exit_status = (unit, string) result

  type 'a error =
    | InvalidStatus of state
    | UnhandledRequest of 'a Lsp.Client_request.t
    | UnknownRequest of string

  exception Document_not_found of Lsp.Types.TextDocumentIdentifier.t

end
include module type of TYPES
  with type sub_state = TYPES.sub_state
   and type pending_tasks = TYPES.pending_tasks
   and type registry = TYPES.registry
   and type state = TYPES.state
   and type exit_status = TYPES.exit_status
   and type 'a error = 'a TYPES.error

type t = registry                                                    (* alias *)

val init
  : params: Lsp_types.params
  -> t

val on_change_workspace_folders
  : Lsp.Types.DidChangeWorkspaceFoldersParams.t -> t -> t

(** [refresh_project_configs registry] reloads the configuration files that
    changed, appeared, or disappeared since they were last loaded, as well as
    the settings that could not be applied.  For front-ends other than LSP
    clients, that do not notify about changed files: it assumes that client
    settings are given in the configuration of the server. *)
val refresh_project_configs
  : t -> t

(** Copybook detection is performed via project configuration (see
    {!Lsp_project.detect_copybook}). *)
val did_open
  : Lsp.Types.DidOpenTextDocumentParams.t -> t -> t

val did_change
  : Lsp.Types.DidChangeTextDocumentParams.t -> t -> t

(** Persists the document's cache, the file and what was parsed being known to
    agree at that point. *)
val did_save
  : Lsp.Types.DidSaveTextDocumentParams.t -> t -> t

val did_close
  : Lsp.Types.DidCloseTextDocumentParams.t -> t -> t

val find_document
  : Lsp.Types.TextDocumentIdentifier.t -> t -> Lsp_document.t

(** [publish_cached_diagnostics uris registry] publishes the cached diagnostics
    of the documents at [uris] that are not open, along with those they report
    for other documents (typically copybooks).  Returns the URIs of the
    documents whose diagnostics are not cached or are out-dated, or that belong
    to no known project. *)
val publish_cached_diagnostics
  : Lsp.Uri.t list -> t -> t * Lsp.Uri.t list

(** {2 Documents read from disk} *)

(** [open_from_disk ~uri registry] opens the document at [uri] as {!did_open}
    does, with the contents of the file, as read from disk and decoded as the
    client would send it.  For front-ends other than LSP clients, that have no
    contents to send.  May raise [Sys_error]. *)
val open_from_disk
  : uri:Lsp.Uri.t -> t -> t

(** {2 Queries} *)

(** [is_open_file registry filename] tells whether the file named [filename]
    is open, i.e. known from the contents the client sent. *)
val is_open_file
  : t -> string -> bool

(** [workspace_links registry] gives the links of the open documents, and of
    the source files of the projects whose links are cached (see
    {!Lsp_project_cache.workspace_links}), with their absolute names.  As with
    {!workspace_symbols}, files that are neither open nor analyzed are left
    out. *)
val workspace_links
  : t -> (string * Lsp_workspace_links.t) list

(** [workspace_coverage registry] counts the COBOL source files of the
    workspace that are not copybooks, and those of them that are analyzed: open
    documents, and files whose symbols are held in the cache of their project
    (see {!Lsp_project_cache.coverage}).  These are the files that
    {!workspace_symbols} searches.  Gives [None] if the configuration of some
    project is invalid. *)
val workspace_coverage
  : t -> Superbol_project.Cache_queries.coverage option

(** [workspace_symbols registry ~query ~limit] gives at most [limit] symbols
    that match [query], best matches first, from open documents and the caches
    of the projects (for files that are not open). *)
val workspace_symbols
  : t
  -> query: string
  -> limit: int
  -> Lsp.Types.SymbolInformation.t list

val jsonrpc_of_error
  : 'a error -> string -> Jsonrpc.Response.Error.t

val on_client_response
  : int -> Lsp.Import.Json.t -> t -> t

val on_client_error
  : int -> t -> t

val on_client_config_changes
  : ?changes:Yojson.Safe.t -> t -> t

val on_watched_file_changes
  : Lsp.Types.FileEvent.t list -> t -> t

val on_write_project_config_command
  : ?uri:Lsp.Uri.t -> t -> t

val get_project_config_command
  : Lsp.Uri.t -> t -> Yojson.Safe.t

(** Note: May only raise {!Jsonrpc.Response.Error.E} *)
val save_project_caches
  : t -> unit
