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


(** Types of tools for language models: their definitions, the environment
    they run in, their inputs and outputs, and their implementations. *)

(** Definition of a tool, as clients expose it. *)
type tool =
  {
    name: string;                                 (** unique name of the tool *)
    display_name: string;
    reference_name: string;               (** to refer to the tool in prompts *)
    icon: string;                         (** product icon, e.g. [$(warning)] *)
    user_description: string;             (** description for users *)
    model_description: string;            (** description for models *)
    input_schema: Yojson.Safe.t;          (** JSON schema of an object *)
  }

(** Output of a tool. *)
type result =
  {
    text: string;
    is_error: bool;        (** whether [text] explains why there is no result *)
  }

(** What tools work with.  [opened] are the documents the tool opened, to be
    closed once it is done.  [with_editor] tells whether the tool runs for an
    editor, which bears on the advice given to the language model. *)
type env =
  {
    mutable registry: Cobol_lsp.Server.t;
    open_files: bool;
    with_editor: bool;
    mutable opened: Lsp.Uri.t list;
  }

(** Arguments of a tool, as described by its input schema. *)
type arguments = (string * Yojson.Safe.t) list

(** Raised with a message for the language model, on invalid inputs or when
    the tool cannot give a result. *)
exception Tool_error of string

(** Implementation of a tool.  [definition ~with_editor] gives its definition,
    whose descriptions do not refer to an editor unless [with_editor] holds.
    [run env arguments] gives its output, as text for language models; it
    raises {!Tool_error} with a message for the language model when its
    arguments are invalid, or when it cannot give a result. *)
type implementation =
  {
    definition: with_editor: bool -> tool;
    run: env -> arguments -> string;
  }

(** Tools that extension libraries give. *)
type extensions =
  {
    additional_tools: implementation list;
    (** after the built-in tools, that take precedence over those of the same
        name *)
  }
