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


(** Types of tools for language models: their definitions, their inputs and
    outputs, and their implementations. *)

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

(** Arguments of a tool, as described by its input schema. *)
type arguments = (string * Yojson.Safe.t) list

(** Raised with a message for the language model, on invalid inputs or when
    the tool cannot give a result. *)
exception Tool_error of string

(** Implementation of a tool: its definition, and [run registry arguments]
    that gives its output, as text for language models.  [run] raises
    {!Tool_error} with a message for the language model when its arguments are
    invalid, or when it cannot give a result. *)
type implementation =
  {
    definition: tool;
    run: Cobol_lsp.Server.t -> arguments -> string;
  }

(** Tools that extension libraries give. *)
type extensions =
  {
    additional_tools: implementation list;
    (** after the built-in tools, that take precedence over those of the same
        name *)
  }
