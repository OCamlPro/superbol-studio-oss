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

(** Tool [superbol_cobol_find_symbol] ([#cobolSymbol] in prompts): search
    of the symbols of the workspace. *)

open Lsp.Types
open Lm_tools_types

module LSP = Cobol_lsp

(* See [Workspace_symbols] for the kinds of symbols. *)
let describe_symbol_kind (s: SymbolInformation.t) =
  match s.kind, s.containerName with
  | Module, _ -> "program"
  | Namespace, _ -> "section"
  | Class, _ -> "class"
  | Method, _ -> "method"
  | Interface, _ -> "interface"
  | Function, Some _ -> "paragraph"
  | Function, None -> "function"
  | (Field | Variable), _ -> "data item"
  | Constant, _ -> "constant"
  | EnumMember, _ -> "condition-name"
  | _ -> "symbol"

let default_symbol_limit = 50

let find_symbol ({ registry; _ } as env) args =
  let query = match Tool.string_arg "query" args with
    | None | Some "" -> Tool.fail "No query was given."
    | Some q -> q
  in
  let limit =
    Option.value ~default:default_symbol_limit (Tool.int_arg "limit" args) |>
    max 1
  in
  Tool.with_coverage env @@
  match LSP.Server.workspace_symbols registry ~query ~limit:(limit + 1) with
  | [] ->
      Fmt.str "No symbol matches %S.\n" query
  | symbols ->
      let buf = Buffer.create 4096 in
      let ppf = Fmt.with_buffer buf in
      Fmt.pf ppf "Symbols matching %S, best matches first (lines are 1-based):\
                  @\n" query;
      List.iteri begin fun i (s: SymbolInformation.t) ->
        if i < limit then
          Fmt.pf ppf "%s %s%a: %s %a@\n" (describe_symbol_kind s) s.name
            Fmt.(option (any " (in " ++ string ++ any ")")) s.containerName
            (Tool.display_path registry s.location.uri)
            Tool.pp_lines (Tool.range_lines s.location.range)
      end symbols;
      if List.length symbols > limit then
        Fmt.pf ppf "... more matches omitted; refine the query, or raise \
                    `limit`.@\n";
      Fmt.flush ppf ();
      Buffer.contents buf

let definition ~with_editor:_ =
  {
    name = "superbol_cobol_find_symbol";
    display_name = "Find COBOL Symbol";
    reference_name = "cobolSymbol";
    icon = "$(symbol-field)";
    user_description = "Find COBOL programs, sections, paragraphs, and data \
                        items by name, across the workspace.";
    model_description = "Search the COBOL symbols of the workspace by name: \
                         programs, sections, paragraphs, data items, \
                         condition-names (level 88), and constants.  Returns, \
                         best matches first, the kind of each symbol, its \
                         name, its enclosing program or section, and its file \
                         and 1-based line range.  Use it to find which file \
                         defines a program or paragraph, e.g. the target of a \
                         CALL or PERFORM, instead of searching files.  Matching \
                         ignores case and treats `-` and `_` alike, and the \
                         letters of the query only need to appear in order \
                         (e.g. `CALCTX` matches `CALC-TAX`).  Only files that \
                         are open or that SuperBOL has already analyzed are \
                         searched; the output tells how many of the programs \
                         of the workspace that is.";
    input_schema = Tool.schema ~required:["query"] [
        "query", "string",
        "Name, or part of a name, of the symbols to look for.";
        "limit", "integer",
        "Maximum number of results (50 by default).";
      ];
  }

let tool = { definition; run = find_symbol }
