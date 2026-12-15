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

(** Tool [superbol_cobol_outline] ([#cobolOutline] in prompts): the
    structure of a COBOL source file. *)

open Lsp.Types
open Lm_tools_types

module LSP = Cobol_lsp

let rec count_symbols symbols =
  List.fold_left (fun n (s: DocumentSymbol.t) ->
      n + 1 + count_symbols (Option.value ~default:[] s.children)) 0 symbols

let outline registry args =
  let uri = Tool.required_file_uri registry args in
  let max_depth = Tool.int_arg "maxDepth" args in
  let doc, { Cobol_typeck.Outputs.ptree; _ } = Tool.checked_doc registry uri in
  let path = Tool.display_path registry uri in
  match LSP.Document_symbol.from_ptree_at ~uri:(LSP.Document.uri doc) ptree with
  | [] ->
      Fmt.str "No symbols found in %s." path
  | symbols ->
      let buf = Buffer.create 4096 in
      let ppf = Fmt.with_buffer buf in
      let lines = ref 0 and omitted = ref 0 in
      Fmt.pf ppf "Outline of %s (lines are 1-based; indentation shows \
                  nesting):@\n" path;
      let rec render depth (s: DocumentSymbol.t) =
        let children = Option.value ~default:[] s.children in
        if !lines >= Tool.max_output_lines then
          omitted := !omitted + 1 + count_symbols children
        else begin
          incr lines;
          Fmt.pf ppf "%s%s  %a" (String.make (2 * depth) ' ') s.name
            Tool.pp_lines (Tool.range_lines s.range);
          match max_depth, children with
          | Some d, (_ :: _) when depth + 1 >= d ->
              let n = count_symbols children in
              Fmt.pf ppf "  (%d nested %s hidden)@\n" n (Tool.plural n "symbol")
          | _ ->
              Fmt.pf ppf "@\n";
              List.iter (render (depth + 1)) children
        end
      in
      List.iter (render 0) symbols;
      if !omitted > 0 then
        Fmt.pf ppf "... %d more symbols omitted; use `maxDepth` for a \
                    shallower outline.@\n" !omitted;
      Fmt.flush ppf ();
      Buffer.contents buf

let definition =
  {
    name = "superbol_cobol_outline";
    display_name = "COBOL Outline";
    reference_name = "cobolOutline";
    icon = "$(list-tree)";
    user_description = "Outline of a COBOL program: its divisions, sections, \
                        paragraphs, and data items, with their line ranges.";
    model_description = "Get the structure of a COBOL source file, as computed \
                         by the SuperBOL language server: programs (and \
                         classes, methods, functions), divisions, sections, \
                         data items with their level numbers (01, 05, 77, 88, \
                         ...) and nesting, and procedure sections and \
                         paragraphs, each with its 1-based line range.  Use it \
                         to find your way in a COBOL program before reading \
                         parts of it, which is much cheaper than reading the \
                         whole file, as COBOL programs are often very \
                         long.  Data item types (PICTURE, USAGE) and statements \
                         are not included.";
    input_schema = Tool.schema [
        Tool.file_path_property ~default:"the file shown in the active editor";
        "maxDepth", "integer",
        "Maximum nesting depth of the symbols shown (programs are at depth 1, \
         divisions at depth 2, sections at depth 3); deeper symbols are \
         counted but not listed.  Use 3 or 4 for a quick overview of large \
         programs.";
      ];
  }

let tool = { definition; run = outline }
