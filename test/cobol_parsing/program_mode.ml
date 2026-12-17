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

open Cobol_common.Srcloc.INFIX

let show_program_modes contents =
  let { result = Only ptree; _ }: _ Cobol_parser.Outputs.with_diags =
    Parser_testing.parse contents in
  let visitor = object
    inherit [unit] Cobol_ptree.Visitor.folder
    method! fold_program_unit { program_name; program_level; _ } () =
      Cobol_common.Visitor.do_children @@
      match program_level with
      | ProgramDefinition { mode; _ } ->
          Pretty.out "%a: %a@."
            Cobol_ptree.pp_name_or_literal ~&program_name
            Fmt.(option ~none:(any "(none)") Cobol_ptree.pp_program_mode) mode
      | ProgramPrototype ->
          ()
  end in
  Option.iter (fun ptree ->
      Cobol_ptree.Visitor.fold_compilation_group visitor ptree ()) ptree

let%expect_test "program-modes" =
  show_program_modes {|
       IDENTIFICATION DIVISION.
       PROGRAM-ID. A.
       PROCEDURE DIVISION.
           STOP RUN.
       IDENTIFICATION DIVISION.
       PROGRAM-ID. B IS INITIAL PROGRAM.
       END PROGRAM B.
       IDENTIFICATION DIVISION.
       PROGRAM-ID. C IS RECURSIVE.
       END PROGRAM C.
       IDENTIFICATION DIVISION.
       PROGRAM-ID. D IS COMMON.
       END PROGRAM D.
       IDENTIFICATION DIVISION.
       PROGRAM-ID. E IS COMMON INITIAL.
       END PROGRAM E.
       IDENTIFICATION DIVISION.
       PROGRAM-ID. F IS RECURSIVE COMMON.
       END PROGRAM F.
       END PROGRAM A.
  |};
  [%expect {|
    A: (none)
    B: INITIAL
    C: RECURSIVE
    D: COMMON
    E: INITIAL COMMON
    F: RECURSIVE COMMON |}];;
