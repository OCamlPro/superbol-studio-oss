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

open Lsp_testing

let nested_doc =
  extract_position_markers {cobol|
        IDENTIFICATION DIVISION.
        PROGRAM-ID. outer.
        DATA DIVISION.
        WORKING-STORAGE SECTION.
        01 X PIC 9.
        PROCEDURE DIVISION.
            P.
            MOVE 1 TO _|1-x-in-outer|_X.
            PERFORM _|2-p-in-outer|_P.
        IDENTIFICATION DIVISION.
        PROGRAM-ID. inner.
        DATA DIVISION.
        WORKING-STORAGE SECTION.
        01 X PIC 99.
        PROCEDURE DIVISION.
            P.
            MOVE 1 TO _|3-x-in-inner|_X.
            PERFORM _|4-p-in-inner|_P.
        END PROGRAM inner.
        END PROGRAM outer.
  |cobol}

let%expect_test "nested-program-definitions" =
  let { end_with_postproc; projdir }, server = make_lsp_project () in
  Lsp_definition.print_definitions ~projdir server nested_doc;
  end_with_postproc [%expect.output];
  [%expect {|
    {"params":{"diagnostics":[],"uri":"file://__rootdir__/prog.cob"},"method":"textDocument/publishDiagnostics","jsonrpc":"2.0"}
    1-x-in-outer (line 8, character 22):
    __rootdir__/prog.cob:6.11-6.12:
       3           PROGRAM-ID. outer.
       4           DATA DIVISION.
       5           WORKING-STORAGE SECTION.
       6 >         01 X PIC 9.
    ----              ^
       7           PROCEDURE DIVISION.
       8               P.
    2-p-in-outer (line 9, character 20):
    __rootdir__/prog.cob:8.12-8.13:
       5           WORKING-STORAGE SECTION.
       6           01 X PIC 9.
       7           PROCEDURE DIVISION.
       8 >             P.
    ----               ^
       9               MOVE 1 TO X.
      10               PERFORM P.
    3-x-in-inner (line 17, character 22):
    __rootdir__/prog.cob:15.11-15.12:
      12           PROGRAM-ID. inner.
      13           DATA DIVISION.
      14           WORKING-STORAGE SECTION.
      15 >         01 X PIC 99.
    ----              ^
      16           PROCEDURE DIVISION.
      17               P.
    4-p-in-inner (line 18, character 20):
    __rootdir__/prog.cob:17.12-17.13:
      14           WORKING-STORAGE SECTION.
      15           01 X PIC 99.
      16           PROCEDURE DIVISION.
      17 >             P.
    ----               ^
      18               MOVE 1 TO X.
      19               PERFORM P. |}];;

let%expect_test "nested-program-references" =
  let { end_with_postproc; projdir }, server = make_lsp_project () in
  Lsp_references.print_references ~projdir server nested_doc;
  end_with_postproc [%expect.output];
  [%expect {|
    {"params":{"diagnostics":[],"uri":"file://__rootdir__/prog.cob"},"method":"textDocument/publishDiagnostics","jsonrpc":"2.0"}
    1-x-in-outer (line 8, character 22):
    __rootdir__/prog.cob:6.11-6.12:
       3           PROGRAM-ID. outer.
       4           DATA DIVISION.
       5           WORKING-STORAGE SECTION.
       6 >         01 X PIC 9.
    ----              ^
       7           PROCEDURE DIVISION.
       8               P.
    __rootdir__/prog.cob:9.22-9.23:
       6           01 X PIC 9.
       7           PROCEDURE DIVISION.
       8               P.
       9 >             MOVE 1 TO X.
    ----                         ^
      10               PERFORM P.
      11           IDENTIFICATION DIVISION.
    2-p-in-outer (line 9, character 20):
    __rootdir__/prog.cob:8.12-8.13:
       5           WORKING-STORAGE SECTION.
       6           01 X PIC 9.
       7           PROCEDURE DIVISION.
       8 >             P.
    ----               ^
       9               MOVE 1 TO X.
      10               PERFORM P.
    __rootdir__/prog.cob:10.20-10.21:
       7           PROCEDURE DIVISION.
       8               P.
       9               MOVE 1 TO X.
      10 >             PERFORM P.
    ----                       ^
      11           IDENTIFICATION DIVISION.
      12           PROGRAM-ID. inner.
    3-x-in-inner (line 17, character 22):
    __rootdir__/prog.cob:15.11-15.12:
      12           PROGRAM-ID. inner.
      13           DATA DIVISION.
      14           WORKING-STORAGE SECTION.
      15 >         01 X PIC 99.
    ----              ^
      16           PROCEDURE DIVISION.
      17               P.
    __rootdir__/prog.cob:18.22-18.23:
      15           01 X PIC 99.
      16           PROCEDURE DIVISION.
      17               P.
      18 >             MOVE 1 TO X.
    ----                         ^
      19               PERFORM P.
      20           END PROGRAM inner.
    4-p-in-inner (line 18, character 20):
    __rootdir__/prog.cob:17.12-17.13:
      14           WORKING-STORAGE SECTION.
      15           01 X PIC 99.
      16           PROCEDURE DIVISION.
      17 >             P.
    ----               ^
      18               MOVE 1 TO X.
      19               PERFORM P.
    __rootdir__/prog.cob:19.20-19.21:
      16           PROCEDURE DIVISION.
      17               P.
      18               MOVE 1 TO X.
      19 >             PERFORM P.
    ----                       ^
      20           END PROGRAM inner.
      21           END PROGRAM outer. |}];;
