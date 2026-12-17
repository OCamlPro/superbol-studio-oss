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

let global_doc =
  extract_position_markers {cobol|
        IDENTIFICATION DIVISION.
        PROGRAM-ID. outer.
        DATA DIVISION.
        FILE SECTION.
        FD F GLOBAL.
        01 REC PIC X.
        WORKING-STORAGE SECTION.
        01 _|00-g-def|_G GLOBAL.
           05 A PIC 9.
              88 C VALUE 1.
        01 H PIC 9 GLOBAL.
        01 R REDEFINES H PIC X.
        01 L PIC 9.
        PROCEDURE DIVISION.
            DISPLAY G.
        IDENTIFICATION DIVISION.
        PROGRAM-ID. middle.
        DATA DIVISION.
        WORKING-STORAGE SECTION.
        01 H PIC 99.
        01 M.
           05 A PIC 99.
        PROCEDURE DIVISION.
            DISPLAY _|01-local-h|_H.
            DISPLAY _|02-local-a|_A.
            DISPLAY _|03-outer-a|_A IN _|04-outer-g|_G.
            DISPLAY _|05-not-global|_L.
            DISPLAY _|06-redefinition-not-global|_R.
        IDENTIFICATION DIVISION.
        PROGRAM-ID. inner.
        PROCEDURE DIVISION.
            DISPLAY _|07-outer-h|_H.
            DISPLAY _|08-outer-a|_A.
            DISPLAY _|09-file-record|_REC.
            IF _|10-condition|_C DISPLAY "C".
            DISPLAY _|11-not-global|_M.
        END PROGRAM inner.
        END PROGRAM middle.
        END PROGRAM outer.
  |cobol}

let%expect_test "global-item-definitions" =
  let { end_with_postproc; projdir }, server = make_lsp_project () in
  Lsp_definition.print_definitions ~projdir server global_doc;
  end_with_postproc [%expect.output];
  [%expect {|
    {"params":{"diagnostics":[],"uri":"file://__rootdir__/prog.cob"},"method":"textDocument/publishDiagnostics","jsonrpc":"2.0"}
    00-g-def (line 8, character 11):
    __rootdir__/prog.cob:9.11-9.12:
       6           FD F GLOBAL.
       7           01 REC PIC X.
       8           WORKING-STORAGE SECTION.
       9 >         01 G GLOBAL.
    ----              ^
      10              05 A PIC 9.
      11                 88 C VALUE 1.
    01-local-h (line 24, character 20):
    __rootdir__/prog.cob:21.11-21.12:
      18           PROGRAM-ID. middle.
      19           DATA DIVISION.
      20           WORKING-STORAGE SECTION.
      21 >         01 H PIC 99.
    ----              ^
      22           01 M.
      23              05 A PIC 99.
    02-local-a (line 25, character 20):
    __rootdir__/prog.cob:23.14-23.15:
      20           WORKING-STORAGE SECTION.
      21           01 H PIC 99.
      22           01 M.
      23 >            05 A PIC 99.
    ----                 ^
      24           PROCEDURE DIVISION.
      25               DISPLAY H.
    03-outer-a (line 26, character 20):
    __rootdir__/prog.cob:10.14-10.15:
       7           01 REC PIC X.
       8           WORKING-STORAGE SECTION.
       9           01 G GLOBAL.
      10 >            05 A PIC 9.
    ----                 ^
      11                 88 C VALUE 1.
      12           01 H PIC 9 GLOBAL.
    04-outer-g (line 26, character 25):
    __rootdir__/prog.cob:9.11-9.12:
       6           FD F GLOBAL.
       7           01 REC PIC X.
       8           WORKING-STORAGE SECTION.
       9 >         01 G GLOBAL.
    ----              ^
      10              05 A PIC 9.
      11                 88 C VALUE 1.
    05-not-global (line 27, character 20):
    No definition found
    06-redefinition-not-global (line 28, character 20):
    No definition found
    07-outer-h (line 32, character 20):
    __rootdir__/prog.cob:12.11-12.12:
       9           01 G GLOBAL.
      10              05 A PIC 9.
      11                 88 C VALUE 1.
      12 >         01 H PIC 9 GLOBAL.
    ----              ^
      13           01 R REDEFINES H PIC X.
      14           01 L PIC 9.
    08-outer-a (line 33, character 20):
    __rootdir__/prog.cob:10.14-10.15:
       7           01 REC PIC X.
       8           WORKING-STORAGE SECTION.
       9           01 G GLOBAL.
      10 >            05 A PIC 9.
    ----                 ^
      11                 88 C VALUE 1.
      12           01 H PIC 9 GLOBAL.
    09-file-record (line 34, character 20):
    __rootdir__/prog.cob:7.11-7.14:
       4           DATA DIVISION.
       5           FILE SECTION.
       6           FD F GLOBAL.
       7 >         01 REC PIC X.
    ----              ^^^
       8           WORKING-STORAGE SECTION.
       9           01 G GLOBAL.
    10-condition (line 35, character 15):
    __rootdir__/prog.cob:11.17-11.18:
       8           WORKING-STORAGE SECTION.
       9           01 G GLOBAL.
      10              05 A PIC 9.
      11 >               88 C VALUE 1.
    ----                    ^
      12           01 H PIC 9 GLOBAL.
      13           01 R REDEFINES H PIC X.
    11-not-global (line 36, character 20):
    No definition found |}];;

let%expect_test "global-item-references" =
  let { end_with_postproc; projdir }, server = make_lsp_project () in
  Lsp_references.print_references ~projdir server global_doc;
  end_with_postproc [%expect.output];
  [%expect {|
    {"params":{"diagnostics":[],"uri":"file://__rootdir__/prog.cob"},"method":"textDocument/publishDiagnostics","jsonrpc":"2.0"}
    00-g-def (line 8, character 11):
    __rootdir__/prog.cob:9.11-9.12:
       6           FD F GLOBAL.
       7           01 REC PIC X.
       8           WORKING-STORAGE SECTION.
       9 >         01 G GLOBAL.
    ----              ^
      10              05 A PIC 9.
      11                 88 C VALUE 1.
    __rootdir__/prog.cob:16.20-16.21:
      13           01 R REDEFINES H PIC X.
      14           01 L PIC 9.
      15           PROCEDURE DIVISION.
      16 >             DISPLAY G.
    ----                       ^
      17           IDENTIFICATION DIVISION.
      18           PROGRAM-ID. middle.
    __rootdir__/prog.cob:27.25-27.26:
      24           PROCEDURE DIVISION.
      25               DISPLAY H.
      26               DISPLAY A.
      27 >             DISPLAY A IN G.
    ----                            ^
      28               DISPLAY L.
      29               DISPLAY R.
    01-local-h (line 24, character 20):
    __rootdir__/prog.cob:21.11-21.12:
      18           PROGRAM-ID. middle.
      19           DATA DIVISION.
      20           WORKING-STORAGE SECTION.
      21 >         01 H PIC 99.
    ----              ^
      22           01 M.
      23              05 A PIC 99.
    __rootdir__/prog.cob:25.20-25.21:
      22           01 M.
      23              05 A PIC 99.
      24           PROCEDURE DIVISION.
      25 >             DISPLAY H.
    ----                       ^
      26               DISPLAY A.
      27               DISPLAY A IN G.
    02-local-a (line 25, character 20):
    __rootdir__/prog.cob:23.14-23.15:
      20           WORKING-STORAGE SECTION.
      21           01 H PIC 99.
      22           01 M.
      23 >            05 A PIC 99.
    ----                 ^
      24           PROCEDURE DIVISION.
      25               DISPLAY H.
    __rootdir__/prog.cob:26.20-26.21:
      23              05 A PIC 99.
      24           PROCEDURE DIVISION.
      25               DISPLAY H.
      26 >             DISPLAY A.
    ----                       ^
      27               DISPLAY A IN G.
      28               DISPLAY L.
    03-outer-a (line 26, character 20):
    __rootdir__/prog.cob:10.14-10.15:
       7           01 REC PIC X.
       8           WORKING-STORAGE SECTION.
       9           01 G GLOBAL.
      10 >            05 A PIC 9.
    ----                 ^
      11                 88 C VALUE 1.
      12           01 H PIC 9 GLOBAL.
    __rootdir__/prog.cob:27.20-27.21:
      24           PROCEDURE DIVISION.
      25               DISPLAY H.
      26               DISPLAY A.
      27 >             DISPLAY A IN G.
    ----                       ^
      28               DISPLAY L.
      29               DISPLAY R.
    __rootdir__/prog.cob:34.20-34.21:
      31           PROGRAM-ID. inner.
      32           PROCEDURE DIVISION.
      33               DISPLAY H.
      34 >             DISPLAY A.
    ----                       ^
      35               DISPLAY REC.
      36               IF C DISPLAY "C".
    04-outer-g (line 26, character 25):
    __rootdir__/prog.cob:9.11-9.12:
       6           FD F GLOBAL.
       7           01 REC PIC X.
       8           WORKING-STORAGE SECTION.
       9 >         01 G GLOBAL.
    ----              ^
      10              05 A PIC 9.
      11                 88 C VALUE 1.
    __rootdir__/prog.cob:16.20-16.21:
      13           01 R REDEFINES H PIC X.
      14           01 L PIC 9.
      15           PROCEDURE DIVISION.
      16 >             DISPLAY G.
    ----                       ^
      17           IDENTIFICATION DIVISION.
      18           PROGRAM-ID. middle.
    __rootdir__/prog.cob:27.25-27.26:
      24           PROCEDURE DIVISION.
      25               DISPLAY H.
      26               DISPLAY A.
      27 >             DISPLAY A IN G.
    ----                            ^
      28               DISPLAY L.
      29               DISPLAY R.
    05-not-global (line 27, character 20):
    {"params":{"message":"Unknown data-name 'L'","type":2},"method":"window/showMessage","jsonrpc":"2.0"}
    No reference found
    06-redefinition-not-global (line 28, character 20):
    {"params":{"message":"Unknown data-name 'R'","type":2},"method":"window/showMessage","jsonrpc":"2.0"}
    No reference found
    07-outer-h (line 32, character 20):
    __rootdir__/prog.cob:12.11-12.12:
       9           01 G GLOBAL.
      10              05 A PIC 9.
      11                 88 C VALUE 1.
      12 >         01 H PIC 9 GLOBAL.
    ----              ^
      13           01 R REDEFINES H PIC X.
      14           01 L PIC 9.
    __rootdir__/prog.cob:13.23-13.24:
      10              05 A PIC 9.
      11                 88 C VALUE 1.
      12           01 H PIC 9 GLOBAL.
      13 >         01 R REDEFINES H PIC X.
    ----                          ^
      14           01 L PIC 9.
      15           PROCEDURE DIVISION.
    __rootdir__/prog.cob:33.20-33.21:
      30           IDENTIFICATION DIVISION.
      31           PROGRAM-ID. inner.
      32           PROCEDURE DIVISION.
      33 >             DISPLAY H.
    ----                       ^
      34               DISPLAY A.
      35               DISPLAY REC.
    08-outer-a (line 33, character 20):
    __rootdir__/prog.cob:10.14-10.15:
       7           01 REC PIC X.
       8           WORKING-STORAGE SECTION.
       9           01 G GLOBAL.
      10 >            05 A PIC 9.
    ----                 ^
      11                 88 C VALUE 1.
      12           01 H PIC 9 GLOBAL.
    __rootdir__/prog.cob:27.20-27.21:
      24           PROCEDURE DIVISION.
      25               DISPLAY H.
      26               DISPLAY A.
      27 >             DISPLAY A IN G.
    ----                       ^
      28               DISPLAY L.
      29               DISPLAY R.
    __rootdir__/prog.cob:34.20-34.21:
      31           PROGRAM-ID. inner.
      32           PROCEDURE DIVISION.
      33               DISPLAY H.
      34 >             DISPLAY A.
    ----                       ^
      35               DISPLAY REC.
      36               IF C DISPLAY "C".
    09-file-record (line 34, character 20):
    __rootdir__/prog.cob:7.11-7.14:
       4           DATA DIVISION.
       5           FILE SECTION.
       6           FD F GLOBAL.
       7 >         01 REC PIC X.
    ----              ^^^
       8           WORKING-STORAGE SECTION.
       9           01 G GLOBAL.
    __rootdir__/prog.cob:35.20-35.23:
      32           PROCEDURE DIVISION.
      33               DISPLAY H.
      34               DISPLAY A.
      35 >             DISPLAY REC.
    ----                       ^^^
      36               IF C DISPLAY "C".
      37               DISPLAY M.
    10-condition (line 35, character 15):
    __rootdir__/prog.cob:11.17-11.18:
       8           WORKING-STORAGE SECTION.
       9           01 G GLOBAL.
      10              05 A PIC 9.
      11 >               88 C VALUE 1.
    ----                    ^
      12           01 H PIC 9 GLOBAL.
      13           01 R REDEFINES H PIC X.
    __rootdir__/prog.cob:36.15-36.16:
      33               DISPLAY H.
      34               DISPLAY A.
      35               DISPLAY REC.
      36 >             IF C DISPLAY "C".
    ----                  ^
      37               DISPLAY M.
      38           END PROGRAM inner.
    11-not-global (line 36, character 20):
    {"params":{"message":"Unknown data-name 'M'","type":2},"method":"window/showMessage","jsonrpc":"2.0"}
    No reference found |}];;

let%expect_test "global-item-hover" =
  let { end_with_postproc; projdir }, server = make_lsp_project () in
  Lsp_hover.print_hovered server ~projdir @@
  extract_position_markers {cobol|
        IDENTIFICATION DIVISION.
        PROGRAM-ID. outer.
        DATA DIVISION.
        WORKING-STORAGE SECTION.
        01 G PIC 9(5) GLOBAL.
        PROCEDURE DIVISION.
            STOP RUN.
        IDENTIFICATION DIVISION.
        PROGRAM-ID. inner.
        PROCEDURE DIVISION.
            DISPLAY _|_G.
        END PROGRAM inner.
        END PROGRAM outer.
  |cobol};
  end_with_postproc [%expect.output];
  [%expect {|
    {"params":{"diagnostics":[],"uri":"file://__rootdir__/prog.cob"},"method":"textDocument/publishDiagnostics","jsonrpc":"2.0"}
    (line 11, character 20):
    __rootdir__/prog.cob:12.20-12.21:
       9           IDENTIFICATION DIVISION.
      10           PROGRAM-ID. inner.
      11           PROCEDURE DIVISION.
      12 >             DISPLAY G.
    ----                       ^
      13           END PROGRAM inner.
      14           END PROGRAM outer.
    ```cobol
    G
    ```
    ```cobol
    PIC 9(5) USAGE DISPLAY
    ```
    *e.g,* [`00000`] (0), [`12345`] (12345)
    - 5 bytes |}];;

let%expect_test "global-item-completion" =
  let end_with_postproc =
    Lsp_completion.completion_positions @@ extract_position_markers {cobol|
        IDENTIFICATION DIVISION.
        PROGRAM-ID. outer.
        DATA DIVISION.
        WORKING-STORAGE SECTION.
        01 X-GLOBAL PIC 9 GLOBAL.
        01 X-HIDDEN PIC 9 GLOBAL.
        01 X-PRIVATE PIC 9.
        PROCEDURE DIVISION.
            STOP RUN.
        IDENTIFICATION DIVISION.
        PROGRAM-ID. inner.
        DATA DIVISION.
        WORKING-STORAGE SECTION.
        01 X-HIDDEN PIC X.
        PROCEDURE DIVISION.
            DISPLAY X-_|_HIDDEN.
        END PROGRAM inner.
        END PROGRAM outer.
  |cobol} in
  end_with_postproc [%expect.output];
  [%expect {|
    {"params":{"diagnostics":[],"uri":"file://__rootdir__/prog.cob"},"method":"textDocument/publishDiagnostics","jsonrpc":"2.0"}
    __rootdir__/prog.cob:17.22:
      14           WORKING-STORAGE SECTION.
      15           01 X-HIDDEN PIC X.
      16           PROCEDURE DIVISION.
      17 >             DISPLAY X-HIDDEN.
    ----                         ^
      18           END PROGRAM inner.
      19           END PROGRAM outer.
    (line 16, character 22):
    Basic (17 entries):
        X-GLOBAL Numeric
        X-HIDDEN Alphanum
        ADDRESS
        ALL
        EXCEPTION-OBJECT
        FUNCTION
        HIGH-VALUE
        LINAGE-COUNTER
        LINE-COUNTER
        LOW-VALUE
        NULL
        PAGE-COUNTER
        QUOTE
        SELF
        SPACE
        SUPER
        ZERO
    Eager (17 entries):
        X-GLOBAL Numeric
        X-HIDDEN Alphanum
        ADDRESS OF
        ALL
        EXCEPTION-OBJECT
        FUNCTION
        HIGH-VALUE
        LINAGE-COUNTER
        LINE-COUNTER
        LOW-VALUE
        NULL
        PAGE-COUNTER
        QUOTE
        SELF
        SPACE
        SUPER
        ZERO |}];;

let%expect_test "global-item-resolution" =
  let { end_with_postproc; projdir }, server = make_lsp_project () in
  let server, prog =
    add_cobol_doc server ~projdir "prog.cob" (fst global_doc) in
  let checked_doc =
    Cobol_lsp.Document.checked @@ Cobol_lsp.Server.find_document prog server in
  let name n = Cobol_ptree.Name (n &@ Cobol_common.Srcloc.dummy) in
  let show path qn =
    let cu = Cobol_unit.Group.find_by_path path checked_doc.group in
    Pretty.out "%a: %a -> %s@." Cobol_unit.Program.pp_unit_path path
      Cobol_ptree.pp_qualname qn
      (match Cobol_lsp.References.resolve_data_qn qn ~&cu with
       | Ok { data_full_qn; data_unit_path } ->
           Pretty.to_string "%a in %a" Cobol_ptree.pp_qualname data_full_qn
             Cobol_unit.Program.pp_unit_path data_unit_path
       | Error Unknown -> "unknown"
       | Error Ambiguous _ -> "ambiguous")
  in
  let middle = Cobol_common.Basics.NEL.("outer" :: One "middle") in
  let inner = Cobol_common.Basics.NEL.("outer" :: "middle" :: One "inner") in
  List.iter (show middle) [name "H"; name "A"; name "C"; name "L"];
  List.iter (show inner) [name "H"; name "A"; name "REC"; name "M"];
  let translator =
    Cobol_lsp.Position.loc_translator ~rootdir:projdir prog.uri in
  let show_definition path qn =
    let cu = Cobol_unit.Group.find_by_path path checked_doc.group in
    Cobol_lsp.References.data_definition translator qn ~&cu |>
    List.iter begin fun (l: Lsp.Types.Location.t) ->
      Pretty.out "%a: definition of %a at line %d@."
        Cobol_unit.Program.pp_unit_path path Cobol_ptree.pp_qualname qn
        (l.range.start.line + 1)
    end
  in
  List.iter (show_definition inner) [name "H"; name "A"; name "REC"];
  end_with_postproc [%expect.output];
  [%expect {|
    {"params":{"diagnostics":[],"uri":"file://__rootdir__/prog.cob"},"method":"textDocument/publishDiagnostics","jsonrpc":"2.0"}
    outer/middle: H -> H in outer/middle
    outer/middle: A -> A IN M in outer/middle
    outer/middle: C -> C IN A IN G in outer
    outer/middle: L -> unknown
    outer/middle/inner: H -> H in outer
    outer/middle/inner: A -> A IN G in outer
    outer/middle/inner: REC -> REC in outer
    outer/middle/inner: M -> unknown
    outer/middle/inner: definition of H at line 12
    outer/middle/inner: definition of A at line 10
    outer/middle/inner: definition of REC at line 7 |}];;
