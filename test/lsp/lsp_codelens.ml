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

open Lsp.Types
open Lsp_testing

let codelens ?(copybooks = []) doc : ?expand_carets:bool -> string -> unit =
  let { end_with_postproc; projdir }, server = make_lsp_project () in
  let server =
    List.fold_left begin fun server (copybook_name, copybook) ->
      fst @@ add_cobol_doc server ~projdir copybook_name copybook
    end server copybooks
  in
  let server, prog = add_cobol_doc server ~projdir "prog.cob" doc in
  let location_as_srcloc = new srcloc_resuscitator_cache in
  let params = CodeLensParams.create () ~textDocument:prog in
  LSP.Request.INTERNAL.codelens server params |>
  List.iter begin fun (codelens: CodeLens.t) ->
    let location = Location.create ~range:codelens.range ~uri:prog.uri in
    match codelens.command with
    | Some (command: Command.t) ->
        Pretty.out "%a%s@."
          location_as_srcloc#pp location
          command.title
    | None ->
        ()
  end;
  end_with_postproc
;;

let%expect_test "codelens" =
  let end_with_postproc = codelens {cobol|
        IDENTIFICATION DIVISION.
        PROGRAM-ID. prog.
        DATA DIVISION.
        WORKING-STORAGE SECTION.
        01 AA.
          02 BB PIC X.
          02 BBprime REDEFINES BB PIC 9.
          02 CC PIC X. 02 DD PIC X.
          66 ABCD RENAMES BB THRU DD.
        01 ZZ OCCURS 5 TIMES INDEXED BY INDEX1.
          02 YY PIC X.
          88 YYcond value "a".
        78 CONST VALUE "CONSTANT VALUE".
        PROCEDURE DIVISION.
            MOVE aa TO aA.
            DISPLAY BB IN AA CONST.
            STOP RUN.
    |cobol} in
  end_with_postproc [%expect.output];
  [%expect {|
    {"params":{"diagnostics":[],"uri":"file://__rootdir__/prog.cob"},"method":"textDocument/publishDiagnostics","jsonrpc":"2.0"}
    __rootdir__/prog.cob:6.11:
       3           PROGRAM-ID. prog.
       4           DATA DIVISION.
       5           WORKING-STORAGE SECTION.
       6 >         01 AA.
    ----              ^
       7             02 BB PIC X.
       8             02 BBprime REDEFINES BB PIC 9.
    3 references
    __rootdir__/prog.cob:7.13:
       4           DATA DIVISION.
       5           WORKING-STORAGE SECTION.
       6           01 AA.
       7 >           02 BB PIC X.
    ----                ^
       8             02 BBprime REDEFINES BB PIC 9.
       9             02 CC PIC X. 02 DD PIC X.
    3 references
    __rootdir__/prog.cob:8.13:
       5           WORKING-STORAGE SECTION.
       6           01 AA.
       7             02 BB PIC X.
       8 >           02 BBprime REDEFINES BB PIC 9.
    ----                ^
       9             02 CC PIC X. 02 DD PIC X.
      10             66 ABCD RENAMES BB THRU DD.
    0 reference
    __rootdir__/prog.cob:9.13:
       6           01 AA.
       7             02 BB PIC X.
       8             02 BBprime REDEFINES BB PIC 9.
       9 >           02 CC PIC X. 02 DD PIC X.
    ----                ^
      10             66 ABCD RENAMES BB THRU DD.
      11           01 ZZ OCCURS 5 TIMES INDEXED BY INDEX1.
    0 reference
    __rootdir__/prog.cob:9.26:
       6           01 AA.
       7             02 BB PIC X.
       8             02 BBprime REDEFINES BB PIC 9.
       9 >           02 CC PIC X. 02 DD PIC X.
    ----                             ^
      10             66 ABCD RENAMES BB THRU DD.
      11           01 ZZ OCCURS 5 TIMES INDEXED BY INDEX1.
    1 reference
    __rootdir__/prog.cob:10.13:
       7             02 BB PIC X.
       8             02 BBprime REDEFINES BB PIC 9.
       9             02 CC PIC X. 02 DD PIC X.
      10 >           66 ABCD RENAMES BB THRU DD.
    ----                ^
      11           01 ZZ OCCURS 5 TIMES INDEXED BY INDEX1.
      12             02 YY PIC X.
    0 reference
    __rootdir__/prog.cob:11.11:
       8             02 BBprime REDEFINES BB PIC 9.
       9             02 CC PIC X. 02 DD PIC X.
      10             66 ABCD RENAMES BB THRU DD.
      11 >         01 ZZ OCCURS 5 TIMES INDEXED BY INDEX1.
    ----              ^
      12             02 YY PIC X.
      13             88 YYcond value "a".
    0 reference
    __rootdir__/prog.cob:11.40:
       8             02 BBprime REDEFINES BB PIC 9.
       9             02 CC PIC X. 02 DD PIC X.
      10             66 ABCD RENAMES BB THRU DD.
      11 >         01 ZZ OCCURS 5 TIMES INDEXED BY INDEX1.
    ----                                           ^
      12             02 YY PIC X.
      13             88 YYcond value "a".
    0 reference
    __rootdir__/prog.cob:12.13:
       9             02 CC PIC X. 02 DD PIC X.
      10             66 ABCD RENAMES BB THRU DD.
      11           01 ZZ OCCURS 5 TIMES INDEXED BY INDEX1.
      12 >           02 YY PIC X.
    ----                ^
      13             88 YYcond value "a".
      14           78 CONST VALUE "CONSTANT VALUE".
    0 reference
    __rootdir__/prog.cob:13.13:
      10             66 ABCD RENAMES BB THRU DD.
      11           01 ZZ OCCURS 5 TIMES INDEXED BY INDEX1.
      12             02 YY PIC X.
      13 >           88 YYcond value "a".
    ----                ^
      14           78 CONST VALUE "CONSTANT VALUE".
      15           PROCEDURE DIVISION.
    0 reference
    __rootdir__/prog.cob:14.8:
      11           01 ZZ OCCURS 5 TIMES INDEXED BY INDEX1.
      12             02 YY PIC X.
      13             88 YYcond value "a".
      14 >         78 CONST VALUE "CONSTANT VALUE".
    ----           ^
      15           PROCEDURE DIVISION.
      16               MOVE aa TO aA.
    1 reference |}];;

let%expect_test "codelens-procedure" =
  let end_with_postproc = codelens {cobol|
        IDENTIFICATION DIVISION.
        PROGRAM-ID. prog.
        PROCEDURE DIVISION.
            AA SECTION.
            BB.
            PERFORM BB.
            CC.
            DD SECTION.
            PERFORM AA.
            PERFORM BB IN AA.
            GO DD.
            STOP RUN.
    |cobol} in
  end_with_postproc [%expect.output];
  [%expect {|
    {"params":{"diagnostics":[],"uri":"file://__rootdir__/prog.cob"},"method":"textDocument/publishDiagnostics","jsonrpc":"2.0"}
    __rootdir__/prog.cob:5.12:
       2           IDENTIFICATION DIVISION.
       3           PROGRAM-ID. prog.
       4           PROCEDURE DIVISION.
       5 >             AA SECTION.
    ----               ^
       6               BB.
       7               PERFORM BB.
    2 references
    __rootdir__/prog.cob:6.12:
       3           PROGRAM-ID. prog.
       4           PROCEDURE DIVISION.
       5               AA SECTION.
       6 >             BB.
    ----               ^
       7               PERFORM BB.
       8               CC.
    2 references
    __rootdir__/prog.cob:8.12:
       5               AA SECTION.
       6               BB.
       7               PERFORM BB.
       8 >             CC.
    ----               ^
       9               DD SECTION.
      10               PERFORM AA.
    0 reference
    __rootdir__/prog.cob:9.12:
       6               BB.
       7               PERFORM BB.
       8               CC.
       9 >             DD SECTION.
    ----               ^
      10               PERFORM AA.
      11               PERFORM BB IN AA.
    1 reference |}];;

let%expect_test "codelens-78-level-in-copybook" =
  let end_with_postproc = codelens
      ~copybooks: [
        "lib.cpy", {cobol|
       >> DEFINE X AS "CONST"
       78 A VALUE "ABC".
       77 B PIC 9 VALUE 9.
       |cobol}
      ]
      {cobol|
       IDENTIFICATION DIVISION.
       PROGRAM-ID. prog.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       COPY lib.
       PROCEDURE DIVISION.
          DISPLAY A
          STOP RUN.
      |cobol}
  in
  end_with_postproc [%expect.output];
  [%expect {|
    {"params":{"message":"file://__rootdir__/lib.cpy appears to be a copybook","type":4},"method":"window/logMessage","jsonrpc":"2.0"}
    {"params":{"diagnostics":[],"uri":"file://__rootdir__/lib.cpy"},"method":"textDocument/publishDiagnostics","jsonrpc":"2.0"}
    {"params":{"diagnostics":[],"uri":"file://__rootdir__/prog.cob"},"method":"textDocument/publishDiagnostics","jsonrpc":"2.0"} |}];;

let%expect_test "codelens-78-level-in-copybook-with-replacement" =
  let end_with_postproc = codelens
      ~copybooks: [
        "lib.cpy", {cobol|
       78 A VALUE "A".
       |cobol}
      ]
      {cobol|
       IDENTIFICATION DIVISION.
       PROGRAM-ID. prog.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       COPY lib REPLACING ==A== BY ==B==.
       77 C PIC 9 VALUE B.
       PROCEDURE DIVISION.
          DISPLAY C
          STOP RUN.
      |cobol}
  in
  end_with_postproc [%expect.output];
  [%expect {|
    {"params":{"message":"file://__rootdir__/lib.cpy appears to be a copybook","type":4},"method":"window/logMessage","jsonrpc":"2.0"}
    {"params":{"diagnostics":[],"uri":"file://__rootdir__/lib.cpy"},"method":"textDocument/publishDiagnostics","jsonrpc":"2.0"}
    {"params":{"diagnostics":[],"uri":"file://__rootdir__/prog.cob"},"method":"textDocument/publishDiagnostics","jsonrpc":"2.0"}
    __rootdir__/prog.cob:7.10:
       4          DATA DIVISION.
       5          WORKING-STORAGE SECTION.
       6          COPY lib REPLACING ==A== BY ==B==.
       7 >        77 C PIC 9 VALUE B.
    ----             ^
       8          PROCEDURE DIVISION.
       9             DISPLAY C
    1 reference |}];;

let%expect_test "codelens-preproc-directives" =
  let end_with_postproc = codelens {cobol|
       IDENTIFICATION DIVISION.
       PROGRAM-ID. prog.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       >>DEFINE X AS 1
       >>DEFINE B AS b'10'
       >>IF B
       77 WS VALUE "OK".
       >>ELSE
       77 WS VALUE "KO".
       >>END-IF
       >>IF X = 1
       >>END-IF
       PROCEDURE DIVISION.
          DISPLAY WS
          STOP RUN.
    |cobol} in
  end_with_postproc [%expect.output];
  [%expect {|
    {"params":{"diagnostics":[],"uri":"file://__rootdir__/prog.cob"},"method":"textDocument/publishDiagnostics","jsonrpc":"2.0"}
    __rootdir__/prog.cob:6.16:
       3          PROGRAM-ID. prog.
       4          DATA DIVISION.
       5          WORKING-STORAGE SECTION.
       6 >        >>DEFINE X AS 1
    ----                   ^
       7          >>DEFINE B AS b'10'
       8          >>IF B
    1 reference
    __rootdir__/prog.cob:7.16:
       4          DATA DIVISION.
       5          WORKING-STORAGE SECTION.
       6          >>DEFINE X AS 1
       7 >        >>DEFINE B AS b'10'
    ----                   ^
       8          >>IF B
       9          77 WS VALUE "OK".
    1 reference
    __rootdir__/prog.cob:9.10:
       6          >>DEFINE X AS 1
       7          >>DEFINE B AS b'10'
       8          >>IF B
       9 >        77 WS VALUE "OK".
    ----             ^
      10          >>ELSE
      11          77 WS VALUE "KO".
    1 reference |}];;

let%expect_test "codelens-preproc-directives-numeric" =
  Unix.putenv "ONE_HALF" "0.5"; (* Warning: left in environment after the test *)
  Unix.putenv "ONE_OVER_2" "1/2"; (* Warning: left in environment after the test *)
  let end_with_postproc = codelens {cobol|
       IDENTIFICATION DIVISION.
       PROGRAM-ID. prog.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       >>DEFINE ONE_HALF AS PARAMETER
       >>IF ONE_HALF = 0000.5
       77 WS VALUE "OK".
       >>ELSE
       77 WS VALUE "KO".
       >>END-IF
       >>DEFINE ONE_OVER_2 AS PARAMETER
       >>IF ONE_HALF <> ONE_OVER_2
       77 WX VALUE "KO".
       >>ELSE
       77 WX VALUE "OK".
       >>END-IF
       PROCEDURE DIVISION.
         DISPLAY WS WX
         GOBACK.
    |cobol} in
  end_with_postproc [%expect.output];
  [%expect {|
    {"params":{"diagnostics":[],"uri":"file://__rootdir__/prog.cob"},"method":"textDocument/publishDiagnostics","jsonrpc":"2.0"}
    __rootdir__/prog.cob:6.16:
       3          PROGRAM-ID. prog.
       4          DATA DIVISION.
       5          WORKING-STORAGE SECTION.
       6 >        >>DEFINE ONE_HALF AS PARAMETER
    ----                   ^
       7          >>IF ONE_HALF = 0000.5
       8          77 WS VALUE "OK".
    2 references
    __rootdir__/prog.cob:8.10:
       5          WORKING-STORAGE SECTION.
       6          >>DEFINE ONE_HALF AS PARAMETER
       7          >>IF ONE_HALF = 0000.5
       8 >        77 WS VALUE "OK".
    ----             ^
       9          >>ELSE
      10          77 WS VALUE "KO".
    1 reference
    __rootdir__/prog.cob:12.16:
       9          >>ELSE
      10          77 WS VALUE "KO".
      11          >>END-IF
      12 >        >>DEFINE ONE_OVER_2 AS PARAMETER
    ----                   ^
      13          >>IF ONE_HALF <> ONE_OVER_2
      14          77 WX VALUE "KO".
    1 reference
    __rootdir__/prog.cob:16.10:
      13          >>IF ONE_HALF <> ONE_OVER_2
      14          77 WX VALUE "KO".
      15          >>ELSE
      16 >        77 WX VALUE "OK".
    ----             ^
      17          >>END-IF
      18          PROCEDURE DIVISION.
    1 reference |}];;

let%expect_test "codelens-paragraphs-with-same-name-in-sections" =
  let end_with_postproc = codelens {cobol|
        IDENTIFICATION DIVISION.
        PROGRAM-ID. prog.
        PROCEDURE DIVISION.
            S1 SECTION.
            P.
            PERFORM P.
            PERFORM P IN S2.
            S2 SECTION.
            P.
            PERFORM P IN S1.
            PERFORM P IN S2.
            PERFORM P.
            STOP RUN.
    |cobol} in
  end_with_postproc [%expect.output];
  [%expect {|
    {"params":{"diagnostics":[],"uri":"file://__rootdir__/prog.cob"},"method":"textDocument/publishDiagnostics","jsonrpc":"2.0"}
    __rootdir__/prog.cob:5.12:
       2           IDENTIFICATION DIVISION.
       3           PROGRAM-ID. prog.
       4           PROCEDURE DIVISION.
       5 >             S1 SECTION.
    ----               ^
       6               P.
       7               PERFORM P.
    1 reference
    __rootdir__/prog.cob:6.12:
       3           PROGRAM-ID. prog.
       4           PROCEDURE DIVISION.
       5               S1 SECTION.
       6 >             P.
    ----               ^
       7               PERFORM P.
       8               PERFORM P IN S2.
    2 references
    __rootdir__/prog.cob:9.12:
       6               P.
       7               PERFORM P.
       8               PERFORM P IN S2.
       9 >             S2 SECTION.
    ----               ^
      10               P.
      11               PERFORM P IN S1.
    2 references
    __rootdir__/prog.cob:10.12:
       7               PERFORM P.
       8               PERFORM P IN S2.
       9               S2 SECTION.
      10 >             P.
    ----               ^
      11               PERFORM P IN S1.
      12               PERFORM P IN S2.
    3 references |}];;

let%expect_test "codelens-nested-programs" =
  let end_with_postproc = codelens {cobol|
        IDENTIFICATION DIVISION.
        PROGRAM-ID. outer.
        DATA DIVISION.
        WORKING-STORAGE SECTION.
        01 X PIC 9.
        PROCEDURE DIVISION.
            P.
            MOVE 1 TO X.
            PERFORM P.
        IDENTIFICATION DIVISION.
        PROGRAM-ID. inner.
        DATA DIVISION.
        WORKING-STORAGE SECTION.
        01 X PIC 9.
        PROCEDURE DIVISION.
            P.
            MOVE 1 TO X.
            MOVE 2 TO X.
            PERFORM P.
            PERFORM P.
        END PROGRAM inner.
        END PROGRAM outer.
    |cobol} in
  end_with_postproc [%expect.output];
  [%expect {|
    {"params":{"diagnostics":[],"uri":"file://__rootdir__/prog.cob"},"method":"textDocument/publishDiagnostics","jsonrpc":"2.0"}
    __rootdir__/prog.cob:6.11:
       3           PROGRAM-ID. outer.
       4           DATA DIVISION.
       5           WORKING-STORAGE SECTION.
       6 >         01 X PIC 9.
    ----              ^
       7           PROCEDURE DIVISION.
       8               P.
    1 reference
    __rootdir__/prog.cob:8.12:
       5           WORKING-STORAGE SECTION.
       6           01 X PIC 9.
       7           PROCEDURE DIVISION.
       8 >             P.
    ----               ^
       9               MOVE 1 TO X.
      10               PERFORM P.
    1 reference
    __rootdir__/prog.cob:15.11:
      12           PROGRAM-ID. inner.
      13           DATA DIVISION.
      14           WORKING-STORAGE SECTION.
      15 >         01 X PIC 9.
    ----              ^
      16           PROCEDURE DIVISION.
      17               P.
    2 references
    __rootdir__/prog.cob:17.12:
      14           WORKING-STORAGE SECTION.
      15           01 X PIC 9.
      16           PROCEDURE DIVISION.
      17 >             P.
    ----               ^
      18               MOVE 1 TO X.
      19               MOVE 2 TO X.
    2 references |}];;
