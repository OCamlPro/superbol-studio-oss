(**************************************************************************)
(*                                                                        *)
(*                        SuperBOL OSS Studio                             *)
(*                                                                        *)
(*  Copyright (c) 2026 OCamlPro SAS                                       *)
(*                                                                        *)
(* All rights reserved.                                                   *)
(* This source code is licensed under the GNU Affero General Public       *)
(* License version 3 found in the LICENSE.md file in the root directory   *)
(* of this source tree.                                                   *)
(*                                                                        *)
(**************************************************************************)

let%expect_test "report-column-alignments" =
  Parser_testing.reparse {cobol|
       IDENTIFICATION DIVISION.
       PROGRAM-ID. prog.
       DATA DIVISION.
       REPORT SECTION.
       RD R.
       01 TYPE DETAIL LINE 1.
          05 COLUMN LEFT 10 PIC X SOURCE "A".
          05 COLUMN CENTER 20 PIC X SOURCE "B".
          05 COLUMN RIGHT 30 PIC X SOURCE "C".
       PROCEDURE DIVISION.
  |cobol};
  [%expect {| Reparse: OK |}];;
