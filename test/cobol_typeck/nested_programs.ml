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

let dotest = Typeck_testing.show_diagnostics

let%expect_test "nested-programs-with-same-name" =
  dotest {|
       IDENTIFICATION DIVISION.
       PROGRAM-ID. A.
       PROCEDURE DIVISION.
           PERFORM UNKNOWN-IN-A.
       IDENTIFICATION DIVISION.
       PROGRAM-ID. SUB.
       PROCEDURE DIVISION.
           PERFORM UNKNOWN-IN-SUB-OF-A.
       END PROGRAM SUB.
       END PROGRAM A.
       IDENTIFICATION DIVISION.
       PROGRAM-ID. B.
       PROCEDURE DIVISION.
           STOP RUN.
       IDENTIFICATION DIVISION.
       PROGRAM-ID. SUB.
       PROCEDURE DIVISION.
           PERFORM UNKNOWN-IN-SUB-OF-B.
       END PROGRAM SUB.
       END PROGRAM B.
    |};
  [%expect {|
    prog.cob:5.19-5.31:
       2          IDENTIFICATION DIVISION.
       3          PROGRAM-ID. A.
       4          PROCEDURE DIVISION.
       5 >            PERFORM UNKNOWN-IN-A.
    ----                      ^^^^^^^^^^^^
       6          IDENTIFICATION DIVISION.
       7          PROGRAM-ID. SUB.
    >> Error: Unknown procedure-name 'UNKNOWN-IN-A'

    prog.cob:9.19-9.38:
       6          IDENTIFICATION DIVISION.
       7          PROGRAM-ID. SUB.
       8          PROCEDURE DIVISION.
       9 >            PERFORM UNKNOWN-IN-SUB-OF-A.
    ----                      ^^^^^^^^^^^^^^^^^^^
      10          END PROGRAM SUB.
      11          END PROGRAM A.
    >> Error: Unknown procedure-name 'UNKNOWN-IN-SUB-OF-A'

    prog.cob:19.19-19.38:
      16          IDENTIFICATION DIVISION.
      17          PROGRAM-ID. SUB.
      18          PROCEDURE DIVISION.
      19 >            PERFORM UNKNOWN-IN-SUB-OF-B.
    ----                      ^^^^^^^^^^^^^^^^^^^
      20          END PROGRAM SUB.
      21          END PROGRAM B.
    >> Error: Unknown procedure-name 'UNKNOWN-IN-SUB-OF-B' |}];;

let%expect_test "nested-program-structure" =
  let Cobol_typeck.Outputs.{ group; _ } =
    Prog_typeck.typeck {|
       IDENTIFICATION DIVISION.
       PROGRAM-ID. B.
       PROCEDURE DIVISION.
           STOP RUN.
       IDENTIFICATION DIVISION.
       PROGRAM-ID. SUB IS COMMON.
       PROCEDURE DIVISION.
           EXIT PROGRAM.
       IDENTIFICATION DIVISION.
       PROGRAM-ID. DEEP.
       END PROGRAM DEEP.
       END PROGRAM SUB.
       IDENTIFICATION DIVISION.
       PROGRAM-ID. AFTER.
       END PROGRAM AFTER.
       END PROGRAM B.
       IDENTIFICATION DIVISION.
       PROGRAM-ID. A.
       IDENTIFICATION DIVISION.
       PROGRAM-ID. SUB.
       END PROGRAM SUB.
       END PROGRAM A.
    |} |>
    Cobol_common.Diagnostics.show_n_forget ~set_status:false ~ppf:Fmt.stdout
      ~platform:Prog_common.platform
  in
  Cobol_unit.Group.iter begin fun { payload = u; _ } ->
    Pretty.out "%a%a@."
      Cobol_unit.Program.pp_unit_path (Cobol_unit.Program.unit_path u)
      Fmt.(option (any ": " ++ Cobol_ptree.pp_program_mode)) u.unit_program_mode
  end group;
  [%expect {|
    A
    A/SUB
    B
    B/AFTER
    B/SUB: COMMON
    B/SUB/DEEP |}];;
