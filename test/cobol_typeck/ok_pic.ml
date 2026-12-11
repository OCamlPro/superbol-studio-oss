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

open Prog_printer

let dotest = Typeck_testing.show_data

let%expect_test "numeric-pic-for-bin-usage" =
  dotest @@ prog "numeric-pic-for-bin-usage"
    ~working_storage:{|
       77 A PIC 99 USAGE BINARY.
       77 B PIC S9(6) USAGE COMP.
       77 C PIC S9(5)V9(2) USAGE PACKED-DECIMAL.
    |};
  [%expect {|
    prog.cob:4.7-4.32:
       1          PROGRAM-ID. numeric-pic-for-bin-usage.
       2          DATA DIVISION.
       3          WORKING-STORAGE SECTION.
       4 >        77 A PIC 99 USAGE BINARY.
    ----          ^^^^^^^^^^^^^^^^^^^^^^^^^
       5          77 B PIC S9(6) USAGE COMP.
       6          77 C PIC S9(5)V9(2) USAGE PACKED-DECIMAL.
    Item definition: {
      qualname: A
      offset: 0
      size: 8
      size-max: 8
      layout: {
        elementary
        usage: {
          binary
          category: NUMERIC(digits = 2, scale = 0, signed = false)
        }
      }
    }
    prog.cob:5.7-5.33:
       2          DATA DIVISION.
       3          WORKING-STORAGE SECTION.
       4          77 A PIC 99 USAGE BINARY.
       5 >        77 B PIC S9(6) USAGE COMP.
    ----          ^^^^^^^^^^^^^^^^^^^^^^^^^^
       6          77 C PIC S9(5)V9(2) USAGE PACKED-DECIMAL.
       7          PROCEDURE DIVISION.
    Item definition: {
      qualname: B
      offset: 0
      size: 32
      size-max: 32
      layout: {
        elementary
        usage: {
          binary
          category: NUMERIC(digits = 6, scale = 0, signed = true)
        }
      }
    }
    prog.cob:6.7-6.48:
       3          WORKING-STORAGE SECTION.
       4          77 A PIC 99 USAGE BINARY.
       5          77 B PIC S9(6) USAGE COMP.
       6 >        77 C PIC S9(5)V9(2) USAGE PACKED-DECIMAL.
    ----          ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
       7          PROCEDURE DIVISION.
       8
    Item definition: {
      qualname: C
      offset: 0
      size: 32
      size-max: 32
      layout: {
        elementary
        usage: {
          packed-decimal
          category: NUMERIC(digits = 7, scale = 2, signed = true)
        }
      }
    } |}];;

let%expect_test "signed-numeric-sizes" =
  dotest @@ prog "signed-numeric-sizes"
    ~working_storage:{|
       77 A PIC 9(5).
       77 B PIC S9(5).
       77 C PIC S9(5) SIGN IS LEADING.
       77 D PIC S9(5) SIGN IS LEADING SEPARATE.
       77 E PIC S9(5) SIGN IS TRAILING SEPARATE.
    |};
  [%expect {|
    prog.cob:4.7-4.21:
       1          PROGRAM-ID. signed-numeric-sizes.
       2          DATA DIVISION.
       3          WORKING-STORAGE SECTION.
       4 >        77 A PIC 9(5).
    ----          ^^^^^^^^^^^^^^
       5          77 B PIC S9(5).
       6          77 C PIC S9(5) SIGN IS LEADING.
    Item definition: {
      qualname: A
      offset: 0
      size: 40
      size-max: 40
      layout: {
        elementary
        usage: {
          display
          category: NUMERIC(digits = 5, scale = 0, signed = false)
        }
      }
    }
    prog.cob:5.7-5.22:
       2          DATA DIVISION.
       3          WORKING-STORAGE SECTION.
       4          77 A PIC 9(5).
       5 >        77 B PIC S9(5).
    ----          ^^^^^^^^^^^^^^^
       6          77 C PIC S9(5) SIGN IS LEADING.
       7          77 D PIC S9(5) SIGN IS LEADING SEPARATE.
    Item definition: {
      qualname: B
      offset: 0
      size: 40
      size-max: 40
      layout: {
        elementary
        usage: {
          display
          category: NUMERIC(digits = 5, scale = 0, signed = true)
          sign-position: trailing nonseparate
        }
      }
    }
    prog.cob:6.7-6.38:
       3          WORKING-STORAGE SECTION.
       4          77 A PIC 9(5).
       5          77 B PIC S9(5).
       6 >        77 C PIC S9(5) SIGN IS LEADING.
    ----          ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
       7          77 D PIC S9(5) SIGN IS LEADING SEPARATE.
       8          77 E PIC S9(5) SIGN IS TRAILING SEPARATE.
    Item definition: {
      qualname: C
      offset: 0
      size: 40
      size-max: 40
      layout: {
        elementary
        usage: {
          display
          category: NUMERIC(digits = 5, scale = 0, signed = true)
          sign-position: leading nonseparate
        }
      }
    }
    prog.cob:7.7-7.47:
       4          77 A PIC 9(5).
       5          77 B PIC S9(5).
       6          77 C PIC S9(5) SIGN IS LEADING.
       7 >        77 D PIC S9(5) SIGN IS LEADING SEPARATE.
    ----          ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
       8          77 E PIC S9(5) SIGN IS TRAILING SEPARATE.
       9          PROCEDURE DIVISION.
    Item definition: {
      qualname: D
      offset: 0
      size: 48
      size-max: 48
      layout: {
        elementary
        usage: {
          display
          category: NUMERIC(digits = 5, scale = 0, signed = true)
          sign-position: leading separate
        }
      }
    }
    prog.cob:8.7-8.48:
       5          77 B PIC S9(5).
       6          77 C PIC S9(5) SIGN IS LEADING.
       7          77 D PIC S9(5) SIGN IS LEADING SEPARATE.
       8 >        77 E PIC S9(5) SIGN IS TRAILING SEPARATE.
    ----          ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
       9          PROCEDURE DIVISION.
      10
    Item definition: {
      qualname: E
      offset: 0
      size: 48
      size-max: 48
      layout: {
        elementary
        usage: {
          display
          category: NUMERIC(digits = 5, scale = 0, signed = true)
          sign-position: trailing separate
        }
      }
    } |}];;

let%expect_test "pic-with-space-in-parens" =
  dotest @@ prog "pic-with-space-in-parens"
  ~working_storage:{|
            77 PAREN-PIC-0   PIC    X( 30 ).
            77 PAREN-PIC-1   PIC    9( 10 ).
            77 PAREN-PIC-2   PIC    X(2 ).
            77 PAREN-PIC-3   PIC    9( 2 )V9( 2 ).
            77 PAREN-PIC-4   PIC IS X( 30 ).
            77 PAREN-PIC-5   PIC IS 9( 10 ).
            77 PAREN-PIC-6   PIC IS X(2 ).
            77 PAREN-PIC-7   PIC IS 9( 2 )V9( 2 ).
  |};
[%expect {|
  prog.cob:4.7-4.39:
     1          PROGRAM-ID. pic-with-space-in-parens.
     2          DATA DIVISION.
     3          WORKING-STORAGE SECTION.
     4 >        77 PAREN-PIC-0   PIC    X( 30 ).
  ----          ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
     5               77 PAREN-PIC-1   PIC    9( 10 ).
     6               77 PAREN-PIC-2   PIC    X(2 ).
  Item definition: {
    qualname: PAREN-PIC-0
    offset: 0
    size: 240
    size-max: 240
    layout: {
      elementary
      usage: {
        display
        category: ALPHANUMERIC(30)
      }
    }
  }
  prog.cob:5.12-5.44:
     2          DATA DIVISION.
     3          WORKING-STORAGE SECTION.
     4          77 PAREN-PIC-0   PIC    X( 30 ).
     5 >             77 PAREN-PIC-1   PIC    9( 10 ).
  ----               ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
     6               77 PAREN-PIC-2   PIC    X(2 ).
     7               77 PAREN-PIC-3   PIC    9( 2 )V9( 2 ).
  Item definition: {
    qualname: PAREN-PIC-1
    offset: 0
    size: 80
    size-max: 80
    layout: {
      elementary
      usage: {
        display
        category: NUMERIC(digits = 10, scale = 0, signed = false)
      }
    }
  }
  prog.cob:6.12-6.42:
     3          WORKING-STORAGE SECTION.
     4          77 PAREN-PIC-0   PIC    X( 30 ).
     5               77 PAREN-PIC-1   PIC    9( 10 ).
     6 >             77 PAREN-PIC-2   PIC    X(2 ).
  ----               ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
     7               77 PAREN-PIC-3   PIC    9( 2 )V9( 2 ).
     8               77 PAREN-PIC-4   PIC IS X( 30 ).
  Item definition: {
    qualname: PAREN-PIC-2
    offset: 0
    size: 16
    size-max: 16
    layout: {
      elementary
      usage: {
        display
        category: ALPHANUMERIC(2)
      }
    }
  }
  prog.cob:7.12-7.50:
     4          77 PAREN-PIC-0   PIC    X( 30 ).
     5               77 PAREN-PIC-1   PIC    9( 10 ).
     6               77 PAREN-PIC-2   PIC    X(2 ).
     7 >             77 PAREN-PIC-3   PIC    9( 2 )V9( 2 ).
  ----               ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
     8               77 PAREN-PIC-4   PIC IS X( 30 ).
     9               77 PAREN-PIC-5   PIC IS 9( 10 ).
  Item definition: {
    qualname: PAREN-PIC-3
    offset: 0
    size: 32
    size-max: 32
    layout: {
      elementary
      usage: {
        display
        category: NUMERIC(digits = 4, scale = 2, signed = false)
      }
    }
  }
  prog.cob:8.12-8.44:
     5               77 PAREN-PIC-1   PIC    9( 10 ).
     6               77 PAREN-PIC-2   PIC    X(2 ).
     7               77 PAREN-PIC-3   PIC    9( 2 )V9( 2 ).
     8 >             77 PAREN-PIC-4   PIC IS X( 30 ).
  ----               ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
     9               77 PAREN-PIC-5   PIC IS 9( 10 ).
    10               77 PAREN-PIC-6   PIC IS X(2 ).
  Item definition: {
    qualname: PAREN-PIC-4
    offset: 0
    size: 240
    size-max: 240
    layout: {
      elementary
      usage: {
        display
        category: ALPHANUMERIC(30)
      }
    }
  }
  prog.cob:9.12-9.44:
     6               77 PAREN-PIC-2   PIC    X(2 ).
     7               77 PAREN-PIC-3   PIC    9( 2 )V9( 2 ).
     8               77 PAREN-PIC-4   PIC IS X( 30 ).
     9 >             77 PAREN-PIC-5   PIC IS 9( 10 ).
  ----               ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    10               77 PAREN-PIC-6   PIC IS X(2 ).
    11               77 PAREN-PIC-7   PIC IS 9( 2 )V9( 2 ).
  Item definition: {
    qualname: PAREN-PIC-5
    offset: 0
    size: 80
    size-max: 80
    layout: {
      elementary
      usage: {
        display
        category: NUMERIC(digits = 10, scale = 0, signed = false)
      }
    }
  }
  prog.cob:10.12-10.42:
     7               77 PAREN-PIC-3   PIC    9( 2 )V9( 2 ).
     8               77 PAREN-PIC-4   PIC IS X( 30 ).
     9               77 PAREN-PIC-5   PIC IS 9( 10 ).
    10 >             77 PAREN-PIC-6   PIC IS X(2 ).
  ----               ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    11               77 PAREN-PIC-7   PIC IS 9( 2 )V9( 2 ).
    12          PROCEDURE DIVISION.
  Item definition: {
    qualname: PAREN-PIC-6
    offset: 0
    size: 16
    size-max: 16
    layout: {
      elementary
      usage: {
        display
        category: ALPHANUMERIC(2)
      }
    }
  }
  prog.cob:11.12-11.50:
     8               77 PAREN-PIC-4   PIC IS X( 30 ).
     9               77 PAREN-PIC-5   PIC IS 9( 10 ).
    10               77 PAREN-PIC-6   PIC IS X(2 ).
    11 >             77 PAREN-PIC-7   PIC IS 9( 2 )V9( 2 ).
  ----               ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    12          PROCEDURE DIVISION.
    13
  Item definition: {
    qualname: PAREN-PIC-7
    offset: 0
    size: 32
    size-max: 32
    layout: {
      elementary
      usage: {
        display
        category: NUMERIC(digits = 4, scale = 2, signed = false)
      }
    }
  } |}]

(** Shows the size in bytes of each elementary item. *)
let show_byte_sizes contents =
  Prog_typeck.typeck contents |>
  Cobol_common.Diagnostics.show_n_forget ~set_status:false ~ppf:Fmt.stdout
    ~platform:Prog_common.platform |>
  begin fun Cobol_typeck.Outputs.{ group; _ } ->
    Cobol_unit.Visitor.fold_unit_group object
      inherit [unit] Cobol_unit.Visitor.folder
      method! fold_item_definition' { payload = def; _ } () =
        Cobol_common.Visitor.skip_children @@
        match def with
        | Field { field_qualname = Some name; field_size;
                  field_layout = Elementary_field _; _ } ->
            Pretty.out "%a: %d@."
              Cobol_ptree.pp_qualname' name
              (Cobol_data.Memory.as_bytes field_size)
        | _ ->
            ()
    end group ()
  end

(* The sizes of the two tests below are the ones GnuCOBOL gives, except for
   E1 and E2, where it does not count the sign of the exponent. *)

let%expect_test "edited-item-sizes" =
  show_byte_sizes @@ prog "edited-item-sizes"
    ~working_storage:{|
       77 X1 PIC XX/XX.
       77 X2 PIC X(3)BX(2).
       77 X3 PIC X(2)0X(2).
       77 A1 PIC A(2)BA(2).
       77 N1 PIC 9(3)B9(3).
       77 N2 PIC 9(2)/9(2)/9(4).
       77 N3 PIC 0009.
       77 Z1 PIC ZZ9.99.
       77 Z2 PIC **9.99.
       77 Z3 PIC ZZ,ZZ9.
       77 Z4 PIC Z(3),Z(3).ZZ.
       77 Z5 PIC Z(4).
       77 S1 PIC +9(3).
       77 S2 PIC 9(3)-.
       77 S3 PIC -9(3).99.
       77 S4 PIC 9(3).99+.
       77 S5 PIC 9(3)CR.
       77 S6 PIC 9(3)DB.
       77 F1 PIC -(4)9.
       77 F2 PIC +(5).
       77 F3 PIC ++,++9.99.
       77 C1 PIC $9(3).99.
       77 C2 PIC $(5).
       77 C3 PIC $$,$$9.99.
       77 C4 PIC $$$$.99CR.
       77 C5 PIC $ZZ9.99-.
       77 E1 PIC +9.99E+99.
       77 E2 PIC 9.9E+99.
    |};
  [%expect {|
    X1: 5
    X2: 6
    X3: 5
    A1: 5
    N1: 7
    N2: 10
    N3: 4
    Z1: 6
    Z2: 6
    Z3: 6
    Z4: 10
    Z5: 4
    S1: 4
    S2: 4
    S3: 7
    S4: 7
    S5: 5
    S6: 5
    F1: 5
    F2: 5
    F3: 9
    C1: 7
    C2: 5
    C3: 9
    C4: 9
    C5: 8
    E1: 9
    E2: 7 |}];;

let%expect_test "scaled-item-sizes" =
  show_byte_sizes @@ prog "scaled-item-sizes"
    ~working_storage:{|
       77 D1 PIC 9(3)PP.
       77 D2 PIC VPP999.
       77 D3 PIC S9(3)PP.
       77 D4 PIC S9(3)PP SIGN LEADING SEPARATE.
       77 D5 PIC ZZ9PP.
       77 P1 PIC 9(3)PP COMP-3.
       77 P2 PIC VPP999 COMP-3.
       77 P3 PIC SPP9(3) COMP-3.
       77 P4 PIC 9(3)PP COMP-6.
    |};
  [%expect {|
    D1: 3
    D2: 3
    D3: 3
    D4: 4
    D5: 3
    P1: 2
    P2: 2
    P3: 2
    P4: 2 |}];;
