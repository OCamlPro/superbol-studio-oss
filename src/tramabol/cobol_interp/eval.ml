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

open Ezlibcob.V1
open Cir_types
open Types

open Cir_logic.Syntax

let holds relation c =
  match relation with
  | Equal -> c = 0
  | Less -> c < 0
  | Greater -> c > 0

let class_test = function
  | Is_numeric -> cob_is_numeric
  | Is_alphabetic -> cob_is_alpha
  | Is_alphabetic_lower -> cob_is_lower
  | Is_alphabetic_upper -> cob_is_upper

let with_decimal f =
  let d = CobDecimal.create () in
  cob_decimal_init d;
  Fun.protect (fun () -> f d)
    ~finally:(fun () -> cob_decimal_clear d; CobDecimal.free d)

let decimal_operation = function
  | Plus -> cob_decimal_add
  | Minus -> cob_decimal_sub
  | Times -> cob_decimal_mul
  | Divide -> cob_decimal_div
  | Power -> cob_decimal_pow

(** Exception codes from libcob's [exception.def]. *)
let ec_size_class = 0x1000                             (* EC-SIZE, any *)
let ec_size_zero_divide = 0x1007                       (* EC-SIZE-ZERO-DIVIDE *)

(** Location of the first [/] operator that divided by zero, in the last
    operation run with {!raising}. *)
let first_zero_division_loc = ref None

(** Clears the current exceptions, then runs [f].  Call it before the
    operation evaluates any arithmetic expression. *)
let raising f =
  cob_reset_exception_code ();
  first_zero_division_loc := None;
  f ()

(** Tells whether the last operation run with {!raising} raised an exception
    that satisfies [c]. *)
let exception_raised (c: exception_condition) =
  let code = cob_get_exception_code () in
  match c with
  | Size_condition Any_size_error ->
      code land 0xff00 = ec_size_class
  | Size_condition Division_by_zero_raised ->
      code = ec_size_zero_divide
  | Size_condition Division_by_zero_raised_at loc ->
      code = ec_size_zero_divide && !first_zero_division_loc = Some loc

(** Evaluates [e] into [d].  A division by zero gives NaN and sets
    EC-SIZE-ZERO-DIVIDE.  {!first_zero_division_loc} records the first one.
    Once [d] is NaN, later divisions by zero leave the exception code
    unchanged. *)
let rec arithmetic ~vm d e =
  match e with
  | Arith_operand f ->
      let+ (), f = Field.access_field_reference ~vm f () in
      cob_decimal_set_field d f
  | Arith_negation e ->
      let* () = arithmetic ~vm d e in
      with_decimal begin fun m ->
        cob_decimal_set_llint m (S64.of_int64 (-1L));
        Ok (cob_decimal_mul d m)
      end
  | Arith_binop { left; operator; right; loc } ->
      let* () = arithmetic ~vm d left in
      with_decimal begin fun d' ->
        let+ () = arithmetic ~vm d' right in
        decimal_operation operator d d';
        if operator = Divide && !first_zero_division_loc = None &&
           cob_get_exception_code () = ec_size_zero_divide
        then first_zero_division_loc := Some loc
      end

let condition ~vm (c: _ condition) () : (state * bool, _) result =
  match c with
  | Cond_compare { left; relation; right } ->
      let* (), a = Field.access_field_reference ~vm left () in
      let* (), b = Field.access_field_reference ~vm right () in
      Ok ((), holds relation @@ S32.to_int_unsafe @@ cob_cmp a b)
  | Cond_numeric_compare { left; relation; right } ->
      raising @@ fun () ->
      with_decimal begin fun a ->
        with_decimal begin fun b ->
          let* () = arithmetic ~vm a left in
          let+ () = arithmetic ~vm b right in
          (), holds relation @@ S32.to_int_unsafe @@ cob_decimal_cmp a b
        end
      end
  | Cond_class { subject; class_test = t } ->
      let* (), f = Field.access_field_reference ~vm subject () in
      Ok ((), S32.(compare (class_test t f) zero) <> 0)
  | Cond_exception_raised c ->
      Ok ((), exception_raised c)
