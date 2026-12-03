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

let condition ~vm (c: _ condition) () : (state * bool, _) result =
  match c with
  | Cond_compare { left; relation; right } ->
      let* (), a = Field.access_field_reference ~vm left () in
      let* (), b = Field.access_field_reference ~vm right () in
      Ok ((), holds relation @@ S32.to_int_unsafe @@ cob_cmp a b)
  | Cond_class { subject; class_test = t } ->
      let* (), f = Field.access_field_reference ~vm subject () in
      Ok ((), S32.(compare (class_test t f) zero) <> 0)
