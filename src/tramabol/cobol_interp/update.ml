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

open Cir_logic.Syntax

(* --- *)

let move ~vm:_ value ~into state =
  cob_move value into;
  Ok state

let store_option flag =
  CobStoreOpt.(to_int @@ enc flag)

let store_options ~rounded ~keep_on_size_error =
  S32.of_int_unsafe @@
  (if rounded then store_option COB_STORE_ROUND else 0) lor
  (if keep_on_size_error then store_option COB_STORE_KEEP_ON_OVERFLOW else 0)

let arithmetic ~vm operator operand ~targets ~keep_on_size_error state =
  Eval.raising @@ fun () ->
  NEL.fold_left ~f:begin fun state { target; rounded } ->
    let* state in
    let+ state, target = Cir_logic.Main.eval_field_ref ~vm state target in
    let options = store_options ~rounded ~keep_on_size_error in
    begin match operator with
      | Add -> cob_add target operand options
      | Subtract -> cob_sub target operand options
    end;
    state
  end (Ok state) targets

let compute ~options ~vm expression ~targets ~keep_on_size_error state =
  Eval.raising @@ fun () ->
  Eval.with_decimal begin fun d ->
    let+ () =
      Eval.arithmetic ~options ~guarded:keep_on_size_error ~vm d expression
    in
    NEL.iter targets ~f:begin fun (target, rounded) ->
      let options = store_options ~rounded ~keep_on_size_error in
      ignore (cob_decimal_get_field d target options : S32.t)
    end;
    state
  end
