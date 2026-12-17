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

(** Lookup of data items that are visible from a compilation unit *)

open Unit_types

(** [find_binding qn data] finds the item that [qn] designates, along with the
    path of the containing program that declares it as GLOBAL, or [None] if the
    unit declares the item itself.  Items of the unit hide those of containing
    programs.

    @raise Not_found if there is no such item
    @raise Unit_resolver_map.Ambiguous if several items of the first program
    that declares any match [qn]. *)
let find_binding qn { data_items; data_inherited; _ } =
  let rec find_inherited = function
    | [] ->
        raise Not_found
    | { inherited_from; inherited_items } :: tl ->
        match Unit_resolver_map.find_binding qn inherited_items with
        | binding -> binding, Some inherited_from
        | exception Not_found -> find_inherited tl
  in
  match Unit_resolver_map.find_binding qn data_items.named with
  | binding -> binding, None
  | exception Not_found -> find_inherited data_inherited

let find qn data =
  (fst @@ find_binding qn data).Unit_resolver_map.value

(** Items of containing programs that no other item hides. *)
let visible_inherited_items data =
  let is_visible Unit_resolver_map.{ full_qn; value } =
    match find full_qn data with
    | value' -> value == value'
    | exception (Not_found | Unit_resolver_map.Ambiguous _) -> false
  in
  List.concat_map begin fun { inherited_items; _ } ->
    Unit_resolver_map.fold inherited_items []
      ~f:(fun b acc -> if is_visible b then b.value :: acc else acc)
  end data.data_inherited
