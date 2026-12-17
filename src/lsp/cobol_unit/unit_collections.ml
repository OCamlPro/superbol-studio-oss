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

open Unit_types
open Unit_program
open Cobol_common.Srcloc.TYPES
open Cobol_common.Srcloc.INFIX

let compare_with_path u path =
  Cobol_common.Basics.NEL.compare String.compare (unit_path ~&u) path

(* Note: containing programs come before the programs they contain. *)
let compare_by_path u1 u2 =
  compare_with_path u1 (unit_path ~&u2)

module M = struct
  type t = cobol_unit with_loc
  let compare = compare_by_path
end

module SET: sig
  include Set.S with type elt = cobol_unit with_loc
                 and type t = Set.Make (M).t
  val find_by_path: unit_path -> t -> cobol_unit with_loc
  val assoc: (cobol_unit with_loc -> 'a) -> t -> 'a Map.Make (M).t
  val outermost: t -> t
end = struct
  include Set.Make (M)
  module MAP = Map.Make (M)

  let find_by_path path us =
    let u = find_first (fun u -> compare_with_path u path >= 0) us in
    if compare_with_path u path = 0 then u else raise Not_found
  let assoc f us =
    to_seq us |> Seq.map (fun u -> u, f u) |> MAP.of_seq

  let outermost us =
    filter (fun u -> not (is_nested ~&u)) us

end

module MAP: sig
  include Map.S with type key = cobol_unit with_loc
                 and type +'a t = 'a Map.Make (M).t
  val units: 'a t -> SET.t
  val find_by_path: unit_path -> 'a t -> cobol_unit with_loc * 'a
  val tabulate: (key -> 'a) -> SET.t -> 'a t
end = struct
  include Map.Make (M)
  let units map =
    to_seq map |> Seq.map fst |> SET.of_seq
  let find_by_path path map =
    let u, v = find_first (fun u -> compare_with_path u path >= 0) map in
    if compare_with_path u path = 0 then u, v else raise Not_found
  let tabulate f set =
    SET.fold (fun u map -> add u (f u) map) set empty
end

module PATH_MAP = Map.Make (struct
    type t = unit_path
    let compare = Cobol_common.Basics.NEL.compare String.compare
  end)
