#2 "src/tramabol/ezlibcob/v1_trailer.ml"
(**************************************************************************)
(*                                                                        *)
(*                        SuperBOL OSS Studio                             *)
(*                                                                        *)
(*  Copyright (c) 2022-2026 OCamlPro SAS                                  *)
(*                                                                        *)
(* All rights reserved.                                                   *)
(* This source code is licensed under the GNU Affero General Public       *)
(* License version 3 found in the LICENSE.md file in the root directory   *)
(* of this source tree.                                                   *)
(*                                                                        *)
(**************************************************************************)

(** [cob_decimal_sign d] is the sign of [d]: [-1], [0], or [1]. *)
external cob_decimal_sign : CobDecimal.t cptr -> int =
  "ml_cob_decimal_sign" [@@noalloc]
