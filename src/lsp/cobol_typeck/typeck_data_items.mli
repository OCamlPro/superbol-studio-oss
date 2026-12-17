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

open Cobol_common.Srcloc.TYPES

type output =
  {
    definitions: Cobol_unit.Types.data_definitions;
    references: Typeck_outputs.qualrefmap;
    globals: Cobol_data.Types.data_definition Cobol_unit.Resolver_map.t;
    (** own items that contained programs can refer to *)
  }

val of_compilation_unit
  : options: Typeck_config.options
  -> inherited: Cobol_unit.Types.inherited_data list
  -> Cobol_unit.Types.unit_env
  -> Cobol_ptree.compilation_unit with_loc
  -> output * Typeck_diagnostics.t
