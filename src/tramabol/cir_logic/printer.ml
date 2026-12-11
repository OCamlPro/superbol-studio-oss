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

open Types

let printers_for_extended_type type_name =
  let l = ref [] in
  (fun pp -> l := pp :: !l),
  (fun ppf e ->
     let rec aux = function
       | [] -> Pretty.print ppf "<%s>" type_name
       | pp :: tl -> try pp ppf e with Exit -> aux tl
     in
     aux !l)

let (register_runtime_error_printer: runtime_error Pretty.printer -> unit),
    pp_runtime_error =
  printers_for_extended_type "Cir_logic.Types.runtime_error"

let (register_runtime_operation_printer: runtime_operation Pretty.printer -> unit),
    pp_runtime_operation =
  printers_for_extended_type "Cir_logic.Types.runtime_operation"

let pp_runtime_errors ?platform ppf errors =
  NEL.iter ~f:begin fun e ->
    Option.iter begin fun loc ->
      Cobol_common.Srcloc.pp_srcloc_with_optional_caret ?platform ppf loc;
    end (Error.loc e);
    Pretty.print ppf "Error: @[%a@]@\n"
      pp_runtime_error e
  end errors

let pp_localized_runtime_errors ?platform ppf errors =
  NEL.iter ~f:begin fun { loc; error } ->
    Option.iter begin fun loc ->
      Cobol_common.Srcloc.pp_srcloc_with_optional_caret ?platform ppf loc;
    end loc;
    Pretty.print ppf "Error: @[%a@]@\n"
      pp_runtime_error error
  end errors

let pp_cobol_exception ppf : Cir_types.cobol_exception -> unit = function
  | Bound Subscript_out_of_bounds ->
      Pretty.print ppf "Bound@ error:@ subscript@ out@ of@ bounds"
  | Bound Invalid_refmod ->
      Pretty.print ppf "Bound@ error:@ invalid@ reference@ modification"
  | Size Division_by_zero ->
      Pretty.print ppf "Size@ error:@ division@ by@ zero"
  | Size Other_size_error ->
      Pretty.print ppf "Size@ error"

(* --- *)

let register_printers () =

  register_runtime_error_printer begin fun ppf -> function
    | Unsupported_runtime_operation o ->
        Pretty.print ppf "Unsupported@ runtime@ operation:@;%a"
          pp_runtime_operation o
    | Perform_stack_overflow { perform_stack_size } ->
        Pretty.print ppf "Stack@ overflow,@ possible@ PERFORM@ depth@ exceeded@ \
                          (stack@ size@ is@ %u)" perform_stack_size
    | Step_budget_exhausted { max_steps } ->
        Pretty.print ppf "Step@ budget@ exhausted@ (%u@ steps@ executed)"
          max_steps
    | Cobol_exception e ->
        pp_cobol_exception ppf e
    | _ ->
        raise Exit
  end
