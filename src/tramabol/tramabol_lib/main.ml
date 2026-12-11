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

open Ezcmd.V2
open EZCMD.TYPES

open Superbol_free_lib.Common_args

let platform = Superbol_platform.record

let parse_n_typeck { preproc_options; parser_options; platform; _ } filename =
  let filename = Option.value ~default:"" filename in
  let typeck_options =
    let module H = Superbol_project.Hardcoded_assumptions in
    Cobol_typeck.Config.from_cobol_config parser_options.config
      ~target_byte_order:H.machine_byte_order
  in
  Cobol_preproc.Input.from ~filename ~platform ~f:begin fun input ->
    Cobol_preproc.preprocessor ~options:preproc_options input |>
    Cobol_parser.parse_simple ~options:parser_options |>
    Cobol_parser.Outputs.translate_diags |>
    Cobol_common.Diagnostics.more_result ~f:begin fun ptree ->
      Cobol_typeck.compilation_group ptree ~options:typeck_options |>
      Cobol_typeck.Results.translate_diags
    end |>
    Cobol_common.Diagnostics.show_diags ~platform ~exit_on_error:true
  end

let fatal_exceptions ~fatal_division_by_zero ~fatal_size_error
  : Cir_types.cobol_exception -> bool = function
  | Size Division_by_zero -> fatal_division_by_zero || fatal_size_error
  | Size Other_size_error -> fatal_size_error
  | e -> Cir_builder.Types.default_fatal_exceptions e

let options ~max_steps ~fatal_division_by_zero ~fatal_size_error =
  Cobol_interp.Main.{
    default_options with
    fatal_exceptions =
      fatal_exceptions ~fatal_division_by_zero ~fatal_size_error;
    run_options = { default_options.run_options with max_steps };
  }

let run ~options (typeck_outputs: Cobol_typeck.Outputs.t) =
  match Cobol_interp.Main.run_group ~options typeck_outputs.group with
  | Ok status ->
      Pretty.error "Terminated with status: %d@." status;
      Cobol_common.exit ~status ()
  | Error errors ->
      Cobol_interp.Printer.pp_errors ~platform Fmt.stderr errors;
      Cobol_common.exit ~status:1 ()

let show ~options (typeck_outputs: Cobol_typeck.Outputs.t) =
  match
    Cobol_interp.Main.print_group ~options Fmt.stdout typeck_outputs.group
  with
  | Ok () ->
      Cobol_common.exit ()
  | Error errors ->
      Cir_builder.Printer.pp_errors ~platform Fmt.stderr errors;
      Cobol_unit.Printer.pp_group Fmt.stderr typeck_outputs.group;
      Cobol_common.exit ~status:1 ()

let main ?style_renderer ?utf_8 () =
  Cobol_common.init_default_exn_printers ();
  Pretty.init_formatters ?style_renderer ?utf_8 ();
  Printexc.record_backtrace true;
  let file = ref None
  and common, common_args = Superbol_free_lib.Common_args.get ()
  and show_only = ref false
  and max_steps = ref None
  and fatal_division_by_zero = ref false
  and fatal_size_error = ref false in
  let args =
    common_args @ [
      [],
      Arg.Anon (0, fun f -> file := Some f),
      EZCMD.info ~docv:"FILE" "COBOL file to interpret";

      ["show"], Arg.Set show_only,
      EZCMD.info ~docv:"BOOL" "Dump TramaBOL's internal representation, and then \
                               exit";

      ["max-steps"], Arg.Int (fun n -> max_steps := Some n),
      EZCMD.info ~docv:"N" "Abort execution after $(docv) steps";

      ["fatal-division-by-zero"], Arg.Set fatal_division_by_zero,
      EZCMD.info "Abort execution on any division by zero that is not guarded by \
                  an ON SIZE ERROR phrase";

      ["fatal-size-error"], Arg.Set fatal_size_error,
      EZCMD.info "Abort execution on any size error, including any division by \
                  zero, that is not guarded by an ON SIZE ERROR phrase";
    ]
  in
  EZCMD.main ~version:Version.version @@
  EZCMD.sub "tramabol" ~doc:"interpreter for COBOL programs" ~args @@
  begin fun () ->
    let parser_outputs = parse_n_typeck (common ()) !file in
    let options =
      options ~max_steps:!max_steps
        ~fatal_division_by_zero:!fatal_division_by_zero
        ~fatal_size_error:!fatal_size_error
    in
    if !show_only
    then show ~options parser_outputs
    else run ~options parser_outputs
  end
