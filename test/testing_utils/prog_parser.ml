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

let preproc ?source_format ?copybooks ?(filename = "prog.cob") contents =
  Cobol_common.Srcloc.TESTING.register_file_contents ~filename contents;
  Cobol_preproc.Input.string ~filename contents |>
  Cobol_preproc.preprocessor
    ~options:(Prog_preproc.options ~verbose:false ?source_format ?copybooks ())

let options ?(verbose = false) () =
  {
    Cobol_parser.Options.default with
    verbose;
    recovery = EnableRecovery { silence_benign_recoveries = true }
  }


let show_parsed_tokens ?(parser_options = options ())
    ?(with_locations = false) ?source_format ?filename contents =
  let { result = WithArtifacts (_, { tokens; _ }); _ } =
    preproc ?source_format ?filename contents |>
    Cobol_parser.parse_with_artifacts ~options:parser_options
  in
  (if with_locations
   then Cobol_parser.Tokens.pp'_list_with_loc_info ~fsep:"@\n"
   else Cobol_parser.Tokens.pp'_list) Fmt.stdout (Lazy.force tokens)

let show_diagnostics ?(parser_options = options ())
    ?source_format ?filename contents =
  preproc ?source_format ?filename contents |>
  Cobol_parser.parse_simple ~options:parser_options |>
  Cobol_parser.Outputs.sink_result ~set_status:false ~ppf:Fmt.stdout
    ~platform:Prog_common.platform

let parse ?(parser_options = options ())
    ?source_format ?copybooks ?filename contents =
  preproc ?source_format ?copybooks ?filename contents |>
  Cobol_parser.parse_simple ~options:parser_options

let just_parse ?parser_options ?source_format ?copybooks ?filename contents =
  ignore @@ parse ?parser_options ?source_format ?copybooks ?filename contents

(** [reparse contents] parses [contents], prints the resulting parse tree,
    parses the printed program again, and compares both parse trees.  It
    shows the diagnostics of the first parse, and shows the printed program
    when the second parse fails or gives a different parse tree. *)
let reparse ?(parser_options = options ())
    ?source_format ?copybooks ?filename contents =
  let output = parse ~parser_options ?source_format ?copybooks ?filename
      contents in
  Cobol_parser.Outputs.sink_result ~set_status:false ~ppf:Fmt.stdout
    ~platform:Prog_common.platform output;
  match output with
  | { result = Only None; _ } ->
      Pretty.out "Parse: Failure@."
  | { result = Only Some cg; _ } ->
      let printed =
        Pretty.to_string "@[%a@]@." Cobol_ptree.pp_compilation_group cg in
      match parse ~parser_options ~source_format:Cobol_config.(SF SFFree)
              ~filename:"reparsed.cob" printed with
      | { result = Only Some cg'; _ }
        when Cobol_ptree.compare_compilation_group cg cg' = 0 ->
          Pretty.out "Reparse: OK@."
      | { result = Only Some _; _ } ->
          Pretty.out "Reparse: Different:@\n%s" printed
      | { result = Only None; _ } ->
          Pretty.out "Reparse: Failure:@\n%s" printed
