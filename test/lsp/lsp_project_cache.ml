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


(** Tests for the persistent representation of a project.

    What is checked here is that a cached project can be serialised {e without}
    [Marshal.Closures], and comes back intact.  A payload carrying code pointers
    is only valid for the byte-identical executable, and reading one from any
    other build is undefined behaviour rather than a miss --- which is why the
    COBOL configuration is cached as the name of its dialect and rebuilt on the
    way back in.

    The dialect is left at its default throughout, so that these tests do not
    depend on which GnuCOBOL configuration files happen to be installed. *)

open Lsp_testing
open Ez_file.V1
open EzFile.OP

let layout = Superbol_project.Layout.default

let toml =
  "[cobol]\n\
   source-format = \"free\"\n\
   copyexts = [\"cpy\", \"CPY\"]\n"

let describe project =
  let config = LSP.Project.config project in
  Printf.sprintf "dialect %s, format %s, copyexts %s"
    (Cobol_dialect.Id.to_string @@ Cobol_config.dialect config.cobol_config)
    (match config.source_format with
     | Cobol_config.Auto -> "auto"
     | Cobol_config.SF _ -> "fixed by the project")
    (String.concat "," config.libexts)

let%expect_test "a cached project carries no functional value" =
  let { projdir; end_with_postproc }, _ = make_lsp_project ~toml () in
  let cached = LSP.Project.to_cache (LSP.Project.in_existing_dir projdir ~layout) in
  (* Serialising without [Closures] raises as soon as anything reachable is a
     functional value, which is exactly what this asserts against. *)
  begin match Marshal.to_string cached [] with
    | _ -> print_endline "serialised with no closures"
    | exception Invalid_argument msg -> Printf.printf "refused: %s\n" msg
  end;
  end_with_postproc "";
  [%expect {| serialised with no closures |}];;

let%expect_test "a project survives the round trip" =
  let { projdir; end_with_postproc }, _ = make_lsp_project ~toml () in
  let project = LSP.Project.in_existing_dir projdir ~layout in
  Printf.printf "before: %s\n" (describe project);
  let restored =
    LSP.Project.of_cache ~rootdir:(LSP.Project.rootdir project) ~layout @@
    Marshal.from_string (Marshal.to_string (LSP.Project.to_cache project) []) 0
  in
  Printf.printf "after:  %s\n" (describe restored);
  end_with_postproc "";
  [%expect {|
    before: dialect default, format fixed by the project, copyexts cpy,CPY
    after:  dialect default, format fixed by the project, copyexts cpy,CPY |}];;

let%expect_test "a dialect given as a .conf file survives the round trip from/to \
                 the client" =
  let { projdir; end_with_postproc }, _ = make_lsp_project () in
  let conf = projdir // "my.conf" in
  EzFile.write_text_file conf "name: \"mf-strict\"\n";
  EzFile.write_text_file (projdir // layout.project_config_filename)
    (Pretty.to_string "[cobol]\ndialect = %S\n" conf);
  let describe ppf project =
    let config = LSP.Project.config project in
    Pretty.print ppf "%s (%s)"
      config.dialect_name
      (Cobol_dialect.Id.to_string @@ Cobol_config.dialect config.cobol_config)
  in
  let project = LSP.Project.in_existing_dir projdir ~layout in
  (* As if changed by the client: *)
  ignore (Superbol_project.reload_config project
            ~platform:Superbol_platform.record);
  let reported =
    Yojson.Safe.Util.(to_string @@ member "cobol.dialect" @@
                      LSP.Project.get_project_config project)
  and written =
    (* As the command that writes the project configuration does. *)
    Superbol_project.save_config project;
    EzFile.read_text_file (projdir // layout.project_config_filename)
  in
  let restored =
    LSP.Project.of_cache ~rootdir:(LSP.Project.rootdir project) ~layout @@
    Marshal.from_string (Marshal.to_string (LSP.Project.to_cache project) []) 0
  in
  Pretty.out "before:   %a@." describe project;
  Pretty.out "reported: %s@." reported;
  Pretty.out "written:  @[%a@]@." Fmt.lines written;
  Pretty.out "after:    %a@." describe restored;
  end_with_postproc  [%expect.output];
  [%expect {|
    before:   __rootdir__/my.conf (mf-strict)
    reported: __rootdir__/my.conf
    written:  [cobol]
              dialect = "__rootdir__/my.conf"
              #Default source reference-format
              source-format = "auto"
              #Per-extension source reference-format overrides
              source-format-by-extension = [  ]
              #Copybook filename extensions
              copyexts = [ "cpy", "cbl", "cob" ]
              #Directories that hold no source file to consider in project-wide operations: names of directories (anywhere in the project), or paths relative to the project root
              exclude-dirs = [ "_build", "_opam", "node_modules" ]
              #Treat lines with an asterisk in the first column as comments in FIXED, COBOL85, and VARIABLE source formats (like GnuCOBOL's `-fmfcomment`)
              mf-comment = false
              #Where to find copybooks
              [[cobol.copybooks]]
              file-relative = false
              dir = "."
              #Indenter configuration
              [cobol.indent]
    after:    __rootdir__/my.conf (mf-strict) |}];;

let%expect_test "configuration files are read through the platform" =
  let contents = ref (Some "[cobol]\nsource-format = \"free\"\n") in
  let platform =
    { Superbol_platform.record with
      read_text_file = begin fun file ->
        match !contents with
        | Some text -> text
        | None -> raise @@ Sys_error (file ^ ": no such file")
      end;
      stat_file = begin fun ?follow:_ _ ->
        Option.map (fun text ->
            Cobol_common.Platform.TYPES.{ file_kind = Regular_file;
                                          file_mtime = 0.;
                                          file_size = String.length text })
          !contents
      end }
  in
  (* Holds no configuration file. *)
  let rootdir =
    Superbol_project.rootdir_at ~dirname:(Filename.get_temp_dir_name ()) in
  let layout = Superbol_project.Layout.default in
  let { result = project; _ }: _ Cobol_common.Diagnostics.with_diags =
    Superbol_project.for_ ~platform ~rootdir ~layout in
  let show step =
    Printf.printf "%s: %s, outdated: %b\n" step
      (Yojson.Safe.to_string @@ Yojson.Safe.Util.member "cobol.sourceFormat" @@
       Cobol_lsp.Project.get_project_config project)
      (Superbol_project.has_outdated_config ~platform project)
  in
  let reload () =
    ignore @@ Superbol_project.reload_config ~platform project in
  show "loaded";
  contents := Some "[cobol]\nsource-format = \"fixed\"\n";
  show "changed";
  reload ();
  show "reloaded";
  contents := None;
  show "deleted";
  reload ();
  show "reloaded";
  [%expect {|
    loaded: "free", outdated: false
    changed: "free", outdated: true
    reloaded: "fixed", outdated: false
    deleted: "fixed", outdated: true
    reloaded: "auto", outdated: false |}]
