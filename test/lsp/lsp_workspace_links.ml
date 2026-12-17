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

(** Workspace links of open documents: copies, calls and entries. *)

open Lsp_caching                         (* layout, server, write, open_doc... *)

module LSP = Cobol_lsp
module LINKS = LSP.Workspace_links

(* OUTER is copied twice, and copies INNER: the program lines of the calls they
   hold tell which COPY of the program brings each one in. *)
let prog = {cobol|
       IDENTIFICATION DIVISION.
       PROGRAM-ID. prog.
       PROCEDURE DIVISION.
           CALL "direct".
           COPY "OUTER".
           COPY "OUTER".
           ENTRY "alt".
           STOP RUN.
|cobol}

let outer = {cobol|
           CALL "from-outer".
           COPY "INNER".
|cobol}

let inner = {cobol|
           CALL "from-inner".
|cobol}

let make_project () =
  let projdir =
    Superbol_testutils.Tempdir.make_n_enter "superbol-workspace-links" in
  ignore (write ~projdir layout.project_config_filename "");
  ignore (write ~projdir "OUTER.cpy" outer);
  ignore (write ~projdir "INNER.cpy" inner);
  ignore (write ~projdir "prog.cob" prog);
  projdir

let print_links (filename, LINKS.{ entries; copies; calls }) =
  let base = Filename.basename in
  Pretty.out "@[<v>%s:@;" (base filename);
  Array.iter begin fun LINKS.{ entry_name; entry_program; entry_line } ->
    Pretty.out "entry %s of %s at %d@;" entry_name entry_program entry_line
  end entries;
  Array.iter begin fun LINKS.{ copybook; found; copy_file; copy_line;
                               program_line } ->
    Pretty.out "copy %s%s in %s:%d, program line %d@;" (base copybook)
      (if found then "" else " (missing)") (base copy_file) copy_line
      program_line
  end copies;
  Array.iter begin fun LINKS.{ caller; target; call_file; call_line;
                               call_program_line } ->
    Pretty.out "call %s from %s in %s:%d, program line %d@;"
      (match target with Static s -> s | Dynamic s -> "(" ^ s ^ ")")
      caller (base call_file) call_line call_program_line
  end calls;
  Pretty.out "@]@."

let%expect_test "links of open documents" =
  let projdir = make_project () in
  let server = open_doc (server ()) ~projdir "prog.cob" in
  ignore [%expect.output];
  List.iter print_links (LSP.Server.workspace_links server);
  [%expect {|
    prog.cob:
    entry prog of prog at 2
    entry alt of prog at 7
    copy INNER.cpy in OUTER.cpy:2, program line 5
    copy OUTER.cpy in prog.cob:5, program line 5
    copy INNER.cpy in OUTER.cpy:2, program line 6
    copy OUTER.cpy in prog.cob:6, program line 6
    call direct from prog in prog.cob:4, program line 4
    call from-outer from prog in OUTER.cpy:1, program line 5
    call from-inner from prog in INNER.cpy:1, program line 5
    call from-outer from prog in OUTER.cpy:1, program line 6
    call from-inner from prog in INNER.cpy:1, program line 6 |}]
