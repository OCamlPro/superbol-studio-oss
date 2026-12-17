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

(** Client settings that the LSP server saves in projects.  Programs that run
    without a client use them to configure projects the same way. *)

type t =
  {
    cobol_settings: (string * Yojson.Safe.t) list option;
    (** The [superbol.cobol] section *)
    file_encoding: Cobol_common.Text_encoding.t option;
    (** The encoding the client reads files with *)
  }

val none: t

(** [filename ~layout project] is the file that holds the settings of [project],
    in its working directory.  [None] if [layout] does not allow one. *)
val filename: layout: Superbol_project.layout -> Lsp_project.t -> string option

(** [save ~platform ~layout settings project] writes the file if [settings]
    changed, or removes it if [settings] is {!none}.  Does nothing if [layout]
    does not allow the file. *)
val save
  : platform: Cobol_common.Platform.TYPES.platform
  -> layout: Superbol_project.layout
  -> t -> Lsp_project.t -> (unit, string) result

(** [load ~platform ~layout project] is {!none} if [project] has no saved
    settings. *)
val load
  : platform: Cobol_common.Platform.TYPES.platform
  -> layout: Superbol_project.layout
  -> Lsp_project.t -> (t, string) result
