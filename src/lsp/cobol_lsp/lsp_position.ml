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

(** This module has utility functions to use {!Lsp.Types.Position} and
    {!Lsp.Types.Range} types with {!Srcloc.lexloc} and {!Srcloc.srcloc}. *)

open Cobol_common
open Srcloc.TYPES
open Ez_file.V1
open EzFile.OP
open Lsp.Types

(** Range of length [0], at position [0, 0] *)
let pointwise_range_at_start =
  let start_pos = Position.create ~line:0 ~character:0 in
  Range.create ~start:start_pos ~end_:start_pos

let position_of_lexing_pos (pos: Lexing.position) =
  Position.create           (* NOTE: Line numbers start at 0 in LSP protocol. *)
    ~line:(pos.pos_lnum - 1)
    ~character:(pos.pos_cnum - pos.pos_bol)

(** {1 Postions {i w.r.t} lexical locations} *)

(** [start_of_lexloc] creates a representation of the start of the given lexical
    location that is suitable for the LSP library. *)
let start_of_lexloc ((start_pos, _end_pos): lexloc) =
  position_of_lexing_pos start_pos

(** [end_of_lexloc] creates a representation of the end of the given lexical
    location that is suitable for the LSP library. *)
let end_of_lexloc ((_start_pos, end_pos): lexloc) =
  position_of_lexing_pos end_pos

(** [range_of_lexloc] creates a representation of the given lexical location
    that is suitable for the LSP library. *)
let range_of_lexloc lexloc =
  Range.create ~start:(start_of_lexloc lexloc) ~end_:(end_of_lexloc lexloc)

(** [is_before_lexloc pos lexloc] holds when [pos] strictly precedes [lexloc] *)
let is_before_lexloc (pos: Position.t) lexloc =
  let Position.{ line; character } = start_of_lexloc lexloc in
  pos.line < line ||
  pos.line = line && pos.character < character

(** [is_after_lexloc pos lexloc] holds when [pos] strictly follows [lexloc] *)
let is_after_lexloc (pos: Position.t) lexloc =
  let Position.{ line; character } = end_of_lexloc lexloc in
  pos.line > line ||
  pos.line = line && pos.character > character

(** [is_in_lexloc pos lexloc] holds when [pos] is strictly neither before nor
    after [lexloc] *)
let is_in_lexloc pos lexloc =
  not (is_before_lexloc pos lexloc || is_after_lexloc pos lexloc)

(** [contains_lexloc range lexloc] holds when the range described by [lexloc] is
    strictly contained within [range]. *)
let contains_lexloc Range.{ start; end_ } lexloc =
  is_before_lexloc start lexloc && is_after_lexloc end_ lexloc

(** [intersects_lexloc range lexloc] holds when the range described by [lexloc]
    and [range] have a non-empty intersection. *)
let intersects_lexloc (Range.{ start; end_ } as range) lexloc =
  is_in_lexloc start lexloc ||
  is_in_lexloc end_ lexloc ||
  contains_lexloc range lexloc

(* --- *)

(** {1 Postions {i w.r.t} generalized source locations} *)

(** [range_of_srcloc_in ~filename srcloc] is [range_of_srcloc (Srcloc.lexloc_in
    ~filename srcloc)] *)
let range_of_srcloc_in ~filename srcloc =
  range_of_lexloc (Srcloc.lexloc_in ~filename srcloc)

(** [shallow_start_position_in ~filename srcloc] returns the position that
    corresponds to the result of {!Srcloc.shallow_start_pos srcloc} if it lies
    within [filename], and [None] otherwise. *)
let shallow_start_position_in ~filename loc : Position.t option =
  match Srcloc.shallow_start_pos loc with
  | Some pos when pos.pos_fname = filename ->
      Some (position_of_lexing_pos pos)
  | Some _ | None ->
      None

(** [is_in_srcloc ~filename pos srcloc] is a shorthand for [is_in_lexloc pos
    (Srcloc.lexloc_in ~filename srcloc)] *)
let is_in_srcloc ~filename pos srcloc =
  srcloc != Srcloc.dummy &&
  is_in_lexloc pos (Srcloc.lexloc_in ~filename srcloc)

let is_in_src ~filename pos = function
  | Source_location loc ->
      is_in_srcloc ~filename pos loc
  | Process_parameter
  | Process_environment ->
      false

(* --- *)

(** {1 Translation of generalized source locations} *)

type translator =
  {
    location_of_srcloc: srcloc -> Location.t;
    location_of: 'x. 'x with_loc -> Location.t;
  }

let pseudo_normalized_path ~rootdir filename =
  let prefix = EzFile.current_dir_name // "" in
  let rec chop_dot f =
    match EzString.chop_prefix ~prefix f with
    | None -> f
    | Some f -> chop_dot f
  in
  if EzFile.is_absolute filename
  then filename
  else rootdir // chop_dot filename

let pseudo_normalized_uri ~rootdir filename =
  Lsp.Uri.of_path (pseudo_normalized_path ~rootdir filename)

let location_of_srcloc ?(focus_on_main_doc = false) ~rootdir ~uri loc =
  let project_srcloc =
    if focus_on_main_doc
    then Srcloc.lexloc_in ~filename:(Lsp_utils.path_of_uri uri)
    else Srcloc.as_lexloc                       (* rely on default projection *)
  in
  let uri, range =
    let Lexing.{ pos_fname = f; _ }, _ as lexloc = project_srcloc loc in
    pseudo_normalized_uri ~rootdir f, range_of_lexloc lexloc
  in
  Location.create ~uri ~range

let loc_translator ?focus_on_main_doc ~rootdir uri =
  let location_of_srcloc
    = location_of_srcloc ~rootdir ?focus_on_main_doc ~uri in
  {
    location_of_srcloc;
    location_of = fun { loc; _ } -> location_of_srcloc loc;
  }

(* --- *)

class ['x] sieve ~filename ~pos = object
  method fold': 'n. ('n with_loc, 'x) Cobol_common.Visitor.fold =
    fun { loc; _ } ->
    if is_in_srcloc ~filename pos loc
    then Visitor.do_children
    else Visitor.skip_children
end

class ['x] shallow_sieve ~filename = object
  method fold': 'n. ('n with_loc, 'x) Cobol_common.Visitor.fold =
    fun { loc; _ } ->
    match Srcloc.shallow_start_pos loc with
    | Some pos when pos.pos_fname = filename ->
        Visitor.do_children
    | Some _ | None ->
        Visitor.skip_children
end
