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

open Ez_file.V1.EzFile.OP

module ENCODING = Cobol_common.Text_encoding

type t =
  {
    cobol_settings: (string * Yojson.Safe.t) list option;
    file_encoding: ENCODING.t option;
  }

let none = { cobol_settings = None; file_encoding = None }

(* VS Code uses the same names. *)
let cobol_key = "superbol.cobol"
let encoding_key = "files.encoding"

let filename ~layout project =
  Option.map (fun dir -> dir // "client-settings.json") @@
  Superbol_project.work_dirname ~layout project

let to_json { cobol_settings; file_encoding } : Yojson.Safe.t =
  let field key f = Option.fold ~none:[] ~some:(fun v -> [key, f v]) in
  `Assoc (field cobol_key (fun assoc -> `Assoc assoc) cobol_settings @
          field encoding_key (fun e -> `String (ENCODING.name e)) file_encoding)

let of_json: Yojson.Safe.t -> (t, string) result = function
  | `Assoc fields ->
      let cobol_settings = match List.assoc_opt cobol_key fields with
        | None -> Ok None
        | Some (`Assoc assoc) -> Ok (Some assoc)
        | Some _ -> Error (cobol_key ^ ": expected an object")
      and file_encoding = match List.assoc_opt encoding_key fields with
        | None -> Ok None
        | Some (`String name) -> Result.map Option.some (ENCODING.of_name name)
        | Some _ -> Error (encoding_key ^ ": expected a string")
      in
      Result.bind cobol_settings @@ fun cobol_settings ->
      Result.map (fun file_encoding -> { cobol_settings; file_encoding })
        file_encoding
  | _ ->
      Error "expected an object"

(* [None] if the file does not exist. *)
let read_file ~(platform: Cobol_common.Platform.TYPES.platform) filename =
  match platform.read_text_file filename with
  | contents -> Some contents
  | exception Sys_error _ when platform.stat_file filename = None -> None

let save_in ~(platform: Cobol_common.Platform.TYPES.platform) filename settings =
  try
    if settings = none
    then (if platform.stat_file filename <> None
          then platform.remove_file filename)
    else begin
      let contents = Yojson.Safe.pretty_to_string (to_json settings) ^ "\n" in
      if read_file ~platform filename <> Some contents
      then platform.write_text_file filename contents
    end;
    Ok ()
  with Sys_error msg ->
    Error msg

let load_from ~platform filename =
  match
    Option.map (fun s -> of_json @@ Yojson.Safe.from_string s) @@
    read_file ~platform filename
  with
  | None -> Ok none
  | Some (Ok _ as ok) -> ok
  | Some Error msg | exception (Sys_error msg | Yojson.Json_error msg) ->
      Error (Fmt.str "%s: %s" filename msg)

let save ~platform ~layout settings project =
  match filename ~layout project with
  | None -> Ok ()
  | Some filename -> save_in ~platform filename settings

let load ~platform ~layout project =
  match filename ~layout project with
  | None -> Ok none
  | Some filename -> load_from ~platform filename
