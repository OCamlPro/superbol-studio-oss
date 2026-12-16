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

open Cobol_common.Platform.TYPES

module ANALYSIS = Project_analysis
module CACHED_DIAGS = Project_cached_diagnostics
module RECORDER = Superbol_cache.Recorder
module WITNESS = Superbol_cache.Witness

let cached_diagnostics ~platform ~cache project filenames =
  match ANALYSIS.config_inputs project with
  | None ->
      List.map (fun filename -> filename, None) filenames
  | Some config ->
      let resolve = RECORDER.resolver ~platform () in
      List.map begin fun filename ->
        filename,
        match Project.read_source ~platform project filename with
        | exception Sys_error _ ->
            None
        | contents ->
            let keys = ANALYSIS.document_keys config ~filename ~contents in
            CACHED_DIAGS.lookup cache ~keys ~resolve
      end filenames

(* --- Memoized data --- *)

(* What entries depend upon in a project.  Its configuration is mutable, so
   comparing projects is not enough. *)
type origin =
  {
    rootdir: string;
    config: ANALYSIS.config_inputs;
    encoding: string option;
  }

type 'a entry =
  {
    origin: origin;
    stamp: float * int;                                        (* mtime, size *)
    copybook: bool;                 (* copybooks never have data of their own *)
    data: 'a option;
    time: float;
  }

type 'a memo =
  {
    lookup: (Superbol_cache.Cache.t
             -> keys: ANALYSIS.keys
             -> resolve: (Superbol_cache.Types.witness -> bool)
             -> 'a option);
    entries: (string, 'a entry) Hashtbl.t;               (* by canonical path *)
  }

let miss_lifetime = 30.

let memo ~lookup =
  { lookup; entries = Hashtbl.create 17 }

let origin ~config project =
  {
    rootdir = Project.(string_of_rootdir @@ rootdir project);
    config;
    encoding = Option.map Cobol_common.Text_encoding.name
        (Project.config project).source_encoding;
  }

(* The same file may be spelled differently, e.g. with other directory
   separators on Windows. *)
let entry_key filename =
  WITNESS.canonical_path filename

let forget { entries; _ } ~filename =
  Hashtbl.remove entries (entry_key filename)

(* A copybook is not a miss. *)
let is_valid ~origin ~stamp ~now entry =
  entry.origin = origin && entry.stamp = stamp &&
  (entry.copybook || Option.is_some entry.data ||
   now -. entry.time < miss_lifetime)

(* [None] if [filename] cannot be read. *)
let find memo ~platform ~cache ~origin ~resolve ~now project filename =
  match platform.stat_file filename with
  | None ->
      forget memo ~filename;
      None
  | Some { file_mtime; file_size; _ } ->
      let stamp = file_mtime, file_size in
      match Hashtbl.find_opt memo.entries (entry_key filename) with
      | Some entry when is_valid ~origin ~stamp ~now entry ->
          Some entry
      | _ ->
          match Project.read_source ~platform project filename with
          | exception Sys_error _ ->
              forget memo ~filename;
              None
          | contents ->
              let copybook =
                ANALYSIS.detect_copybook ~platform ~filename ~contents project
              in
              let data =
                if copybook then None else
                  memo.lookup cache ~resolve
                    ~keys:(ANALYSIS.document_keys origin.config
                             ~filename ~contents)
              in
              let entry = { origin; stamp; copybook; data; time = now } in
              Hashtbl.replace memo.entries (entry_key filename) entry;
              Some entry

(* [None] if the configuration of [project] is invalid. *)
let entries memo ~platform ~cache ~layout ~except project =
  Option.map begin fun config ->
    let resolve = RECORDER.resolver ~platform () in
    let now = platform.now () in
    let origin = origin ~config project in
    Project_walk.source_files project ~platform ~layout |>
    List.to_seq |>
    Seq.filter (fun filename -> not (except filename)) |>
    Seq.filter_map begin fun filename ->
      Option.map (fun entry -> filename, entry) @@
      find memo ~platform ~cache ~origin ~resolve ~now project filename
    end
  end (ANALYSIS.config_inputs project)

let cached_data memo ~platform ~cache ~layout ~except project =
  Option.value ~default:Seq.empty
    (entries memo ~platform ~cache ~layout ~except project) |>
  Seq.filter_map begin fun (filename, { data; _ }) ->
    Option.map (fun data -> filename, data) data
  end

type coverage =
  {
    programs: int;
    analyzed: int;
  }

let coverage memo ~platform ~cache ~layout ~except project =
  Option.map begin
    Seq.fold_left begin fun acc (_, { copybook; data; _ }) ->
      if copybook then acc else
        { programs = acc.programs + 1;
          analyzed = acc.analyzed + Bool.to_int (Option.is_some data) }
    end { programs = 0; analyzed = 0 }
  end (entries memo ~platform ~cache ~layout ~except project)
