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

(** What the cache of a project holds about its source files, as they are on
    disk.  Functions below never analyze any file.

    Files are looked up without overrides. *)

(** [cached_diagnostics ~platform ~cache project filenames] retrieves the
    diagnostics of each of the (absolute) [filenames] from [cache].  [None] is
    given for those whose diagnostics are not cached, or are out-dated. *)
val cached_diagnostics
  : platform: Cobol_common.Platform.TYPES.platform
  -> cache: Superbol_cache.Cache.t
  -> Project.t
  -> string list
  -> (string * Project_cached_diagnostics.t option) list

(** {1 Memoized data} *)

(** Data of type ['a] retrieved from caches, memoized per file.

    Data is retrieved again when the file changes on disk, or when the
    configuration or the source encoding of its project changes: changes to
    copybooks alone go unnoticed until then.  Misses are only
    remembered for a little while, so that data stored in the meantime is
    noticed. *)
type 'a memo

(** [memo ~lookup] is an empty memo for the data that [lookup] retrieves from a
    cache. *)
val memo
  : lookup: (Superbol_cache.Cache.t
             -> keys: Project_analysis.keys
             -> resolve: (Superbol_cache.Types.witness -> bool)
             -> 'a option)
  -> 'a memo

(** [forget memo ~filename] drops what [memo] holds for the (absolute)
    [filename].  Call this after storing new data for that file. *)
val forget: _ memo -> filename: string -> unit

(** [cached_data memo ~platform ~cache ~layout ~except project] gives the data
    held in [cache] for the source files of [project] (see
    {!Project_walk.source_files}), along with their names.  Files whose
    (absolute) name satisfies [except] are left out, as well as those without
    cached data. *)
val cached_data
  : 'a memo
  -> platform: Cobol_common.Platform.TYPES.platform
  -> cache: Superbol_cache.Cache.t
  -> layout: Project.layout
  -> except: (string -> bool)
  -> Project.t
  -> (string * 'a) Seq.t

(** Counts of the source files of a project that are not copybooks (see
    {!Project_analysis.detect_copybook}), and of those among them that have been
    analyzed. *)
type coverage =
  {
    programs: int;
    analyzed: int;                       (** whose data is held in the cache *)
  }

(** [coverage memo ~platform ~cache ~layout ~except project] counts the files
    that {!cached_data} considers, and those it gives data for.  Copybooks are
    left out.  Gives [None] if the configuration of [project] is invalid. *)
val coverage
  : _ memo
  -> platform: Cobol_common.Platform.TYPES.platform
  -> cache: Superbol_cache.Cache.t
  -> layout: Project.layout
  -> except: (string -> bool)
  -> Project.t
  -> coverage option
