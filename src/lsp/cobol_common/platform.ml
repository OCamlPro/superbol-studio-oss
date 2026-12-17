(**************************************************************************)
(*                                                                        *)
(*                        SuperBOL OSS Studio                             *)
(*                                                                        *)
(*  Copyright (c) 2024 OCamlPro SAS                                       *)
(*                                                                        *)
(* All rights reserved.                                                   *)
(* This source code is licensed under the GNU Affero General Public       *)
(* License version 3 found in the LICENSE.md file in the root directory   *)
(* of this source tree.                                                   *)
(*                                                                        *)
(**************************************************************************)

(*
   This module implements a `platform` record, that is used to virtualize the
   system and some choices in the application that is running our COBOL
   parser. All system calls (Sys, Unix, open_) should go through this record, so
   that the application can override them, typically to run in full-memory.

   Some heuristics are also implemented through this record, so that they can be
   specialize by the application. For example, `autodetect_format` can be used
   to automatically detect the format, or `find_lib` can be used to decide how
   to lookup copybooks.

   The 'context argument is used to pass the application configuration to these
   functions.
*)


module TYPES = struct

  type source_format_id =
    | SFFree
    | SFFixed
    | SFCOBOL85
    | SFVariable
    | SFXOpen
    | SFxCard
    | SFCRT
    | SFTrm
    | SFCOBOLX

  type file_kind =
    | Regular_file
    | Directory
    | Symbolic_link             (** only reported when links are not followed *)
    | Other_file

  (** What {!platform.stat_file} gives about a file. *)
  type file_stat =
    {
      file_kind: file_kind;
      file_mtime: float;               (** last modification time, in seconds *)
      file_size: int;
    }

  type platform = {
    mutable verbosity : int ;

    mutable eprintf :  'a. ('a, out_channel, unit) format -> 'a ;
    mutable error :  'a. ('a, Format.formatter, unit) format -> 'a ;
    mutable getcwd: unit -> string;
    (** [now ()] is the current time, in seconds since the epoch. *)
    mutable now: unit -> float;
    (** Raises only [Sys_error] if the file cannot be read. *)
    mutable read_text_file : string -> string ;
    (** [read_text_file_in_path ~search_path filename] gives the path and
        contents of the first file named [filename] in [search_path] (or of
        [filename] itself if it is not implicit); [None] if there is none.
        Raises [Sys_error] if a file is found but cannot be read.  Looking up
        and reading at once ensures the contents are those of the path given.

        A platform that overrides [read_text_file] should override this field
        too (see {!FS.read_text_file_in_path}). *)
    mutable read_text_file_in_path:
      search_path:string list -> string -> (string * string) option;
    (** [write_text_file filename contents] creates or replaces [filename], and
        creates its directory if needed.  Other programs never see a partial
        file.  Raises only [Sys_error]. *)
    mutable write_text_file: string -> string -> unit;
    (** Raises only [Sys_error] if the file cannot be removed. *)
    mutable remove_file: string -> unit;
    mutable list_dir : string -> string list ;
    (** [stat_file ?follow path] describes [path], following symbolic links
        unless [follow] is [false] (defaults to [true]); [None] if [path] cannot
        be reached. *)
    mutable stat_file: ?follow:bool -> string -> file_stat option;
    mutable with_stdin: 'a. f:(in_channel -> 'a) -> 'a;
    mutable peek_channel_prefix: in_channel -> len:int -> string;
    mutable getenv_opt : string -> string option ;
    mutable mk_temp_dir: ?mode:int -> ?dir:string -> string -> string;
    mutable remove_dir: ?all:bool -> string -> unit;

    mutable autodetect_format:
      source_contents:string ->
      filename:string ->                                           (* filename *)
      source_format_id;
    (** [is_source_file ~filename] indicates whether [filename] may hold COBOL
        programs (as opposed to only copybooks), judging from its name alone.
        Used to find the programs of a project. *)
    mutable is_source_file: filename:string -> bool;
    (** [is_hidden_file ~filename] indicates whether [filename] (a file or a
        directory) is hidden, and should be skipped when looking for source
        files. *)
    mutable is_hidden_file: filename:string -> bool;
    mutable find_lib:
      lookup_config:Copybook.TYPES.lookup_config ->
      ?fromfile:string ->
      ?libname:Copybook.TYPES.fileloc ->
      Copybook.TYPES.fileloc -> (string, Copybook.TYPES.lookup_error) result;

  }

end

open TYPES

(** The [innocuous] platform never performs any I/O operation other than on
    [stdin] or [stdout]. *)
let innocuous = {
  verbosity = 0;
  eprintf = Printf.eprintf;
  error = Pretty.error;
  getcwd = Sys.getcwd;            (* CHECKME *)
  now = (fun () -> 0.);                     (* a clock that never moves *)
  read_text_file = begin fun file ->
    Pretty.string_to (fun msg -> raise (Sys_error msg))
      "%s: Filesystem operations are unavailable" file
  end;
  write_text_file = begin fun file _contents ->
    Pretty.string_to (fun msg -> raise (Sys_error msg))
      "%s: Filesystem operations are unavailable" file
  end;
  remove_file = begin fun file ->
    Pretty.string_to (fun msg -> raise (Sys_error msg))
      "%s: Filesystem operations are unavailable" file
  end;
  (* Listing a directory that cannot be reached is not an error: a caller that
     records what a lookup path held simply records that it held nothing. *)
  list_dir = (fun _dir -> []);
  stat_file = (fun ?follow:_ _path -> None);
  read_text_file_in_path = (fun ~search_path:_ _filename -> None);
  with_stdin = begin fun ~f:_ ->
    Pretty.string_to (fun msg -> raise (Sys_error msg))
      "with_stdin: Filesystem operations are unavailable"
  end;
  peek_channel_prefix = begin fun _ic ->
    Pretty.string_to (fun msg -> raise (Sys_error msg))
      "peek_channel_prefix: operation unavailable"
  end;
  mk_temp_dir = begin fun ?mode:_ ?dir:_ dirname ->
    Pretty.string_to (fun msg -> raise (Sys_error msg))
      "%s: Filesystem operations are unavailable" dirname
  end;
  remove_dir = begin fun ?all:_ dir ->
    Pretty.string_to (fun msg -> raise (Sys_error msg))
      "%s: Filesystem operations are unavailable" dir
  end;
  autodetect_format = (fun ~source_contents:_ ~filename:_ -> SFFixed);
  is_source_file = (fun ~filename:_ -> false);
  is_hidden_file = (fun ~filename:_ -> false);
  find_lib = begin fun ~lookup_config ?fromfile:_ ?libname:_ (`Alphanum w |
                                                              `Word w) ->
    Error { lookup_libname = w; lookup_config }
  end;
  getenv_opt = (fun _variable -> None);
}

let copy ~dst ~src:{ verbosity; eprintf; error; getcwd; now; with_stdin;
                     read_text_file; read_text_file_in_path;
                     write_text_file; remove_file;
                     list_dir; stat_file;
                     peek_channel_prefix;
                     mk_temp_dir; remove_dir;
                     autodetect_format; is_source_file; is_hidden_file;
                     find_lib;
                     getenv_opt }  =
  dst.verbosity <- verbosity;
  dst.eprintf <- eprintf;
  dst.error <- error;
  dst.getcwd <- getcwd;
  dst.now <- now;
  dst.read_text_file <- read_text_file;
  dst.read_text_file_in_path <- read_text_file_in_path;
  dst.write_text_file <- write_text_file;
  dst.remove_file <- remove_file;
  dst.list_dir <- list_dir;
  dst.stat_file <- stat_file;
  dst.with_stdin <- with_stdin;
  dst.peek_channel_prefix <- peek_channel_prefix;
  dst.mk_temp_dir <- mk_temp_dir;
  dst.remove_dir <- remove_dir;
  dst.autodetect_format <- autodetect_format;
  dst.is_source_file <- is_source_file;
  dst.is_hidden_file <- is_hidden_file;
  dst.find_lib <- find_lib;
  dst.getenv_opt <- getenv_opt

(* --- *)

(** High-level filesystem operations *)
module FS = struct

  (** [read_text_file_in_path ~concat ~read_text_file ~stat_file] implements
      [platform.read_text_file_in_path], naming candidates [concat dir
      filename].  A candidate that cannot be read is skipped if [stat_file]
      tells it does not exist. *)
  let read_text_file_in_path ~concat ~read_text_file ~stat_file
      ~search_path filename =
    let try_read path =
      match read_text_file path with
      | contents ->
          Some (path, contents)
      | exception Sys_error _ when Option.is_none (stat_file path) ->
          None
    in
    if not (Filename.is_implicit filename)
    then try_read filename
    else List.find_map (fun dir -> try_read (concat dir filename))
        search_path

  (* Removals of the temporary directories that still exist, by path *)
  let pending_removals: (string, unit -> unit) Hashtbl.t = Hashtbl.create 1

  (* A single hook runs pending removals at exit, however many directories
     are created. *)
  let remove_pending_at_exit = lazy begin
    at_exit begin fun () ->
      List.iter (fun remove -> remove ()) @@
      List.of_seq (Hashtbl.to_seq_values pending_removals)
    end
  end

  (** [with_temp_dir ~platform ?given_temp_dir f] creates a temporary directory
      [temp_dir] and executes [f ~temp_dir] if [given_temp_dir] is [None], or
      executes [f ~temp_dir:dir] if [given_temp_dir] is [Some dir].  [temp_dir] is
      removed upon termination of [f] in the former case, even when [f] calls
      [exit], and errors upon removal are ignored; otherwise, the directory is
      left in place.

      [default_pattern_prefix] is used to forge a name for the directory created,
      if any. *)
  let with_temp_dir ~platform ~default_pattern_prefix ?given_temp_dir f =
    match given_temp_dir with
    | Some temp_dir ->
        f ~temp_dir
    | None ->
        let temp_dir = platform.mk_temp_dir default_pattern_prefix in
        let remove () =
          if Hashtbl.mem pending_removals temp_dir then begin
            Hashtbl.remove pending_removals temp_dir;
            try platform.remove_dir ~all:true temp_dir with Sys_error _ -> ()
          end
        in
        Lazy.force remove_pending_at_exit;
        Hashtbl.replace pending_removals temp_dir remove;
        match f ~temp_dir with
        | res ->
            remove (); res
        | exception e ->
            remove (); raise e

end
