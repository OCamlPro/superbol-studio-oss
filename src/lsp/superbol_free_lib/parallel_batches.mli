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

(** Running a sub-command of this program on batches of files, in parallel
    processes. *)

(** Whether this program can start processes (it cannot when compiled into
    JavaScript). *)
val supported: bool

(** Witness of a sub-command whose batches exchange results of type ['a]
    (see {!run}). *)
type 'a reducible

(** [reducible sub_name] declares that the sub-command [sub_name] combines
    the results of its batches.  Give the witness a monomorphic type, so that
    batches and the final run agree on the type of results. *)
val reducible: string -> 'a reducible

(** Names of the sub-commands declared with {!reducible} *)
val reducible_names: unit -> string list

(** Role of the current run of a sub-command w.r.t {!run}. *)
type 'a role =
  | Standalone
  (** not run by {!run}, or run on every file at once *)
  | Batch of ('a -> unit)
  (** run on one batch of files among others; the function stores the result
      of the batch for the final run, and raises [Invalid_argument] if the
      result holds closures *)
  | Reduce of 'a list
  (** final run, after every batch has ended, with the results of every batch
      that stored one, in the order of batches *)

val role: 'a reducible -> 'a role

(** [run ~jobs ?batch_size ~command ~args ~sequential files] splits [files]
    into batches of [batch_size] files, and runs this program as [<command>
    <args> -- <batch>] in a process of its own for each (preceded by [-v] as
    many times as needed for the same verbosity), with at most [jobs]
    processes at once: a process is started on the next batch left as soon as
    another one ends.  Progress is reported as [progress] tells, each time a
    process ends.  The output of each process is held back until it ends,
    and then copied onto the standard output and error of this program;
    processes output colors on either whenever this program does, and with the
    same margins.

    The exit status of each process is merged into that of this program (see
    {!Cobol_common.exit}); a process that cannot be started, or that does not
    end normally, counts as a failure to process its files.

    [batch_size] defaults to the size that splits [files] into [jobs] batches,
    up to 25 files.

    When [reduce] is given, each process runs in the [Batch] role, and
    [reduce ()] is called once they have all ended, in the [Reduce] role.

    When [jobs] is less than 2 or there is a single batch, or if processes
    cannot be started (see {!supported}), [sequential files] is called
    instead, in the [Standalone] role. *)
val run
  : jobs: int
  -> ?batch_size: int
  -> ?reduce: (unit -> unit)
  -> progress: Common_args.progress_display
  -> command: string list
  -> args: string list
  -> sequential: (string list -> unit)
  -> string list
  -> unit

(** [args ()] is a function that gives the number of jobs and the size of
    batches for {!run}, along with the arguments ([--jobs] and [--batch-size])
    that set them. *)
val args: unit -> (unit -> int * int option) * Ezcmd.V2.EZCMD.TYPES.arg_list

(** Name of an environment variable that hides the banner of this program
    when set; it is set for every process {!run} starts. *)
val no_banner_var: string
