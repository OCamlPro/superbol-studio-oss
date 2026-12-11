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

open Ez_file.V1
open EzFile.OP

let supported =
  match Sys.backend_type with
  | Native | Bytecode -> true
  | Other _ -> false                                    (* js_of_ocaml *)

let no_banner_var = "SUPERBOL_NO_BANNER"

(* Where a batch stores its result, when the sub-command is reducible *)
let result_var = "SUPERBOL_PARALLEL_RESULT"

(* Names of reducible sub-commands *)
let reducible_subcommands = ref []

type 'a reducible = unit

let reducible sub_name =
  reducible_subcommands := sub_name :: !reducible_subcommands

let reducible_names () =
  !reducible_subcommands

type 'a role =
  | Standalone
  | Batch of ('a -> unit)
  | Reduce of 'a list

(* Result files of batches, in order, while reducing *)
let reduced_results = ref None

let put_batch_result file v =
  EzFile.write_file file @@
  Superbol_cache.Caching.encode (Marshal.to_string v [])

let batch_results files =
  (* Batches that failed have no result; their failure is already
     recorded. *)
  List.filter_map begin fun file ->
    if not (Sys.file_exists file) then None
    else match Superbol_cache.Caching.read_item (EzFile.read_file file) with
      | Ok v -> Some v
      | Error _ ->
          Cobol_common.record_failure ();
          Pretty.error "@[<hov>Unable@ to@ read@ the@ result@ of@ a@ \
                        batch@]@.";
          None
  end files

let role (() : 'a reducible) : 'a role =
  match !reduced_results, Sys.getenv_opt result_var with
  | Some files, _ -> Reduce (batch_results files)
  | None, Some file when file <> "" -> Batch (put_batch_result file)
  | None, _ -> Standalone

let max_batch_size = 25

let rec batches size = function
  | [] -> []
  | l ->
      let rec take i acc = function
        | x :: rest when i < size -> take (succ i) (x :: acc) rest
        | rest -> List.rev acc, rest
      in
      let batch, rest = take 0 [] l in
      batch :: batches size rest

type process =
  {
    pid: int;
    batch: string list;
    out: string;                       (* files holding the output, until *)
    err: string;                       (* the process ends *)
  }

let pp_batch ppf batch =
  match batch with
  | [file] -> Pretty.print ppf "`%s'" file
  | files -> Pretty.print ppf "%d files" (List.length files)

let remove_file f =
  try Sys.remove f with Sys_error _ -> ()

let start ~env ~argv (batch, result_file) =
  let env = match result_file with
    | None -> env
    | Some f -> Array.append env [| result_var ^ "=" ^ f |]
  in
  let out = Slashifier.temp_file "superbol-batch" ".out"
  and err = Slashifier.temp_file "superbol-batch" ".err" in
  let open_out f = Unix.openfile f [O_WRONLY; O_TRUNC; O_CLOEXEC] 0o600 in
  let fd_out = open_out out and fd_err = open_out err in
  let argv = Array.of_list (argv @ batch) in
  match
    Fun.protect ~finally:(fun () -> Unix.close fd_out; Unix.close fd_err) @@
    fun () -> Unix.create_process_env argv.(0) argv env Unix.stdin fd_out fd_err
  with
  | pid ->
      Some { pid; batch; out; err }
  | exception (Unix.Unix_error _ as e) ->
      remove_file out;
      remove_file err;
      Cobol_common.record_failure ();
      Pretty.error "@[<hov>Could@ not@ start@ a@ process@ for@ %a:@ %a@]@."
        pp_batch batch Pretty.failure e;
      None

let copy_n_remove file oc =
  output_string oc (EzFile.read_file file);
  flush oc;
  remove_file file

let finish { batch; out; err; _ } (status: Unix.process_status) =
  Common_args.clear_progress ();
  Format.pp_print_flush Format.std_formatter ();
  Format.pp_print_flush Format.err_formatter ();
  copy_n_remove out stdout;
  copy_n_remove err stderr;
  match status with
  | WEXITED code ->
      if code land 1 <> 0 then Cobol_common.record_errors ();
      if code > 1 then Cobol_common.record_failure ()
  | WSIGNALED _ | WSTOPPED _ ->
      Cobol_common.record_failure ();
      Pretty.error "@[<hov>The@ process@ for@ %a@ was@ interrupted@]@."
        pp_batch batch

let abort { pid; out; err; _ } =
  (try Unix.kill pid Sys.sigkill with Unix.Unix_error _ -> ());
  (try ignore (Unix.waitpid [] pid) with Unix.Unix_error _ -> ());
  remove_file out;
  remove_file err

(* [Unix.wait] is not available on Windows: processes are polled instead. *)
let poll_interval = 0.02

let rec waitpid_nohang pid =
  match Unix.waitpid [WNOHANG] pid with
  | exception Unix.Unix_error (EINTR, _, _) -> waitpid_nohang pid
  | 0, _ -> None
  | _, status -> Some status

let run_batches ~jobs ~progress ~argv batches =
  (* Outputs of processes go to files, but are copied to those of this one:
     they are styled and laid out the same. *)
  let env =
    let set = [no_banner_var, "1";
               Globals.colors_var, Pretty.colors_spec ();
               Globals.margins_var, Pretty.margins_spec ()] in
    let is_set binding =
      List.exists (fun var -> String.starts_with ~prefix:(var ^ "=") binding)
        (result_var :: List.map fst set)
    in
    Array.of_list @@
    List.map (fun (var, value) -> var ^ "=" ^ value) set @
    List.filter (fun binding -> not (is_set binding)) @@
    Array.to_list (Unix.environment ()) in
  let pending = Queue.of_seq (List.to_seq batches) in
  let running = ref [] in
  let num_files =
    List.fold_left (fun n (b, _) -> n + List.length b) 0 batches
  and num_processed = ref 0 in
  let report_progress () =
    match List.length !running with
    | 0 -> Common_args.pretty_progress progress
             "Processed@ %d/%d@ files" !num_processed num_files
    | n -> Common_args.pretty_progress progress
             "Processed@ %d/%d@ files@ (%d@ process%s@ running)"
             !num_processed num_files n (if n = 1 then "" else "es")
  in
  let rec fill () =
    if List.length !running < jobs && not (Queue.is_empty pending) then begin
      Option.iter (fun p -> running := p :: !running) @@
      start ~env ~argv (Queue.pop pending);
      fill ()
    end
  in
  let step () =
    let ended, still_running =
      List.partition_map begin fun p -> match waitpid_nohang p.pid with
        | Some status -> Left (p, status)
        | None -> Right p
      end !running
    in
    running := still_running;
    List.iter begin fun (p, status) ->
      finish p status;
      num_processed := !num_processed + List.length p.batch
    end (List.rev ended);
    if ended = [] then Unix.sleepf poll_interval
  in
  Fun.protect ~finally:begin fun () ->
    List.iter abort !running;
    Common_args.clear_progress ()
  end @@ fun () ->
  fill ();
  report_progress ();
  while !running <> [] do
    let num_processed' = !num_processed in
    step ();
    fill ();
    if !num_processed <> num_processed' then report_progress ()
  done

let args () =
  let jobs = ref 1 and batch_size = ref None in
  let open Ezcmd.V2 in
  let open EZCMD.TYPES in
  (fun () -> !jobs, !batch_size),
  [
    ["jobs"; "j"], Arg.Int begin fun n ->
      if n < 1 then Cobol_common.fatal "Not a number of jobs: %d" n;
      jobs := n
    end,
    EZCMD.info ~docv:"N"
      "Process files in up to N processes at once (default: 1)";

    ["batch-size"; "n"], Arg.Int begin fun n ->
      if n < 1 then Cobol_common.fatal "Not a batch size: %d" n;
      batch_size := Some n
    end,
    EZCMD.info ~docv:"K" @@
    Printf.sprintf
      "With $(b,--jobs), process files in batches of K, each in a process of \
       its own (default: the size that splits files into as many batches as \
       there are jobs, up to %d)" max_batch_size;
  ]

let run ~jobs ?batch_size ?reduce ~progress ~command ~args ~sequential files =
  let jobs = max 1 jobs and num_files = List.length files in
  let batch_size = match batch_size with
    | Some n -> max 1 n
    | None -> max 1 @@ min max_batch_size ((num_files + jobs - 1) / jobs)
  in
  if jobs > 1 && not supported then
    Pretty.error "@[<hov>Parallel@ processes@ are@ not@ supported@ by@ this@ \
                  build:@ files@ are@ processed@ in@ turn@]@.";
  if jobs < 2 || num_files <= batch_size || not supported then
    sequential files
  else
    let argv =
      Sys.executable_name ::
      List.init !Globals.verbosity (fun _ -> "-v") @
      command @ args @ ["--"]
    and batches = batches batch_size files in
    match reduce with
    | None ->
        run_batches ~jobs ~progress ~argv
          (List.map (fun b -> b, None) batches)
    | Some reduce ->
        Cobol_common.Platform.FS.with_temp_dir
          ~platform:Superbol_platform.record
          ~default_pattern_prefix:"superbol-parallel"
        begin fun ~temp_dir ->
          let batches =
            List.mapi begin fun i b ->
              b, Some (temp_dir // Printf.sprintf "batch-%d" i)
            end batches
          in
          run_batches ~jobs ~progress ~argv batches;
          reduced_results := Some (List.filter_map snd batches);
          reduce ()
        end
