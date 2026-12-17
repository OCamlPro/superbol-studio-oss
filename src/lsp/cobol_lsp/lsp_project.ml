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

open Cobol_common.Diagnostics.TYPES

module DIAGS = Cobol_common.Diagnostics
module TYPES = struct
  include Superbol_project.Config.TYPES
  include Superbol_project.TYPES

  (** How problems met while applying client settings are reported. *)
  type settings_reporter =
    {
      report_dialect_diags:
        dialect_name:string -> dialect_file:string option ->
        project -> DIAGS.Set.t -> unit;
      report_config_error: Superbol_project.Diagnostics.error -> unit;
      report_invalid_setting: key:string -> string -> unit;
    }

  type settings_problem =
    {
      problem_origin: settings_origin;
      problem_fallback: settings_fallback;
      problem_cause: string;
    }
  and settings_origin =
    | Project_file
    | Client_setting of string
  and settings_fallback =
    | Default_settings
    | Previous_settings
end

include TYPES
type t = project

module SET = struct
  include Superbol_project.SET
  let for_ ~uri = for_ ~filename:(Lsp_utils.path_of_uri uri)
end
module MAP = Superbol_project.MAP

(* --- *)

let rootdir = Superbol_project.rootdir
let config = Superbol_project.config
let string_of_rootdir = Superbol_project.string_of_rootdir
let rooturi project = Lsp.Uri.of_path @@ string_of_rootdir @@ rootdir project

let rootdir_for ~uri ~layout =
  Superbol_project.rootdir_for ~filename:(Lsp_utils.path_of_uri uri) ~layout

let show_diagnostics ?(force = false) project diags : unit =
  if force || diags <> DIAGS.Set.none then
    Lsp_diagnostics.publish @@
    Lsp_diagnostics.translate diags
      ~focus_on_main_doc: false
      ~rootdir:(Superbol_project.string_of_rootdir project.rootdir)
      ~uri:(Lsp.Uri.of_path project.config_filename)

let show_n_forget_diagnostics ?force { result = project; diags } =
  show_diagnostics ?force project diags;
  project

(* Problems in settings, by root directory of projects: projects only hold the
   settings used instead. *)
let settings_problems: (string, settings_problem list) Hashtbl.t =
  Hashtbl.create 1

let settings_problems_of project =
  Option.value ~default:[] @@
  Hashtbl.find_opt settings_problems @@
  string_of_rootdir @@ rootdir project

(* Replaces the problem in settings from [origin], if any. *)
let set_settings_problem ~rootdir origin problem =
  let rootdir = string_of_rootdir rootdir in
  let others =
    Option.value ~default:[] (Hashtbl.find_opt settings_problems rootdir) |>
    List.filter (fun { problem_origin; _ } -> problem_origin <> origin)
  in
  match Option.to_list problem @ others with
  | [] -> Hashtbl.remove settings_problems rootdir
  | problems -> Hashtbl.replace settings_problems rootdir problems

let forget_client_settings_problems project =
  List.iter begin fun { problem_origin; _ } ->
    match problem_origin with
    | Client_setting _ ->
        set_settings_problem ~rootdir:(rootdir project) problem_origin None
    | Project_file ->
        ()
  end (settings_problems_of project)

let project_file_fallback ~rootdir =
  Option.value ~default:[] @@
  Hashtbl.find_opt settings_problems (string_of_rootdir rootdir) |>
  List.find_map begin function
    | { problem_origin = Project_file; problem_fallback; _ } ->
        Some problem_fallback
    | { problem_origin = Client_setting _; _ } ->
        None
  end

let has_valid_config_file project =
  project_file_fallback ~rootdir:(rootdir project) = None

let settings_problem origin ~fallback e =
  { problem_origin = origin;
    problem_fallback = fallback;
    problem_cause = Pretty.to_string "@[<h>%a@]"
        Superbol_project.Diagnostics.pp_error e }

let on_project_config_error e ~rootdir ~layout =
  set_settings_problem ~rootdir Project_file @@
  Some (settings_problem Project_file e ~fallback:Default_settings);
  Lsp_io.log_error "Error@ in@ project@ configuration:@ resorting@ to@ defaults.";
  Lsp_io.log_info "Cause:@ %a" Superbol_project.Diagnostics.pp_error e;
  let diags = DIAGS.Set.error "%a" Superbol_project.Diagnostics.pp_error e in
  show_n_forget_diagnostics ~force:true @@
  DIAGS.result ~diags @@ Superbol_project.with_default_config ~rootdir ~layout

let for_ ~rootdir ~layout =
  try
    let project = Superbol_project.for_ ~rootdir ~layout
        ~platform:Lsp_platform.record in
    (* A project that is already loaded may still have out-dated settings. *)
    if project_file_fallback ~rootdir = Some Default_settings then
      set_settings_problem ~rootdir Project_file None;
    show_n_forget_diagnostics project
  with Superbol_project.Config.ERROR e ->
    on_project_config_error e ~rootdir ~layout

let in_existing_dir dirname ~layout =
  for_ ~rootdir:(Superbol_project.rootdir_at ~dirname) ~layout

let read_source project filename =
  Superbol_project.read_source ~platform:Lsp_platform.record project filename

let copybook_lookup_config_for ~uri project =
  Superbol_project.copybook_lookup_config_for ~filename:(Lsp_utils.path_of_uri uri)
    project

let detect_copybook ~uri ?contents project =
  Superbol_project.detect_copybook ~filename:(Lsp_utils.path_of_uri uri)
    ?contents project
    ~platform:Lsp_platform.record

let relative_path_for ~uri project =
  Superbol_project.relative_path_for ~filename:(Lsp_utils.path_of_uri uri) project

let absolute_path_for =
  Superbol_project.absolute_path_for

(** Configuration management

    {e Warning}: functions below that return a Boolean actually perform some
    mutations on project's configurations. They return [true] if the
    configuration of the given project has changed. *)

(* Diagnostics about loading a dialect given by client settings have no
   location, and the project has no configuration file then: they are published
   on the file of the dialect ([dialect_file]) if any, or else notified and
   logged once per dialect.  [dialect_files] maps each project root to the URI
   of that file, so that its diagnostics are withdrawn once no project uses
   it. *)
let dialect_files: (string, Lsp.Uri.t) Hashtbl.t = Hashtbl.create 1
let notified_dialects: (string, unit) Hashtbl.t = Hashtbl.create 1

let report_dialect_diags ~dialect_name ~dialect_file project diags =
  let rootdir = string_of_rootdir @@ rootdir project in
  let previous = Hashtbl.find_opt dialect_files rootdir in
  begin match dialect_file with
    | Some file ->
        let file =
          if Filename.is_relative file
          then Filename.concat (Lsp_platform.record.getcwd ()) file else file
        in
        let uri = Lsp_diagnostics.normalize_uri @@ Lsp.Uri.of_path file in
        Hashtbl.replace dialect_files rootdir uri;
        Lsp_diagnostics.publish @@
        Lsp_diagnostics.translate diags ~uri ~focus_on_main_doc:false
          ~rootdir:(Filename.dirname file)
    | None ->
        Hashtbl.remove dialect_files rootdir;
        if diags <> DIAGS.Set.none &&
           not (Hashtbl.mem notified_dialects dialect_name)
        then begin
          Hashtbl.replace notified_dialects dialect_name ();
          Lsp_io.notify_warn "Problems@ in@ the@ configuration@ of@ dialect@ \
                              `%s'@ (see@ the@ log)" dialect_name;
          Lsp_io.log_warn "Loading@ dialect@ `%s':@ %a" dialect_name
            (DIAGS.Set.pp ?platform:None) diags
        end
  end;
  (* Withdraw the diagnostics of the file the project used before, unless
     another project still uses it. *)
  Option.iter begin fun previous ->
    if not (Hashtbl.fold (fun _ uri used -> used || Lsp.Uri.equal uri previous)
              dialect_files false)
    then Lsp_io.send_diagnostics ~uri:previous []
  end previous

(** Reports problems as an LSP server does. *)
let lsp_settings_reporter =
  {
    report_dialect_diags;
    report_config_error = begin fun e ->
      Lsp_io.notify_error "%a" Superbol_project.Diagnostics.pp_error e
    end;
    report_invalid_setting = begin fun ~key msg ->
      Lsp_io.log_error "Invalid@ value@ for@ configuration@ item@ %s:@ %s"
        key msg
    end;
  }

let update_source_format ~reporter { config; _ } str : bool =
  try
    let source_format = Cobol_config.Options.format_of_string str in
    if source_format = config.source_format
    then false
    else (config.source_format <- source_format; true)
  with Invalid_argument e ->
    reporter.report_config_error (Unknown_source_format e);
    false

let update_dialect ~platform ~reporter ({ config; _ } as project) str : bool =
  try
    let { result; diags } =
      Superbol_project.Config.cobol_config_from_dialect_name str
        ~platform ~verbose:false
    in
    let dialect_file = result.origin.file in
    if result = config.cobol_config &&         (* note: structural comparison *)
       String.equal str config.dialect_name
    then false
    else begin
      config.cobol_config <- result;
      config.dialect_name <- str;
      reporter.report_dialect_diags ~dialect_name:str ~dialect_file project
        diags;
      true
    end
  with Superbol_project.Config.ERROR e ->
    reporter.report_config_error e;
    false

(** Parse a JSON object mapping file extensions to source formats (e.g.
    [{"cbl": "fixed", "cob": "free"}]) into the project config. *)
let update_source_format_by_extension: t -> Yojson.Safe.t -> bool =
  fun { config; _ } json ->
  let open Yojson.Safe.Util in
  try
    let entries =
      to_assoc json |> List.map begin fun (ext, v) ->
        (ext, Cobol_config.Options.format_of_string (to_string v))
      end
    in
    if entries = config.source_format_by_extension
    then false
    else (config.source_format_by_extension <- entries; true)
  with
    Yojson.Safe.Util.(Type_error _ | Undefined _) as e ->
      Pretty.invalid_arg "%s: %a" (Yojson.Safe.to_string json) Fmt.exn e

let update_copybooks: t -> Yojson.Safe.t -> bool = fun { config; _ } json ->
  let open Yojson.Safe.Util in
  let to_libdir s =
    let dir = to_string @@ member "dir" s
    and file_relative = member "file-relative" s in
    if file_relative <> `Null && to_bool file_relative
    then RelativeToFileDir dir
    else RelativeToProjectRoot dir
  in
  try
    let libpath = convert_each to_libdir json in
    if libpath = config.libpath                (* note: structural comparison *)
    then false
    else (config.libpath <- libpath; true)
  with
    Yojson.Safe.Util.(Type_error _ | Undefined _) as e ->
      Pretty.invalid_arg "%s: %a" (Yojson.Safe.to_string json) Fmt.exn e

let update_copyexts: t -> Yojson.Safe.t -> bool = fun { config; _ } json ->
  let open Yojson.Safe.Util in
  try
    let libexts = convert_each to_string json in
    if libexts = config.libexts                (* note: structural comparison *)
    then false
    else (config.libexts <- libexts; true)
  with
    Yojson.Safe.Util.(Type_error _ | Undefined _) as e ->
      Pretty.invalid_arg "%s: %a" (Yojson.Safe.to_string json) Fmt.exn e

let update_exclude_dirs: t -> Yojson.Safe.t -> bool = fun { config; _ } json ->
  let open Yojson.Safe.Util in
  try
    let exclude_dirs = convert_each to_string json in
    if exclude_dirs = config.exclude_dirs
    then false
    else (config.exclude_dirs <- exclude_dirs; true)
  with
    Yojson.Safe.Util.(Type_error _ | Undefined _) as e ->
      Pretty.invalid_arg "%s: %a" (Yojson.Safe.to_string json) Fmt.exn e

let update_mf_comment: t -> Yojson.Safe.t -> bool = fun { config; _ } json ->
  match json with
  | `Bool mf_comment when mf_comment = config.mf_comment -> false
  | `Bool mf_comment -> config.mf_comment <- mf_comment; true
  | _ -> Pretty.invalid_arg "%s" (Yojson.Safe.to_string json)

(** [update_project_config assoc project] updates the configuration of [project]
    according to key/value paires in [assoc]; returns [true] whenever the
    configuration upon termination differs from the configuration upon call. *)
let update_project_config
    ?(platform = Lsp_platform.record) ?(reporter = lsp_settings_reporter)
    assoc project : bool =
  let from_string project (s: Yojson.Safe.t) ~f : bool =
    match s with
    | `String "" -> false
    | `String s -> f project s
    | _ -> Pretty.invalid_arg "%s" (Yojson.Safe.to_string s)
  in
  let update_config assoc key update project =
    try match List.assoc_opt key assoc with
      | None -> false
      | Some v -> update project v
    with Invalid_argument msg ->
      set_settings_problem ~rootdir:(rootdir project) (Client_setting key) @@
      Some { problem_origin = Client_setting key;
             problem_fallback = Previous_settings;
             problem_cause = "Invalid value: " ^ msg };
      reporter.report_invalid_setting ~key msg;
      false
  in
  let set_problem key problem =
    set_settings_problem ~rootdir:(rootdir project) (Client_setting key) problem
  in
  let recording key =
    { reporter with
      report_config_error = begin fun e ->
        set_problem key @@
        Some (settings_problem (Client_setting key) e
                ~fallback:Previous_settings);
        reporter.report_config_error e
      end }
  in
  List.fold_left begin fun u (key, update) ->
    set_problem key None;
    update_config assoc key update project || u
  end false [
    "dialect",
    from_string ~f:(update_dialect ~platform ~reporter:(recording "dialect"));
    "sourceFormat",
    from_string ~f:(update_source_format ~reporter:(recording "sourceFormat"));
    "sourceFormatByExtension", update_source_format_by_extension;
    "copybooks", update_copybooks;
    "copyexts", update_copyexts;
    "excludeDirs", update_exclude_dirs;
    "mfComment", update_mf_comment;
  ]


(** Returns [true] whenever the configuration has changed. *)
let reload_project_config project =
  let set_problem =
    set_settings_problem ~rootdir:(rootdir project) Project_file in
  let set_error e =
    let fallback =                (* the previous settings may be defaults *)
      Option.value ~default:Previous_settings @@
      project_file_fallback ~rootdir:(rootdir project) in
    set_problem @@ Some (settings_problem Project_file e ~fallback) in
  if Sys.file_exists project.config_filename then
    forget_client_settings_problems project;       (* it overrides them all *)
  try
    let { result = changed; diags } =
      Superbol_project.reload_config project ~platform:Lsp_platform.record
    in
    set_problem None;
    show_diagnostics ~force:true project diags;
    changed
  with
  | Superbol_project.Config.ERROR (Cobol_config_error _ as e) ->
      set_error e;
      Lsp_io.notify_error "%a" Superbol_project.Diagnostics.pp_error e;
      false
  | Superbol_project.Config.ERROR e ->
      set_error e;
      show_diagnostics ~force:true project @@
      DIAGS.Set.error "%a" Superbol_project.Diagnostics.pp_error e;
      false


(* --- *)


(** Reconstruct a JSON `Assoc from the current configuration.  *)
let get_project_config ?(flat = true) project : Yojson.Safe.t =
  let config = Superbol_project.config project in
  let copybooks =
    List.map begin function
      | RelativeToProjectRoot dir ->
          `Assoc ["dir", `String dir]
      | RelativeToFileDir dir ->
          `Assoc ["dir", `String dir; "file-relative", `Bool true]
    end config.libpath
  in
  let source_format_by_extension =
    List.map begin fun (ext, fmt) ->
      (ext, `String (Cobol_config.Options.string_of_format fmt))
    end config.source_format_by_extension
  in
  let cobol =
    [
      "dialect",
      `String config.dialect_name;

      "sourceFormat",
      `String (Cobol_config.Options.string_of_format config.source_format);

      "sourceFormatByExtension",
      `Assoc source_format_by_extension;

      "copybooks",
      `List copybooks;

      "copyexts",
      `List (List.map (fun s -> `String s) config.libexts);

      "excludeDirs",
      `List (List.map (fun s -> `String s) config.exclude_dirs);

      "mfComment",
      `Bool config.mf_comment;
    ]
  in
  if flat
  then `Assoc (List.map (fun (k, v) -> "cobol."^k, v) cobol)
  else `Assoc ["cobol", `Assoc cobol]

(** Caching *)

type cached = Superbol_project.cached

let to_cache project =
  Superbol_project.to_cache project

let of_cache ~rootdir ~layout cached =
  try
    show_n_forget_diagnostics @@
    Superbol_project.of_cache ~platform:Lsp_platform.record ~rootdir ~layout
      cached
  with Superbol_project.Config.ERROR e ->
    on_project_config_error e ~rootdir ~layout
