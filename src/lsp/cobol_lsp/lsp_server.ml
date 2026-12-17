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

open Lsp_imports
open Lsp.Types
open Lsp_types

module DIAGS = Cobol_common.Diagnostics
module CACHED_DIAGS = Superbol_project.Cached_diagnostics
module CACHE_QUERIES = Superbol_project.Cache_queries
module IMap = Map.Make (Int)

module TYPES = struct

  type registry = {                                                (* private *)
    projects: Lsp_project.SET.t;
    docs: Lsp_document.t URIMap.t;
    indirect_diags: Lsp_diagnostics.t URIMap.t; (* diagnostics for other URIs
                                                   mentioned by docs in
                                                   `docs` *)
    pending_tasks: pending_tasks;
    sub_state: sub_state;
    params: params;
  }

  and sub_state =
    {
      (* Internal flag used to prevent emitting a warning when loading existing
         projects during server initialization.

         During this phase, we register for "workspace/didChangeConfiguration"
         notifications, but VSCode seems to send one global configuration change
         directly afterwards.  We want to ignore that one, as client
         configurations are pulled on an on-demand and per-project basis.  *)
      ignore_next_client_config_changes: bool;

      (* The "superbol.cobol" section of the last
         "workspace/didChangeConfiguration" notification, to tell whether it
         changed, as other sections are watched too (see
         {!client_config_sections}). *)
      last_client_cobol_settings: Yojson.Safe.t option;
    }

  and pending_tasks = {
    delayed_id: int;
    delayed: sink_continuation IMap.t;
  }

  and sink_continuation =
    | Sink: (registry, _) continuation -> sink_continuation

  and ('a, 'b) continuation = {
    request: 'b Lsp.Server_request.t;
    f: 'b -> registry -> 'a;
  }

  type state =
    | NotInitialized of lsp_config (* At startup and until "initialize" request *)
    | Initialized of params       (* After "initialize" and before "initialized"
                                     notif *)
    | Running of registry        (* After "initialized" and before "shutdown" *)
    | ShuttingDown               (* From "shuntdown" until "exit" notif *)
    | Exit of exit_status        (* After "exit" notif *)

  and exit_status = (unit, string) result

  type 'a error =
    | InvalidStatus of state
    | UnhandledRequest of 'a Lsp.Client_request.t
    | UnknownRequest of string

  exception Document_not_found of TextDocumentIdentifier.t

  let () =
    Printexc.register_printer (function
        | Document_not_found { uri } ->
          let uri = DocumentUri.to_string uri in
          let msg =
            Printf.sprintf "Lsp_server.Document_not_found { uri = '%s' }" uri in
          Some msg
        | _ -> None)

end
include TYPES

type t = registry



(** {2 Management of client responses}

    Implements scheduling of promises that await on responses for requests to
    the client.} *)


(** Promises, internal to this module. *)
type 'a promise =
  | Now: 'a -> 'a promise
  | Wait: ('a promise * registry, _) continuation -> 'a promise


let now x registry: _ promise * t =
  Now x, registry


let await_response ~request ~f registry: _ promise * t =
  Wait { request; f }, registry


let delay
    ({ pending_tasks = { delayed; delayed_id }; _ } as registry)
    ~(request: 'a Lsp.Server_request.t)
    ~(f: 'a -> t -> t)
  : t =
  (* Lsp_io.log_info "Sending@ server@ request@ with@ ID@ %d" delayed_id; *)
  Lsp_io.send_request @@
  Lsp.Server_request.to_jsonrpc_request ~id:(`Int delayed_id) request;
  { registry with
    pending_tasks =
      { delayed = IMap.add delayed_id (Sink { request; f }) delayed;
        delayed_id = succ delayed_id } }


let delay_unit: t -> request: unit Lsp.Server_request.t -> t =
  delay ~f:(fun () registry -> registry)


let rec perform (f: 'a -> t -> t) ~(after: 'a promise * t) : t =
  match after with
  | Now y, registry ->
      f y registry
  | Wait { request; f = f' }, registry ->
      delay registry ~request
        ~f:(fun x registry -> perform f ~after:(f' x registry))


let ignore_promise_result: 'a promise * t -> t = fun after ->
  perform (fun _ registry -> registry) ~after


let on_client_response id response
    ({ pending_tasks = { delayed; _ }; _ } as registry) =
  try                                      (* TODO: handle malformed response *)
    let Sink { request; f } = IMap.find id delayed in
    let registry =
      { registry with
        pending_tasks = { registry.pending_tasks with
                          delayed = IMap.remove id delayed } }
    in            (* TODO: dedicated handling of errors in `response_of_json` *)
    try
      f (Lsp.Server_request.response_of_json request response) registry
    with
    | Jsonrpc.Json.Of_json (error, json) ->
        Lsp_io.log_error
          "Recieved@ a@ response@ with@ invalid@ format@ (%s):@ %a"
          error Yojson.Safe.pp json;
        Lsp_io.log_info "request: %a" Yojson.Safe.pp
          (Jsonrpc.Request.yojson_of_t @@
           Lsp.Server_request.to_jsonrpc_request ~id:(`Int id) request);
        Lsp_io.log_info "response: %a" Yojson.Safe.pp response;
        registry
    | e ->
        Lsp_io.log_error "Exception@ raised@ in@ delayed@ computation:@ %a"
          Fmt.exn e;
        registry
  with Not_found ->
    Lsp_io.log_error "Response@ with@ unkown@ ID@ %d@ received" id;
    registry


let on_client_error id ({ pending_tasks = { delayed; _ }; _ } as registry) =
  { registry with
    pending_tasks = { registry.pending_tasks with
                      delayed = IMap.remove id delayed } }


(** {2 Handling of diagnostics for non-opened documents} *)


(** [publishes_diagnostics ~project registry] tells whether diagnostics of
    documents of [project] are to be published. *)
let publishes_diagnostics ~project registry =
  registry.params.config.force_syntax_diagnostics ||
  Cobol_config.dialect (Lsp_project.config project).cobol_config = COBOL85


let dispatch_diagnostics (Lsp_document.{ project; _ } as doc) registry =
  let uri = Lsp_diagnostics.normalize_uri (Lsp_document.uri doc) in
  let diags = Lsp_document.diagnostics doc in
  let rootdir = Lsp_project.rootdir project in
  let indirect4uri =
    if diags <> DIAGS.Set.none
    then URIMap.empty                         (* stick to the new diagnostics *)
    else URIMap.filter (fun _ -> URIMap.mem uri) registry.indirect_diags
  in
  if URIMap.is_empty indirect4uri then begin
    let all_diags =
      Lsp_diagnostics.translate diags ~uri
        ~rootdir:(Lsp_project.string_of_rootdir rootdir)
        ~focus_on_main_doc: false
    in
    (* Note here we may publish diagnostics for non-opened documents.  LSP
       protocol does not seem to forbid that (but some editors just ignore
       those).  *)
    if publishes_diagnostics ~project registry
    then Lsp_diagnostics.publish all_diags;
    { registry with
      indirect_diags =
        (* Register published diagnostics for the other documents in case they
           are opened in the future. *)
        URIMap.merge (fun _ _ new_ -> new_) registry.indirect_diags @@
        URIMap.singleton uri (URIMap.remove uri all_diags) }
  end else begin          (* publish indirect diagnostics for the doc instead *)
    let all_diags =
      URIMap.fold begin fun _main_uri ->
        URIMap.union (fun _ a b -> Some (List.rev_append a b))
      end indirect4uri URIMap.empty
    in
    if publishes_diagnostics ~project registry
    then Lsp_diagnostics.publish all_diags;
    registry
  end


let dispatch_all_diagnostics registry =
  URIMap.fold (fun _ -> dispatch_diagnostics) registry.docs registry


(** Registration for client notifications *)


let config_watch_registration_id ~rooturi =
  "watch-superbol.toml-" ^
  Digest.(to_hex @@ string @@ DocumentUri.to_string rooturi)


let start_watching_config_of ~project registry ~pattern_kind =
  let registration =
    RegistrationParams.create ~registrations:[
      let rooturi = Lsp_project.rooturi project in
      let watchers =
        (* Note: basic glob patterns that try matching only in rootdir do not
           seem to work (in VS Code).  Watch in any sub-dir? *)
        let globPattern = match pattern_kind with
          | `any ->
              `RelativePattern (RelativePattern.create
                                  ~pattern:"**/superbol.toml"
                                  ~baseUri:(`URI rooturi))
          | `absolute ->                (* assume root path is ok as a pattern *)
              `Pattern (Lsp_utils.path_of_uri rooturi ^ "/superbol.toml")
        in
        FileSystemWatcher.[
          create () ~globPattern ~kind:Create;
          create () ~globPattern ~kind:Change;
          create () ~globPattern ~kind:Delete;
        ]
      in
      Registration.create ()
        ~id:(config_watch_registration_id ~rooturi)
        ~method_:"workspace/didChangeWatchedFiles"
        ~registerOptions:
          DidChangeWatchedFilesRegistrationOptions.(yojson_of_t @@
                                                    create ~watchers)
    ]
  in
  delay_unit registry
    ~request:(ClientRegisterCapability registration)


let maybe_start_watching_config_of ~project registry =
  match registry.params.with_client_file_watcher with
  | `yes pattern_kind ->
      start_watching_config_of ~project registry ~pattern_kind
  | `no ->
      registry


let stop_watching_config_of ~project registry =
  let unregistration =
    UnregistrationParams.create ~unregisterations:[
      let rooturi = Lsp_project.rooturi project in
      Unregistration.create
        ~id:(config_watch_registration_id ~rooturi)
        ~method_:"workspace/didChangeWatchedFiles"
    ]
  in
  delay_unit registry
    ~request:(ClientUnregisterCapability unregistration)


let maybe_stop_watching_config_of ~project registry =
  if registry.params.with_client_file_watcher <> `no
  then stop_watching_config_of ~project registry
  else registry


(* Changes to [files.encoding] in the [[cobol]] section count as changes to
   [files.encoding] in VS Code.  Watching [[cobol]] as a whole would make the
   client read it without a resource, which VS Code warns about. *)
let client_config_sections =
  ["superbol.cobol"; "files.encoding"]

let start_watching_client_config registry =
  let registration =
    RegistrationParams.create ~registrations:[
      let section = `List client_config_sections in
      Registration.create ()
        ~id:"watch-client-settings"
        ~method_:"workspace/didChangeConfiguration"
        ~registerOptions:
          DidChangeConfigurationRegistrationOptions.(yojson_of_t @@
                                                     create () ~section)
    ]
  in
  delay_unit registry
    ~request:(ClientRegisterCapability registration)


let maybe_start_watching_client_config registry =
  if registry.params.config.enable_client_configs &&
     registry.params.with_client_config_watcher
  then start_watching_client_config registry
  else registry


(** {1 Registry management} *)


(** {2 Projects} *)


let add_project project r =
  let projects = Lsp_project.SET.add project r.projects in
  if projects == r.projects
  then r
  else maybe_start_watching_config_of ~project { r with projects }


let remove_project project r =
  let projects = Lsp_project.SET.remove project r.projects in
  if projects == r.projects
  then r
  else maybe_stop_watching_config_of ~project { r with projects }


(** {3 Per-project cache} *)


let save_project_caches { params; docs; _ } =
  Lsp_project_cache.save ~params docs


(** [use_preset_client_config_for ~project registry] configures [project]
    when the server has no client to request settings from.  Settings given to
    the server take precedence over those saved in [project]. *)
let use_preset_client_config_for ~project registry =
  let config = registry.params.config in
  let saved =
    match Lsp_client_settings.load project ~platform:Lsp_platform.record
            ~layout:config.lsp_project_layout with
    | Ok saved ->
        saved
    | Error msg ->
        Lsp_io.log_warn "Ignoring@ saved@ client@ settings:@ %s" msg;
        Lsp_client_settings.none
  in
  let given arg ~default = if Option.is_some arg then arg else default in
  let encoding =
    given config.client_file_encoding ~default:saved.file_encoding in
  if Option.is_some encoding then
    Superbol_project.set_source_encoding encoding project;
  begin match given config.client_cobol_settings
                ~default:saved.cobol_settings with
    | Some assoc when not (Sys.file_exists project.Lsp_project.config_filename) ->
        ignore (Lsp_project.update_project_config assoc project)
    | Some _ | None ->
        ()
  end;
  now project registry


let load_project_cache ~rootdir
    ({ params = { config = { lsp_project_layout = layout; _ }; _ } as params;
       docs = _old_docs; _ } as registry) =
  match Lsp_project_cache.load ~params ~layout ~rootdir with
  | None ->
      registry
  | Some project when params.config.enable_client_configs ->
      add_project project registry
  | Some project ->
      (* Projects restored from a cache get the preset client settings as
         well. *)
      ignore_promise_result @@
      use_preset_client_config_for ~project (add_project project registry)


(** {2 Documents} *)


(** Note: also saves the document in cache. *)
let add_or_replace_doc doc registry =
  let docs = URIMap.add (Lsp_document.uri doc) doc registry.docs in
  if docs == registry.docs then registry else { registry with docs }


(** {3 Error reporting} *)


let document_error_while_ operation doc e backtrace registry =
  let backtrace = Printexc.raw_backtrace_to_string backtrace in
  Lsp_io.log_error
    "Internal error while %(%) document: %a%s" operation Fmt.exn e
    (if backtrace = "" then "" else "\n" ^ backtrace);
  add_or_replace_doc doc registry



(** {3 Configuration} *)


let extract_docs_of ~project registry =
  let out_of_date_docs, docs =
    URIMap.partition begin fun _ doc ->
      Superbol_project.have_same_rootdirs doc.Lsp_document.project project
    end registry.docs
  in
  { registry with docs }, out_of_date_docs


let reload_docs_of ~project out_of_date_docs registry =
  (* FIXME: may there be out-of-date diagnostics in
     `registry.indirect_diags`? *)
  URIMap.fold begin fun _ doc registry ->
    (* TODO: send relevant "refresh" server requests. *)
    let doc = Lsp_document.reload { doc with project } in
    let registry = dispatch_diagnostics doc registry in
    let registry = add_or_replace_doc doc registry in
    if registry.params.with_semantic_tokens
    then (delay_unit ~request:SemanticTokensRefresh registry |>
          delay_unit ~request:WorkspaceDiagnosticRefresh)
    else registry
  end out_of_date_docs registry


let use_client_config_for ~project (configs: Yojson.Safe.t list) registry =
  (* Every call to this function should be guarded with this flag: *)
  assert registry.params.config.enable_client_configs;
  if Sys.file_exists project.Lsp_project.config_filename
  then now project registry
  else begin
    Lsp_io.log_info "Received@ client@ configuration:@ @[%a@]"
      (Yojson.Safe.pretty_print ~std:false) (`List configs);
    let registry, out_of_date_docs = match configs with
      | [`Assoc assoc] ->
          if Lsp_project.update_project_config assoc project
          then extract_docs_of ~project registry     (* configuration changed *)
          else registry, URIMap.empty                (* no doc is outdated *)
      | [`Null] ->
          registry, URIMap.empty
      | _ ->
          Lsp_io.log_warn "Invalid@ configuration@ item: %s"
            (Yojson.Safe.to_string @@ `List configs);
          registry, URIMap.empty
    in
    now project @@ reload_docs_of ~project out_of_date_docs registry
  end


(** {3 Encoding of files} *)

(* The client decodes files according to [files.encoding], unless the [[cobol]]
   section overrides it.  The client applies language-specific settings only
   when given a language, which it is not when answering
   "workspace/configuration" requests: so the [[cobol]] section is requested
   as a whole, and takes precedence, as in VS Code. *)
let file_encoding_sections = ["files.encoding"; "[cobol]"]

let file_encoding_in_client_config (configs: Yojson.Safe.t list) =
  let encoding_in_overrides = function
    | `Assoc overrides ->
        begin match List.assoc_opt "files.encoding" overrides,
                    List.assoc_opt "files" overrides with
        | Some (`String name), _ -> Some name
        | _, Some (`Assoc files) ->
            (match List.assoc_opt "encoding" files with
             | Some (`String name) -> Some name
             | _ -> None)
        | _ -> None
        end
    | _ ->
        None
  in
  match configs with
  | [encoding; cobol_overrides] ->
      begin match encoding_in_overrides cobol_overrides, encoding with
        | Some name, _ | None, `String name -> Some name
        | None, _ -> None
      end
  | _ ->
      None

let use_file_encoding_for ~project configs =
  let encoding =
    match file_encoding_in_client_config configs with
    | None ->
        None
    | Some name ->
        match Cobol_common.Text_encoding.of_name name with
        | Ok encoding ->
            Some encoding
        | Error msg ->
            Lsp_io.log_warn "%s;@ files@ that@ are@ not@ open@ are@ read@ as@ \
                             they@ are" msg;
            None
  in
  Superbol_project.set_source_encoding encoding project

let is_workspace_folder ~project registry =
  let rootdir = Lsp_project.(string_of_rootdir @@ rootdir project) in
  List.exists begin fun folder ->
    let dirname = Lsp_utils.path_of_uri folder in
    match Superbol_project.rootdir_at ~dirname with
    | dir -> Superbol_project.string_of_rootdir dir = rootdir
    | exception Invalid_argument _ -> false
  end registry.params.workspace_folders

(* The root of other projects may be any directory that holds an open file: do
   not write there. *)
let save_client_config_for ~project ?cobol_settings registry =
  if is_workspace_folder ~project registry then
    Result.iter_error
      (Lsp_io.log_warn "Unable@ to@ save@ client@ settings:@ %s") @@
    Lsp_client_settings.save ~platform:Lsp_platform.record
      ~layout:registry.params.config.lsp_project_layout
      { cobol_settings; file_encoding = project.config.source_encoding } project

let client_config_items ~project sections =
  let scopeUri = Lsp.Uri.to_string @@ Lsp_project.rooturi project in
  List.map (fun section -> ConfigurationItem.create () ~scopeUri ~section)
    sections


(** {3 Client configuration} *)

let request_n_use_client_config_for ~project
    ?(silence_ignored_settings_warning = false) registry =
  (* Every call to this function should be guarded with this flag: *)
  assert registry.params.config.enable_client_configs;
  if Sys.file_exists project.Lsp_project.config_filename
  then begin
    (* TODO (maybe): always carry on with the subsequent
       "workspace/configuration" request, and check whether some of the client
       settings don't not match with the project settings afterwards before
       emiting the warning (in `use_client_config_for`)? *)
    if not silence_ignored_settings_warning then
      Lsp_io.notify_warn "New@ settings@ overriden@ by@ existing@ project@ \
                          configuration@ file@ at@ %s.@\n@\nPlease@ edit@ this@ \
                          file@ instead." project.config_filename;
    (* The encoding of files does not affect the project or its open documents:
       carry on without waiting for it. *)
    now project @@
    delay registry
      ~request:(WorkspaceConfiguration
                  { items = client_config_items ~project
                        file_encoding_sections })
      ~f:(fun configs registry -> use_file_encoding_for ~project configs;
           save_client_config_for ~project registry;
           registry)
  end else begin
    await_response registry
      ~request:(WorkspaceConfiguration
                  { items = client_config_items ~project
                        ("superbol.cobol" :: file_encoding_sections) })
      ~f:begin fun configs registry ->
        match configs with
        | config :: encoding_configs ->
            use_file_encoding_for ~project encoding_configs;
            let cobol_settings =
              match config with `Assoc assoc -> Some assoc | _ -> None in
            save_client_config_for ~project ?cobol_settings registry;
            use_client_config_for ~project [config] registry
        | [] ->
            use_client_config_for ~project configs registry
      end
  end


(** [configure_project ~project registry] retrieves the client settings for
    [project], from the client if the server requests them, or else from the
    configuration of the server. *)
let configure_project ~project ?silence_ignored_settings_warning registry =
  if registry.params.config.enable_client_configs
  then request_n_use_client_config_for ~project registry
      ?silence_ignored_settings_warning
  else use_preset_client_config_for ~project registry


let cobol_settings_in (changes: Yojson.Safe.t option) =
  match changes with
  | Some (`Assoc settings) ->
      begin match List.assoc_opt "superbol" settings with
        | Some (`Assoc superbol) -> List.assoc_opt "cobol" superbol
        | _ -> None
      end
  | _ ->
      None

let on_client_config_changes ?changes registry =
  let cobol_settings = cobol_settings_in changes in
  if not registry.params.config.enable_client_configs
  then registry
  else if registry.sub_state.ignore_next_client_config_changes
  then begin
    (* Skip the first notification that is automatically sent after registration
       to "workspace/didChangeConfiguration" *)
    { registry with
      sub_state = { ignore_next_client_config_changes = false;
                    last_client_cobol_settings = cobol_settings } }
  end
  else begin
    (* Note we ignore the provided changes as they are not project-specific.
       Instead, we re-request them manually on a per-project basis.  They only
       tell whether the "superbol.cobol" section changed, which projects with a
       configuration file warn they ignore. *)
    let silence_ignored_settings_warning =
      Option.is_some cobol_settings &&
      cobol_settings = registry.sub_state.last_client_cobol_settings
    in
    let registry =
      { registry with
        sub_state = { registry.sub_state with
                      last_client_cobol_settings = cobol_settings } }
    in
    Lsp_project.SET.fold begin fun project registry ->
      ignore_promise_result @@
      request_n_use_client_config_for ~project registry
        ~silence_ignored_settings_warning
    end registry.projects registry
  end


let on_project_config_file_changes changes registry =
  List.fold_left begin fun registry FileEvent.{ type_; uri } ->
    try
      let project = Lsp_project.SET.for_ ~uri registry.projects in
      match type_ with
      | Created | Changed ->
          let registry, out_of_date_docs =
            if Lsp_project.reload_project_config project
            then extract_docs_of ~project registry
            else registry, URIMap.empty
          in
          reload_docs_of ~project out_of_date_docs registry
      | Deleted when registry.params.config.enable_client_configs ->
          ignore_promise_result @@
          request_n_use_client_config_for ~project registry
      | Deleted ->                            (* TODO: reset to default config *)
          registry
    with Not_found ->                             (* change in unknown project *)
      registry
  end registry changes


let refresh_project_configs registry =
  let refresh project registry =
    let problems = Lsp_project.settings_problems_of project <> [] in
    if not (problems || Superbol_project.has_outdated_config project
              ~platform:Lsp_platform.record)
    then registry
    else
      let changed = Lsp_project.reload_project_config project in
      let registry, out_of_date_docs =
        if changed
        then extract_docs_of ~project registry
        else registry, URIMap.empty
      in
      (* Without configuration file, reloading resets every setting. *)
      use_preset_client_config_for ~project registry |>
      ignore_promise_result |>
      reload_docs_of ~project out_of_date_docs
  in
  Lsp_project.SET.fold begin fun project registry ->
    try refresh project registry with Sys_error msg ->
      Lsp_io.log_error "Unable@ to@ read@ project@ configuration:@ %s" msg;
      registry
  end registry.projects registry


let on_watched_file_changes changes registry =
  (* Note: for now, we only watch configuration files. *)
  on_project_config_file_changes changes registry



(** [retrieve_project_for ~uri registry] tries to load the project where a
    document at the given URI belongs.  Does nothing if the project is already
    loaded. *)
let retrieve_project_for ~uri registry =
  try
    ignore @@ Lsp_project.SET.for_ ~uri registry.projects;
    (* CHECKME: at this point, we have overlooked any `superbol.toml` that lies
       between the root of the (assumed) project for [uri] and the file at
       [uri].  Not sure it is desirable to support nested projects, though. *)
    registry
  with Not_found ->
    let layout = registry.params.config.lsp_project_layout in
    let rootdir = Lsp_project.rootdir_for ~uri ~layout in
    if Lsp_project.SET.mem_rootdir ~rootdir registry.projects
    then registry
    else load_project_cache ~rootdir registry


(** {3 Diagnostics of documents that are not open} *)


(** [indirect_diags_for ~uri registry] gathers the diagnostics of [uri] that
    the documents registered in [registry.indirect_diags] report. *)
let indirect_diags_for ~uri registry =
  URIMap.fold begin fun _ indirect acc ->
    match URIMap.find_opt uri indirect with
    | Some diags -> List.rev_append diags acc
    | None -> acc
  end registry.indirect_diags []


(** [group_closed_by_project uris registry] groups the [uris] of documents that
    are not open by project, retrieving projects as needed.  Also returns the
    URIs of documents that belong to no known project. *)
let group_closed_by_project uris registry =
  (* Open documents are told apart by their canonical paths, as for workspace
     symbols. *)
  let canonical_path uri =
    Superbol_cache.Witness.canonical_path @@ Lsp_utils.path_of_uri uri in
  let open_files =
    URIMap.fold (fun uri _ -> EzCompat.StringSet.add (canonical_path uri))
      registry.docs EzCompat.StringSet.empty
  in
  List.fold_left begin fun (registry, by_project, missed) uri ->
    if EzCompat.StringSet.mem (canonical_path uri) open_files
    then registry, by_project, missed
    else
      let registry = retrieve_project_for ~uri registry in
      match Lsp_project.SET.for_ ~uri registry.projects with
      | project ->
          let add = function None -> Some [uri] | Some l -> Some (uri :: l) in
          registry, Lsp_project.MAP.update project add by_project, missed
      | exception Not_found ->
          registry, by_project, uri :: missed
  end (registry, Lsp_project.MAP.empty, []) uris


(** [register_cached_diagnostics ~rootdir ~publish ~uri cached (registry,
    mains, others)] registers in [registry.indirect_diags] the diagnostics that
    the document at (normalized) [uri] reports for other documents.  When
    [publish] holds, also records in [mains] the diagnostics that the document
    reports for itself, if any, and adds to [others] the URIs of the documents
    for which the diagnostics reported indirectly may have changed. *)
let register_cached_diagnostics ~rootdir ~publish ~uri cached
    (registry, mains, others) =
  let touch uri _ = URIMap.add uri () in
  if cached.CACHED_DIAGS.copybook then     (* copybooks only show what other *)
    registry, mains, (if publish then touch uri () others else others)
  else                                                 (* documents report *)
    let diags = CACHED_DIAGS.diagnostics cached in
    let all_diags =
      Lsp_diagnostics.translate diags ~uri ~rootdir ~focus_on_main_doc:false in
    let indirect = URIMap.remove uri all_diags in
    let previous = URIMap.find_opt uri registry.indirect_diags in
    let registry =
      { registry with
        indirect_diags = URIMap.add uri indirect registry.indirect_diags } in
    if not publish then
      registry, mains, others
    else
      let own =
        if diags = DIAGS.Set.none then None
        else Some (Option.value ~default:[] @@ URIMap.find_opt uri all_diags)
      in
      registry,
      URIMap.add uri own mains,
      (URIMap.fold touch indirect others |>
       URIMap.fold touch (Option.value ~default:URIMap.empty previous))


(** [send_cached_diagnostics mains others registry] sends the diagnostics of
    every document in [mains], and then of those in [others].  As in
    [dispatch_diagnostics], a document that reports no diagnostic of its own
    shows those that other documents report; open documents that show their
    own are left untouched. *)
let send_cached_diagnostics mains others registry =
  let send_indirect uri =
    Lsp_io.send_diagnostics ~uri (indirect_diags_for ~uri registry) in
  URIMap.iter begin fun uri -> function
    | Some own -> Lsp_io.send_diagnostics ~uri own
    | None -> send_indirect uri
  end mains;
  let open_docs =
    URIMap.fold (fun uri -> URIMap.add (Lsp_diagnostics.normalize_uri uri))
      registry.docs URIMap.empty
  in
  URIMap.iter begin fun uri () ->
    if not (URIMap.mem uri mains) then
      match URIMap.find_opt uri open_docs with
      | Some doc when Lsp_document.diagnostics doc <> DIAGS.Set.none -> ()
      | _ -> send_indirect uri
  end others


(** [publish_cached_diagnostics uris registry]: see the interface.  As
    [dispatch_diagnostics] does, diagnostics that the documents at [uris] report
    for other documents (typically copybooks) are registered in
    [registry.indirect_diags], and other documents that these used to report
    diagnostics for are updated.  URIs are normalized (see
    {!Lsp_diagnostics.normalize_uri}), as are the keys of
    [registry.indirect_diags]; missed URIs are given back as in [uris]. *)
let publish_cached_diagnostics uris registry =
  let registry, by_project, missed = group_closed_by_project uris registry in
  let registry, mains, others, missed =
    Lsp_project.MAP.fold begin fun project uris acc ->
      let uris = List.rev uris in                        (* keep input order *)
      let rootdir = Lsp_project.(string_of_rootdir @@ rootdir project) in
      let publish = publishes_diagnostics ~project registry in
      Lsp_project_cache.cached_diagnostics ~params:registry.params project
        (List.map Lsp_utils.path_of_uri uris) |>
      List.fold_left2 begin fun (registry, mains, others, missed) uri -> function
        | _, None ->
            registry, mains, others, uri :: missed
        | _, Some cached ->
            let uri = Lsp_diagnostics.normalize_uri uri in
            let registry, mains, others =
              register_cached_diagnostics ~rootdir ~publish ~uri cached
                (registry, mains, others) in
            registry, mains, others, missed
      end acc uris
    end by_project (registry, URIMap.empty, URIMap.empty, missed)
  in
  send_cached_diagnostics mains others registry;
  registry, List.rev missed


let create_or_retrieve_project_promise ~rootdir registry =    (* from rootdir *)
  try
    now (Lsp_project.SET.for_rootdir ~rootdir registry.projects) registry
  with Not_found ->                                (* load or init new project *)
    let layout = registry.params.config.lsp_project_layout in
    let project = Lsp_project.for_ ~rootdir ~layout in
    add_project project registry |>
    configure_project ~project ~silence_ignored_settings_warning:true


let create_or_retrieve_doc_project_promise ~uri registry =    (* from doc uri *)
  try
    now (Lsp_project.SET.for_ ~uri registry.projects) registry
  with Not_found ->
    let layout = registry.params.config.lsp_project_layout in
    let rootdir = Lsp_project.rootdir_for ~uri ~layout in
    create_or_retrieve_project_promise ~rootdir registry


let on_write_project_config_command ?uri registry =
  let write_project_config project registry =
    Lsp_io.log_info "Saving@ configuration@ for@ project@ at@ %s"
      Lsp_project.(string_of_rootdir @@ rootdir project);
    Superbol_project.save_config ~verbose:true project;
    registry
  in
  match uri with
  | None ->
      Lsp_project.SET.fold write_project_config registry.projects registry
  | Some uri
    when not (Sys.is_directory (Lsp_utils.path_of_uri uri)) ->
      perform write_project_config
        ~after:(create_or_retrieve_doc_project_promise ~uri registry)
  | Some uri ->
      try
        let dirname = Lsp_utils.path_of_uri uri in
        let rootdir = Superbol_project.rootdir_at ~dirname in   (* may invalid. *)
        let project = Lsp_project.SET.for_rootdir ~rootdir registry.projects in
        write_project_config project registry
      with Not_found | Invalid_argument _ ->
        Lsp_error.request_failed "%s@ is@ not@ the@ root@ directory@ of@ any@ \
                                  project@ from@ the@ workspace"
          (Lsp.Uri.to_string uri)


let get_project_config_command uri registry =
  Lsp_io.log_info "Getting@ configuration@ for@ project@ of@ %s"
    (Lsp.Uri.to_string uri);
  let registry = retrieve_project_for ~uri registry in
  try
    Lsp_project.get_project_config @@
    Lsp_project.SET.for_ ~uri registry.projects
  with Not_found ->
    (* NOTE: for this we need to be able to delay replies to server requests. *)
    Lsp_error.request_failed "%s@ is@ not@ part@ of@ any@ project@ from@ the@ \
                              workspace"
      (Lsp.Uri.to_string uri)


(** {3 Initialization} *)


let load_project_in ~dir registry =
  let layout = registry.params.config.lsp_project_layout in
  let project = Lsp_project.in_existing_dir dir ~layout in
  let registry =
    add_project project @@
    load_project_cache ~rootdir:(Lsp_project.rootdir project) registry
  in
  ignore_promise_result @@                   (* retrieve client configuration *)
  configure_project ~project registry ~silence_ignored_settings_warning:true


let add_workspace_folders folders registry =
  List.fold_left begin fun registry workspace_folder_uri ->
    load_project_in ~dir:(Lsp_utils.path_of_uri workspace_folder_uri) registry
  end registry folders |>
  dispatch_all_diagnostics



let init ~params : registry =
  { params;
    projects = Lsp_project.SET.empty;
    docs = URIMap.empty;
    indirect_diags = URIMap.empty;
    pending_tasks = { delayed_id = 0; delayed = IMap.empty };
    sub_state = { ignore_next_client_config_changes = true;
                  last_client_cobol_settings = None } } |>
  add_workspace_folders params.workspace_folders |>
  maybe_start_watching_client_config


(** {2 Handling of workspace notifications} *)


let unload_project project registry =
  let registry, disposable_docs = extract_docs_of ~project registry in
  save_project_caches { registry with docs = disposable_docs };
  let registry = remove_project project registry in
  registry


let remove_workspace_folders folders registry =
  List.fold_left begin fun registry workspace_folder_uri ->
    try
      let dirname = Lsp_utils.path_of_uri workspace_folder_uri in
      let rootdir = Superbol_project.rootdir_at ~dirname in   (* may invalid. *)
      let project = Lsp_project.SET.for_rootdir ~rootdir registry.projects in
      unload_project project registry
    with Not_found | Invalid_argument _ ->
      Lsp_io.log_error "%s@ is@ not@ a@ known@ workspace@ directory"
        (Lsp.Uri.to_string workspace_folder_uri);
      registry
  end registry folders


let on_change_workspace_folders
    DidChangeWorkspaceFoldersParams.{ event = { added; removed } } registry =
  let uris = List.map (fun x -> x.WorkspaceFolder.uri) in
  let added = uris added and removed = uris removed in
  let workspace_folders =
    added @
    List.filter (fun uri -> not (List.exists (Lsp.Uri.equal uri) removed))
      registry.params.workspace_folders
  in
  { registry with params = { registry.params with workspace_folders } } |>
  remove_workspace_folders removed |>
  add_workspace_folders added


(** {2 Handling of document notifications} *)


let add ~doc:(DidOpenTextDocumentParams.{ textDocument = { uri; _ }; _ } as doc)
    registry =
  let add_in_project project registry =
    try
      match
        Lsp_project_cache.load_document ~project ~params:registry.params ~doc
      with
      | None ->
          let doc = Lsp_document.load ~project ~params:registry.params doc in
          Lsp_project_cache.save_document ~params:registry.params doc;
          let registry = dispatch_diagnostics doc registry in
          add_or_replace_doc doc registry
      | Some doc ->
          let registry = dispatch_diagnostics doc registry in
          add_or_replace_doc doc registry
    with Lsp_document.Internal_error (doc, e, backtrace) ->
      document_error_while_"opening" doc e backtrace registry
  in
  perform add_in_project
    ~after:(create_or_retrieve_doc_project_promise ~uri registry)


let did_open (doc: DidOpenTextDocumentParams.t) registry =
  let uri = doc.textDocument.uri and text = doc.textDocument.text in
  (* Try first with a lookup for the project in a cache, and then by
     creating/loading the project. *)
  let rec aux ~try_cache registry =
    match URIMap.find_opt uri registry.docs with
    (* When opening, we need to check that the text we already have (in cache)
       matches what the client gives us. *)
    | Some doc when String.equal (Lsp.Text_document.text doc.textdoc) text ->
        dispatch_diagnostics doc registry
    | None | Some _ when try_cache ->
        retrieve_project_for ~uri registry |>
        aux ~try_cache:false                   (* try again without the cache *)
    | None | Some _ ->
        add ~doc registry
  in
  aux ~try_cache:true registry


(** Raises {!Document_not_found} if the document is not currently opened. *)
let find_document (TextDocumentIdentifier.{ uri; _ } as doc) { docs; _ } =
  try URIMap.find uri docs
  with Not_found -> raise @@ Document_not_found doc


let did_change DidChangeTextDocumentParams.{ textDocument = { uri; _ };
                                             contentChanges; _ } registry =
  try
    let doc = find_document TextDocumentIdentifier.{ uri } registry in
    let doc = Lsp_document.update doc contentChanges in
    let registry = dispatch_diagnostics doc registry in
    add_or_replace_doc doc registry
  with Lsp_document.Internal_error (doc, e, backtrace) ->
    document_error_while_"updating" doc e backtrace registry


(** Persists the document's cache.  The editor having just written the file, it
    now holds exactly what was parsed --- which is the condition under which a
    cached document can be restored at all --- so this is the moment to keep it,
    rather than waiting for the session to end. *)
let did_save DidSaveTextDocumentParams.{ textDocument = { uri }; _ } registry =
  Option.iter (Lsp_project_cache.save_document ~params:registry.params) @@
  URIMap.find_opt uri registry.docs;
  registry


let did_close DidCloseTextDocumentParams.{ textDocument = { uri } } registry =
  Option.iter Lsp_document.unload @@ URIMap.find_opt uri registry.docs;
  let indirect_uri = Lsp_diagnostics.normalize_uri uri in
  { registry with
    docs = URIMap.remove uri registry.docs;
    indirect_diags = URIMap.remove indirect_uri registry.indirect_diags }


(** {2 Documents read from disk} *)


let open_from_disk ~uri registry =
  let registry = retrieve_project_for ~uri registry in
  let filename = Lsp_utils.path_of_uri uri in
  let text =
    match Lsp_project.SET.for_ ~uri registry.projects with
    | project ->
        Superbol_project.read_source ~platform:Lsp_platform.record project
          filename
    | exception Not_found -> Lsp_platform.record.read_text_file filename
  in
  did_open { textDocument = TextDocumentItem.create ~uri ~languageId:"cobol"
                 ~version:0 ~text } registry


(** {2 Queries} *)


(* Open documents are told apart from walked files by their canonical paths, as
   both may spell the same file differently (e.g. the case of a Windows drive
   letter, that [Lsp_utils.path_of_uri] lowercases). *)
let is_open_file { docs; _ } =
  let canonical_path = Superbol_cache.Witness.canonical_path in
  let open_files =
    URIMap.fold (fun uri _ acc ->
        EzCompat.StringSet.add
          (canonical_path @@ Lsp_utils.path_of_uri uri) acc)
      docs EzCompat.StringSet.empty
  in
  fun filename -> EzCompat.StringSet.mem (canonical_path filename) open_files


let workspace_symbols ({ projects; docs; params; _ } as registry) ~query ~limit =
  (* Symbols of open documents are computed from their current contents. *)
  let open_docs =
    URIMap.fold begin fun uri doc acc ->
      match Lsp_document.checked doc with
      | { ptree; _ } ->
          let filename = Lsp_utils.path_of_uri uri in
          (uri, Lsp_workspace_symbols.of_ptree ~filename ptree) :: acc
      | exception Lsp_document.(Unparseable _ | Copybook _) ->
          acc
    end docs []
  in
  let cached_docs =
    Lsp_project.SET.to_seq projects |>
    Seq.flat_map (Lsp_project_cache.workspace_symbols ~params
                    ~except:(is_open_file registry))
  in
  Lsp_workspace_symbols.search ~query ~limit @@
  Seq.append (List.to_seq open_docs) cached_docs


let workspace_links ({ projects; docs; params; _ } as registry) =
  (* Links of open documents are computed from their current contents. *)
  let open_docs =
    URIMap.fold begin fun uri (Lsp_document.{ project; artifacts; _ } as doc)
      acc ->
      match Lsp_document.checked doc with
      | { ptree; _ } ->
          let filename = Lsp_utils.path_of_uri uri in
          let rootdir = Lsp_project.(string_of_rootdir @@ rootdir project) in
          (filename,
           Lsp_workspace_links.of_analysis ~rootdir ~filename
             ~pplog:artifacts.pplog ptree) :: acc
      | exception Lsp_document.(Unparseable _ | Copybook _) ->
          acc
    end docs []
  in
  let cached_docs =
    Lsp_project.SET.to_seq projects |>
    Seq.flat_map (Lsp_project_cache.workspace_links ~params
                    ~except:(is_open_file registry))
  in
  List.rev_append open_docs (List.of_seq cached_docs)

let workspace_coverage ({ projects; docs; params; _ } as registry) =
  (* Open documents count as analyzed, unless they are copybooks. *)
  let open_programs =
    URIMap.fold begin fun _ doc n ->
      match Lsp_document.checked doc with
      | _ -> n + 1
      | exception Lsp_document.Unparseable _ -> n + 1
      | exception Lsp_document.Copybook _ -> n
    end docs 0
  in
  Lsp_project.SET.fold begin fun project acc ->
    match
      acc,
      Lsp_project_cache.coverage project ~params ~except:(is_open_file registry)
    with
    | Some acc, Some c ->
        Some CACHE_QUERIES.{ programs = acc.programs + c.programs;
                             analyzed = acc.analyzed + c.analyzed }
    | _ -> None
  end projects @@
  Some CACHE_QUERIES.{ programs = open_programs; analyzed = open_programs }


(** {2 Miscellaneous} *)


let jsonrpc_of_error error method_ =
  let (code: Jsonrpc.Response.Error.Code.t), message = match error with
    | InvalidStatus NotInitialized _ ->
        ServerNotInitialized, "Expected 'initialize' request"
    | InvalidStatus Initialized _ ->
        InvalidRequest, "Unexpected request during initialization"
    | InvalidStatus ShuttingDown ->
        InvalidRequest, "Unexpected request while shutting down"
    | InvalidStatus Exit _ ->
        InvalidRequest, "Unexpected request while quitting"
    | InvalidStatus Running _ ->
        InvalidRequest, "Unexpected request while running"
    | UnhandledRequest _ ->
        RequestFailed, Fmt.str "Unhandled request: %s" method_
    | UnknownRequest method_ ->
        MethodNotFound, Fmt.str "Unknown request method: %s" method_
  in
  Jsonrpc.Response.Error.make ~code ~message ()
