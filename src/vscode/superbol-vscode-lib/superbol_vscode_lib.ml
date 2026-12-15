(**************************************************************************)
(*                                                                        *)
(*                        SuperBOL OSS Studio                             *)
(*                                                                        *)
(*                                                                        *)
(*  Copyright (c) 2023 OCamlPro SAS                                       *)
(*                                                                        *)
(*  All rights reserved.                                                  *)
(*  This source code is licensed under the MIT license found in the       *)
(*  LICENSE.md file in the root directory of this source tree.            *)
(*                                                                        *)
(*                                                                        *)
(**************************************************************************)

open Promise.Syntax

module Types = struct
  type superbol_instance = Superbol_instance.t
  include Superbol_types
end

(* --- *)

let current_instance = ref None

let activate ?additional_lm_tools ~lsp_server_prefix
    (extension: Vscode.ExtensionContext.t) =
  let instance = Superbol_instance.make ~lsp_server_prefix ~context:extension in
  current_instance := Some instance;

  Superbol_instance.subscribe_disposable instance @@
  Vscode.Tasks.registerTaskProvider
    ~type_:Superbol_tasks.type_
    ~provider:(Superbol_tasks.provider instance);
  Superbol_instance.start_autorestarter instance;

  Superbol_commands.register_all extension instance;
  Superbol_cache_status.start instance
    ~click_command:Superbol_cache_view.show_command;
  Superbol_cache_view.start instance;
  Superbol_lm_tools.register instance ?additional_tools:additional_lm_tools;
  Superbol_instance.on_language_server_start instance
    (Superbol_workspace.publish_cached_diagnostics_on_start instance);
  let* () = Superbol_instance.start_language_server instance in
  Promise.return instance

let deactivate () =
  match !current_instance with
  | Some instance ->
      Superbol_instance.stop_language_server instance
  | None ->
      Promise.return ()

module Printer = Superbol_printer
module Instance = Superbol_instance
module Config = Superbol_config
module Extension = Superbol_extension
module Lm_tools = Superbol_lm_tools
