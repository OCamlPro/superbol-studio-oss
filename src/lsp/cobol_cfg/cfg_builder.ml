(******************************************************************************)
(*                                                                            *)
(*     Copyright (c) 2021-2023 OCamlPro SAS                                   *)
(*                                                                            *)
(*     All rights reserved.                                                   *)
(*     This file is distributed under the terms of the                        *)
(*     OCAMLPRO-NON-COMMERCIAL license.                                       *)
(*                                                                            *)
(******************************************************************************)

open Cobol_common.Srcloc.TYPES
open Cobol_procedure.Types
open Cobol_unit.Types
open Cfg_types

open Cobol_common.Srcloc.INFIX

module NEL = Cobol_common.Basics.NEL

(* TYPES AND HELPERS *)

type display_name_type =
  | Full
  | Short

let qn_to_strings : Cobol_ptree.qualname -> string * string = function
  | Name { payload; _ } -> payload, ""
  | Qual({ payload = para; _ }, Name { payload = sec; _ }) -> para, sec
  | _ -> raise @@ Invalid_argument
        "qn with more than 2 qualification levels cannot \
         come from a paragraph or section"

let qn_to_fullname qn =
  let name, qual = qn_to_strings qn in
  if qual == ""
  then name
  else name ^ " IN " ^ qual

let prefix_to_string prefix =
  begin match prefix with
    | CallGeneral i ->
        Pretty.to_string "CALL %a" Cobol_procedure.Printer.pp_ident_or_literal i
    | CallProto { prototype = CallProtoNested; _ }-> "CALL NESTED"
    | CallProto { called; prototype = CallProtoIdent i }->
        Pretty.to_string "CALL %a AS %a"
          Fmt.(option Cobol_procedure.Printer.pp_ident_or_literal) called
          Cobol_procedure.Printer.pp_ident i
  end |> Str.global_replace (Str.regexp "\"") "\\\""

let entry_stmt_to_string_loc = function
  | EntryForGoTo { payload; loc }
  | EntryUsing { entry_name={ payload; loc }; _ }
  | EntrySimple { payload; loc } ->
      Str.global_replace (Str.regexp "\"") "\\\""
        (Pretty.to_string "ENTRY \"%s\"" payload),
      loc

(* CFG MODULE *)

let is_entry n =
  match n.typ with
  | External _ | Normal _ | Collapsed _ | Split _ -> false
  | Entry _ -> true

(* DEFAULT CFG BUILDER FUNCTION *)

let node_idx = ref 0
let next_node_idx () =
  node_idx := !node_idx + 1;
  !node_idx

let call_stmt_section_name = "__CALL_STMT__"

let reset_global_counter () =
  node_idx := 0

let build_node
    ?(display_name_type=Full)
    ~enclosing_section ~cu paragraph =
  let { jumps; will_fallthru; terminal;
        skip_remaining = _ } : Cfg_jumps.JumpsCollector.acc =
    let v = Cfg_jumps.JumpsCollector.folder ~enclosing_section ~cu in
    Cobol_unit.Visitor.fold_paragraph' v paragraph
      Cfg_jumps.JumpsCollector.init
  in
  let section_name =
    Option.fold ~none:"" ~some:(~&) enclosing_section.section_name in
  let paragraph_name =
    (* Section header paragraphs are named after their section *)
    match ~&paragraph.paragraph_name, enclosing_section.section_name with
    | Some qn, _ -> Some qn
    | None, Some sn -> Some (Cobol_ptree.Name sn &@<- sn)
    | None, None -> None
  in
  let typ, loc = match paragraph_name with
    | None -> Entry `Paragraph, ~@paragraph
    | Some qn ->
        let fullqn = Cfg_jumps.full_qn' ~enclosing_section ~cu qn in
        let full_name = qn_to_fullname fullqn in
        let short_name, _ = qn_to_strings fullqn in
        let display_name = match display_name_type with
          | Full -> full_name
          | Short -> short_name
        in Normal (full_name, display_name), ~@qn
  in {
    id = next_node_idx ();
    section_name;
    loc = Some loc;
    jumps;
    will_fallthru;
    terminal;
    typ;
  }

let new_node ~typ =
  let loc_of ~(qn: Cobol_ptree.qualname) = match qn with
    | Name name
    | Qual (name, _) -> ~@name in
  let typ, loc, section_name = match typ with
    | `External qn ->
        let _para, section = qn_to_strings qn in
        External (qn_to_fullname qn), Some (loc_of ~qn), section
    | `EntryPoint -> Entry `Point, None, ""
    | `EntryStmt ({ payload; loc }, id) ->
        Entry (`Statement payload), Some loc, id
    | `Call s ->
        External s, None, call_stmt_section_name
  in {
    id = next_node_idx ();
    section_name;
    loc;
    jumps = Cfg_jumps.Jumps.empty;
    will_fallthru = true;
    terminal = false;
    typ;
  }

let build_edges nodes =
  let module StringMap = Map.Make(String) in
  let find_or_add smap ~typ =
    let string_id = match typ with
      | `External qn -> qn_to_fullname qn
      | `EntryStmt ({ payload; _ }, _) -> payload
      | `Call name -> name in
    match StringMap.find_opt string_id smap with
    | Some node -> smap, node
    | None ->
        let node = new_node ~typ in
        StringMap.add string_id node smap, node
  in
  let rec edge_builder_aux ~vertexes g nodes =
    let g, vertexes = match nodes with
      | ({ jumps; _ } as current)::_ ->
          Cfg_jumps.Jumps.fold begin fun uncond (g, vertexes) ->
            match uncond with
            | GoDepending qn
            | Go qn ->
                let vertexes, next = find_or_add vertexes ~typ:(`External qn) in
                CFG.add_edge_e g (current, Go, next),
                vertexes
            | Perform qn ->
                let vertexes, next = find_or_add vertexes ~typ:(`External qn) in
                CFG.add_edge_e g (current, Perform, next),
                vertexes
            | Call prefix ->
                let vertexes, next =
                  find_or_add vertexes ~typ:(`Call (prefix_to_string prefix)) in
                CFG.add_edge_e g (current, Perform, next),
                vertexes
            | Entry entry_stmt ->
                let name, loc = entry_stmt_to_string_loc entry_stmt in
                let vertexes, next =
                  find_or_add vertexes ~typ:(`EntryStmt (name &@ loc, current.section_name)) in
                CFG.add_edge_e g (next, FallThrough, current),
                vertexes
          end jumps (g, vertexes)
      | [] -> g, vertexes
    in
    match nodes with
    | ({ will_fallthru; _ } as current)::next::tl
      when will_fallthru ->
        edge_builder_aux ~vertexes (CFG.add_edge g current next) (next::tl)
    | _::tl -> edge_builder_aux ~vertexes g tl
    | [] -> g
  in
  let g, vertexes = List.fold_left begin fun (g, vertexes) node ->
      CFG.add_vertex g node,
      match node.typ with
      | Normal (full_name, _) ->
          (* Also register the first node of each section under the section name,
             in case the section starts with a named paragraph *)
          StringMap.add full_name node vertexes
          |> StringMap.update node.section_name (function
              | None when node.section_name <> "" -> Some node
              | x -> x)
      | _ ->  vertexes
    end (CFG.empty, StringMap.empty) nodes
  in
  edge_builder_aux ~vertexes g nodes

let cfg_of ~(cu: cobol_unit) =
  reset_global_counter ();
  let nodes = List.concat_map (fun section ->
      List.map (fun p -> build_node ~enclosing_section:~&section ~cu p)
        ~&section.section_paragraphs.list
    ) cu.unit_procedure.procedure_sections
  in
  nodes
  |> begin function (* adding entry point if not already present *)
    | ({ typ = Entry _; _ } as hd )::tl -> { hd with id=0 }::tl
    | l -> { (new_node ~typ:`EntryPoint) with id=0 } :: l
  end
  |> build_edges

let cfg_of_section ~cu (section: section) =
  reset_global_counter ();
  let nodes =
    List.map (fun p ->
        build_node ~display_name_type:Short ~enclosing_section:section ~cu p
      ) section.section_paragraphs.list
  in
  let section_name =
    Option.fold ~none:"" ~some:(~&) section.section_name in
  begin match nodes with
    | ({ typ = Normal (_, name); _ } as entry)::tl when name = section_name ->
        { entry with typ = Entry (`Section name) }::tl
    | l -> (* the section starts with a named paragraph *)
        { (new_node ~typ:`EntryPoint) with
          typ = Entry (`Section section_name); section_name } :: l
  end
  |> build_edges

let graph_material_of_doc ({ group; _ }: Cobol_typeck.Outputs.t) =
  Cobol_unit.Collections.SET.fold
    begin fun { payload = cu; _ } acc ->
      let cu_name =
        Pretty.to_string "%a"
          Cobol_unit.Program.pp_unit_path (Cobol_unit.Program.unit_path cu) in
      let section_graphs = List.filter_map (fun (sec: section with_loc) ->
          match ~&sec.section_name with
          | None -> None
          | Some section_name ->
              let name = Pretty.to_string "%a (%s)"
                  Cobol_ptree.pp_name' section_name
                  cu_name in
              Some (name, `Section (cu, ~&sec))
        ) cu.unit_procedure.procedure_sections in
      (cu_name, `Cu cu) :: section_graphs @ acc
    end group []

let cfg_of_doc ~name checked_doc =
  graph_material_of_doc checked_doc
  |> List.assoc_opt name
  |> function
  | None -> Pretty.invalid_arg "%s is invalid for requested document" name
  | Some `Cu cu -> cfg_of ~cu
  | Some `Section (cu, sec) -> cfg_of_section ~cu sec

let possible_cfgs_of_doc checked_doc =
  graph_material_of_doc checked_doc
  |> List.map fst

(* CFG OPTIONS HANDLER *)

let do_collapse_fallthru g =
  let module IdMap = Map.Make(Int) in
  let get_names_if_collapsable { typ; _ } =
    match typ with
    | Collapsed names -> Some names
    | Normal (_, name) -> Some (NEL.One name)
    | Entry _ | External _ | Split _ -> None in
  let collapse_node ~cfg ~id_map ~node ~pred n_names pred_names =
    let cfg = CFG.fold_succ_e begin fun (_, e, next) cfg ->
        match next.typ with
        | Split next_name
          (* when the same split node already exist, remove the duplicate one *)
          when
            CFG.fold_succ_e begin fun pred_edge acc ->
              acc || match pred_edge with
              | (_, pred_e, { typ = Split name; _ }) ->
                  Stdlib.(=) pred_e e &&
                  String.equal name next_name
              | _ -> false
            end cfg pred false
          -> CFG.remove_vertex cfg next
        | _ -> CFG.add_edge_e cfg (pred, e, next)
      end cfg node cfg in
    let id_map = IdMap.update pred.id
        begin function
          | None -> Some (NEL.append n_names pred_names)
          | Some names -> Some (NEL.append n_names names)
        end id_map in
    CFG.remove_vertex cfg node, id_map
  in
  let id_map = IdMap.empty in
  let cfg, id_map =
    CFG.fold_vertex begin fun node (cfg, id_map) ->
      match get_names_if_collapsable node with
      | None -> (cfg, id_map)
      | Some n_names ->
          match CFG.pred_e cfg node with
          | [(({ typ = Normal (_, pred_name); _ } as pred), FallThrough, _)] ->
              collapse_node ~cfg ~id_map ~node ~pred n_names (NEL.One pred_name)
          | [(({ typ = Collapsed pred_names ; _ } as pred), FallThrough, _)] ->
              collapse_node ~cfg ~id_map ~node ~pred n_names pred_names
          | _ -> cfg, id_map
    end g (g, id_map) in
  CFG.map_vertex begin fun node ->
    match IdMap.find_opt node.id id_map with
    | None -> node
    | Some names -> { node with typ = Collapsed (NEL.rev names) }
  end cfg

let do_hide_unreachable g =
  let rec aux cfg =
    let did_remove, cfg =
      CFG.fold_vertex begin fun n (did_remove, cfg) ->
        if CFG.in_degree cfg n <= 0 && not (is_entry n)
        then true, CFG.remove_vertex cfg n
        else did_remove, cfg
      end cfg (false, cfg)
    in
    if did_remove then aux cfg else cfg
  in aux g

let clone_node node =
  { node with id = next_node_idx (); }

let do_split_nodes ~ids ~limit g =
  let split_typ { typ; _ } =
    match typ with
    | External name -> Some (External name, true)
    | Normal (_, name) -> Some (Split name, false)
    | Entry _ | Split _ | Collapsed _ -> None
  in
  let is_above_limit n =
    match limit with
    | Some limit -> CFG.in_degree g n >= limit
    | None -> false
  in
  CFG.fold_vertex begin fun n cfg ->
    match split_typ n with
    | Some (typ, remove_original)
      when is_above_limit n || List.mem n.id ids ->
        let cfg = CFG.fold_pred_e begin fun edge cfg ->
            let cfg = CFG.remove_edge_e cfg edge in
            let n_clone = { (clone_node n) with typ } in
            let (pred, edge, _) = edge in
            let cfg = CFG.add_edge_e cfg (pred, edge, n_clone) in
            cfg
          end cfg n cfg in
        if remove_original
        then CFG.remove_vertex cfg n
        else cfg
    | _ -> cfg
  end g g

let find_node_with ~id cfg =
  CFG.fold_vertex begin fun node -> function
    | None when node.id == id -> Some node
    | acc -> acc
  end cfg None

let restrict_to_descendents id cfg =
  let module Ids = Set.Make(Int) in
  match find_node_with ~id cfg with
  | None -> cfg
  | Some node ->
      let ids = Ids.singleton node.id in
      let module Dfs = Graph.Traverse.Dfs (CFG) in
      let ids = Dfs.fold_component begin fun node ids ->
          Ids.add node.id ids
        end ids cfg node in
      CFG.fold_vertex begin fun node cfg ->
        if Ids.mem node.id ids
        then cfg
        else CFG.remove_vertex cfg node
      end cfg cfg


let max_depth = 3
let restrict_to_neighborhood id cfg =
  let module Nodes = Set.Make(Node) in
  match find_node_with ~id cfg with
  | None -> cfg
  | Some node ->
      let nodes = Nodes.singleton node in
      let rec explore prev_depth_nodes explored_nodes depth =
        if depth > max_depth
        then explored_nodes
        else
          let next_depth_nodes = Nodes.fold begin fun node new_nodes ->
              CFG.fold_succ begin fun succ new_nodes ->
                if Nodes.mem succ explored_nodes
                then new_nodes
                else Nodes.add succ new_nodes
              end cfg node new_nodes
            end prev_depth_nodes Nodes.empty in
          let explored_nodes = Nodes.union explored_nodes prev_depth_nodes in
          explore next_depth_nodes explored_nodes (depth+1)
      in
      let reachables = explore nodes nodes 0 in
      let all_nodes = CFG.fold_pred begin fun pred reachables ->
          Nodes.add pred reachables
        end cfg node reachables in
      CFG.fold_vertex begin fun node cfg ->
        if Nodes.mem node all_nodes
        then cfg
        else CFG.remove_vertex cfg node
      end cfg cfg

let remove_nodes ids cfg =
  List.fold_left begin fun cfg id ->
    match find_node_with ~id cfg with
    | None -> cfg
    | Some node -> CFG.remove_vertex cfg node
  end cfg ids

let handle_cfg_options ~(options: Cfg_options.t) cfg =
  cfg
  |> (match options.transformation with
      | Some Cfg_options.Descendents id -> restrict_to_descendents id
      | Some Cfg_options.Neighborhood id -> restrict_to_neighborhood id
      | _ -> Fun.id)
  |> (if options.hide_unreachable && Option.is_none options.transformation
      then do_hide_unreachable else Fun.id)
  |> (match options.hidden_nodes with
      | [] -> Fun.id
      | l -> remove_nodes l)
  |> do_split_nodes
    ~ids:options.split_nodes
    ~limit:options.in_degree_upper_limit
  |> (if options.collapse_fallthru then do_collapse_fallthru else Fun.id)

(* GRAPH OUTPUT FORMAT *)

let make ~(options: Cfg_options.t) ~name (checked_doc: Cobol_typeck.Outputs.t) =
  let cfg = cfg_of_doc ~name checked_doc in
  let cfg_with_options = handle_cfg_options ~options cfg in
  (cfg, cfg_with_options)
