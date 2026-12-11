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

open Cobol_procedure.Types                                       (* for terms *)
open Cobol_common.Srcloc.TYPES
open Cir_types
open Types

open Syntax

(* --- *)

(** Conditions with their logical structure, translated into branches. *)
type 'f logical_condition =
  | Constant of bool
  | Test of 'f condition
  | Negation of 'f logical_condition
  | Conjunction of 'f logical_condition * 'f logical_condition
  | Disjunction of 'f logical_condition * 'f logical_condition
  | Equivalence of 'f logical_condition * 'f logical_condition

(* --- *)

let error e = Error (NEL.one e)

let rec resolve_data_reference ~loc ?(subscripts = []) env qn =
  let* access = Env.lookup_named_field qn env in
  let f = access.access_field in
  match access.access_ranges, subscripts with
  | [], [] ->
      Ok { field_ref = Field_in_memory { field = Fixed_field f.fixed_field;
                                         field_info = f.fixed_field_info };
           field_ref_loc = loc }
  | [], subscripts ->
      let locs = NEL.of_rev_list @@ List.rev_map (~@) subscripts in
      Error.extra ~locs @@
      Data_reference_subscripts { qn = ~&qn;
                                  amount = List.length subscripts }
  | ranges, subscripts ->
      let expected = List.length ranges and given = List.length subscripts in
      if given < expected then
        Error.missing ~loc:~@qn @@
        Data_reference_subscripts { qn = ~&qn; amount = expected - given }
      else if given > expected then
        let extra_subscripts = EzList.drop expected subscripts in
        let locs = NEL.of_rev_list @@ List.rev_map (~@) extra_subscripts in
        Error.extra ~locs @@
        Data_reference_subscripts { qn = ~&qn; amount = given - expected }
      else
        resolve_indirect_access_subscripts ~loc env ranges subscripts f

(* Assumes [ranges] and [subscripts] have the same length. *)
and resolve_indirect_access_subscripts ~loc env ranges subscripts base_field =
  let rev_ranges = List.rev ranges
  and rev_subscripts = List.rev subscripts in
  let* field =
    List.fold_left2 begin fun acc range (subscript: subscript with_loc) ->
      let* inner_field = acc in
      match range with
      | Fixed_range { max; stride } ->
          let+ index = resolve_subscript env subscript in
          Table_field { cell_first_field = inner_field;
                        cell_index_field = index;
                        cell_stride = stride;
                        cell_index_max = max }
      | _ ->                                                           (* TODO *)
          Ok inner_field
    end (Ok (Fixed_field base_field.fixed_field)) rev_ranges rev_subscripts
  in
  Ok { field_ref = Field_in_memory { field;
                                     field_info = base_field.fixed_field_info };
       field_ref_loc = loc }

and resolve_subscript env s =
  match ~&s with
  | SubSExpr e ->
      resolve_expr env e
  | _ ->
      error @@ Unsupported { stuff = Subscript s; loc = ~@s }

and resolve_expr env e =
  match ~&e with
  | Atom s ->
      resolve_scalar env (s &@<- e)
  | _ ->
      error @@ Unsupported { stuff = Expression e; loc = ~@e }

and resolve_qualident env (qi: qualident with_loc) =
  resolve_data_reference env ~&qi.ident_data_ref.resolved_name
    ~subscripts:~&qi.ident_subscripts ~loc:~@qi

and resolve_refmod env (r: Cobol_procedure.Types.refmod) =
  let* refmod_left = resolve_expr env r.refmod_left
  and* refmod_length =
    match r.refmod_length with
    | Some l -> Result.map Option.some @@ resolve_expr env l
    | None -> Ok None
  in
  Ok { refmod_left; refmod_length }

and resolve_base_ident env (i: base_ident with_loc) =
  match ~&i with
  | QualIdent qi ->
      resolve_qualident env (qi &@<- i)
  | Address _
  | Counter _
  | InlineCall _
  | InlineInvoke _
  | ObjectView _
  | ObjectRef _ ->
      error @@ Unsupported { stuff = Base_ident ~&i; loc = ~@i }

and resolve_ident env (i: ident with_loc) =
  match ~&i with
  | { ident_base; ident_refmod = None } ->
      resolve_base_ident env (ident_base &@<- i)
  | { ident_refmod = Some _; _ } ->
      error @@ Unexpected { stuff = Reference_modification; loc = ~@i }

and resolve_scalar env (s: scalar with_loc) =
  match ~&s with
  | ScalarIdent i ->
      resolve_ident env (i &@<- s)
  | ScalarLiteral Ok lit ->
      Literal.create ~builder:env.builder (lit &@<- s)
  | ScalarLiteral Error ()                 (* invalid literal, already reported *)
  | LengthOf _ ->
      error @@ Unsupported { stuff = Scalar ~&s; loc = ~@s }

let resolve_ident_or_literal env (t: ident_or_literal with_loc) =
  match ~&t with
  | Ident i ->
      resolve_ident env (i &@<- t)
  | Literal Ok lit ->
      Literal.create ~builder:env.builder (lit &@<- t)
  | Literal Error () ->                  (* invalid literal, already reported *)
      error @@ Unsupported { stuff = Scalar (ScalarLiteral (Error ()));
                             loc = ~@t }

let resolve_field_reference = resolve_ident_or_literal               (* alias *)

let resolve_named_field_reference = resolve_data_reference           (* alias *)

let resolve_data_reference env (t: ident_or_literal with_loc) =
  match ~&t with
  | Ident { ident_base; ident_refmod = Some refmod } ->
      let+ { field_ref; field_ref_loc } =
        resolve_base_ident env (ident_base &@<- t)
      and+ refmod = resolve_refmod env refmod in
      { data_field = field_ref;
        data_ref_loc = field_ref_loc;
        data_refmod = Some refmod }
  | _ ->
      let+ { field_ref; field_ref_loc } = resolve_ident_or_literal env t in
      { data_field = field_ref;
        data_ref_loc = field_ref_loc;
        data_refmod = None }

let resolve_scalar_data_reference env (s: scalar with_loc) =
  match ~&s with
  | ScalarIdent i ->
      resolve_data_reference env (Ident i &@<- s)
  | ScalarLiteral lit ->
      resolve_data_reference env (Literal lit &@<- s)
  | LengthOf _ ->
      error @@ Unsupported { stuff = Scalar ~&s; loc = ~@s }

let rec resolve_arithmetic_expression env (e: expr with_loc) =
  let unsupported = Unsupported { stuff = Expression e; loc = ~@e } in
  match ~&e with
  | Atom s ->
      let+ f = resolve_scalar env (s &@<- e) in
      Arith_operand f
  | Unop (UPlus, e) ->
      resolve_arithmetic_expression env e
  | Unop (UMinus, e) ->
      let+ e = resolve_arithmetic_expression env e in
      Arith_negation e
  | Unop (UNot, _) ->
      error unsupported
  | Binop (left, op, right) ->
      let* operator = match op with
        | BPlus -> Ok Plus
        | BMinus -> Ok Minus
        | BMul -> Ok Times
        | BDiv -> Ok Divide
        | BPow -> Ok Power
        | BAnd | BOr | BXor -> error unsupported
      in
      let+ left = resolve_arithmetic_expression env left
      and+ right = resolve_arithmetic_expression env right in
      Arith_binop { left; operator; right; loc = ~@e }

(** Locations of the [/] operators in the given expressions, in evaluation
    order. *)
let division_locs exprs =
  let rec aux locs = function
    | Arith_operand _ ->
        locs
    | Arith_negation e ->
        aux locs e
    | Arith_binop { left; operator; right; loc } ->
        let locs = aux (aux locs left) right in
        match operator with
        | Divide -> loc :: locs
        | Plus | Minus | Times | Power -> locs
  in
  List.rev @@ List.fold_left aux [] exprs

(** Locations of the [/] operators in the given condition, in evaluation
    order. *)
let condition_division_locs: _ condition -> _ = function
  | Cond_numeric_compare { left; right; _ } ->
      division_locs [left; right]
  | Cond_compare _ | Cond_class _ | Cond_exception_raised _ ->
      []

let compare left relation right =
  Test (Cond_compare { left; relation; right })

(** Arithmetic expressions are compared numerically. *)
let comparison left right relation =
  match left, right with
  | Arith_operand left, Arith_operand right ->
      compare left relation right
  | _ ->
      Test (Cond_numeric_compare { left; relation; right })

let relation compare (relop: Cobol_ptree.relop) =
  match relop with
  | Eq -> compare Equal
  | Lt -> compare Less
  | Gt -> compare Greater
  | Ne -> Negation (compare Equal)
  | Ge -> Negation (compare Less)
  | Le -> Negation (compare Greater)

let resolve_literal ~builder (lit: Cobol_ptree.literal with_loc) =
  let* lit =
    Result.map_error (NEL.map ~f:(fun e -> Data_error e)) @@
    Cobol_data.Literal.value lit
  in
  Literal.create ~builder lit

let disjunction ~f l =
  let+ rev_l =
    List.fold_left (fun acc x -> let+ y = f x and+ acc in y :: acc) (Ok []) l
  in
  match rev_l with
  | [] -> None
  | c :: cs -> Some (List.fold_left (fun c' c -> Disjunction (c, c')) c cs)

let resolve_condition_name env ~unsupported ~loc ~subscripts
    (field: Cobol_data.Types.field_definition with_loc)
    (def: Cobol_data.Types.condition_name with_loc) =
  let* qn =
    Option.to_result ~none:(NEL.one unsupported) ~&field.field_qualname
  in
  let* var = resolve_named_field_reference env qn ~subscripts ~loc in
  let value (v: Cobol_ptree.condition_name_value) =
    let* low = resolve_literal ~builder:env.builder v.condition_name_value in
    match v.condition_name_through with
    | None ->
        Ok (compare var Equal low)
    | Some high ->
        let+ high = resolve_literal ~builder:env.builder high in
        Conjunction (Negation (compare var Less low),
                     Negation (compare var Greater high))
  in
  let* c =
    disjunction ~f:value ~&def.condition_name_item.condition_name_values
  in
  Option.to_result ~none:(NEL.one unsupported) c

let rec resolve_condition env
    (c: Cobol_procedure.Types.condition or_error with_loc) =
  let unsupported = Unsupported { stuff = Condition c; loc = ~@c } in
  match ~&c with
  | Ok Relation (left, relop, right) ->
      let+ left = resolve_arithmetic_expression env left
      and+ right = resolve_arithmetic_expression env right in
      relation (comparison left right) relop
  | Ok SignCond (subject, sign) ->
      let+ subject = resolve_arithmetic_expression env subject
      and+ zero =
        Literal.create ~builder:env.builder
          (Cobol_data.Types.Integer_value Z.zero &@<- c)
      in
      comparison subject (Arith_operand zero) @@
      begin match sign with
        | SgnPositive -> Greater
        | SgnNegative -> Less
        | SgnZero -> Equal
      end
  | Ok ClassCond (subject, class_) ->
      let* class_test = match class_ with
        | ClassNumeric -> Ok Is_numeric
        | Alphabetic -> Ok Is_alphabetic
        | AlphabeticLower -> Ok Is_alphabetic_lower
        | AlphabeticUpper -> Ok Is_alphabetic_upper
        | _ -> error unsupported
      in
      let+ subject = resolve_expr env subject in
      Test (Cond_class { subject; class_test })
  | Ok Expr { payload = Atom ScalarIdent { ident_base = QualIdent qi;
                                           ident_refmod = None }; _ } ->
      begin match qi.ident_data_ref.resolved with
        | Ok Cobol_data.Types.Data_condition { field; def; _ } ->
            resolve_condition_name env ~unsupported ~loc:~@c
              ~subscripts:qi.ident_subscripts field def
        | _ ->
            error unsupported
      end
  | Ok Not c ->
      let+ c = resolve_condition env c in
      Negation c
  | Ok Combined (a, LAnd, b) ->
      let+ a = resolve_condition env a and+ b = resolve_condition env b in
      Conjunction (a, b)
  | Ok Combined (a, LOr, b) ->
      let+ a = resolve_condition env a and+ b = resolve_condition env b in
      Disjunction (a, b)
  | Ok (Expr _ | Omitted _)
  | Error () ->
      error unsupported

let resolve_selection_object env
    (subject: selection_subject or_error with_loc)
    (obj: selection_object or_error with_loc) =
  let negate negated c = if negated then Negation c else c in
  let resolve_condition c loc = resolve_condition env (Ok c &@ loc) in
  match ~&subject, ~&obj with
  | _, Ok SelAny ->
      Ok (Constant true)
  | Ok SubjectValue subject, Ok SelValue { negated; value } ->
      let+ subject = resolve_arithmetic_expression env subject
      and+ value = resolve_arithmetic_expression env value in
      negate negated @@ comparison subject value Equal
  | Ok SubjectValue subject,
    Ok SelRange { sel_range_negated; sel_range_start; sel_range_stop;
                  sel_range_alphabet = None } ->
      let+ subject = resolve_arithmetic_expression env subject
      and+ low = resolve_arithmetic_expression env sel_range_start
      and+ high = resolve_arithmetic_expression env sel_range_stop in
      negate sel_range_negated @@
      Conjunction (Negation (comparison subject low Less),
                   Negation (comparison subject high Greater))
  | Ok SubjectValue _, Ok SelCond c ->
      resolve_condition c ~@obj
  | Ok SubjectConst b, Ok SelCond c ->
      let+ c = resolve_condition c ~@obj in
      negate (not b) c
  | Ok SubjectCond s, Ok SelCond c ->
      let+ s = resolve_condition s ~@subject
      and+ c = resolve_condition c ~@obj in
      Equivalence (s, c)
  | Ok SubjectConst b, Ok SelConst b' ->
      Ok (Constant (b = b'))
  | Ok SubjectCond s, Ok SelConst b ->
      let+ s = resolve_condition s ~@subject in
      negate (not b) s
  | _ ->
      error @@ Unsupported { stuff = Selection; loc = ~@obj }

(** Note: mismatching numbers of subjects and objects are reported by the
    typechecker. *)
let resolve_selection env subjects selection =
  let rec conjunction subjects objects =
    match subjects, objects with
    | s :: subjects, o :: objects ->
        let+ c = resolve_selection_object env s o
        and+ cs = conjunction subjects objects in
        Some (Option.fold cs ~none:c ~some:(fun c' -> Conjunction (c, c')))
    | _ ->
        Ok None
  in
  let+ c =
    disjunction selection ~f:begin fun objects ->
      let+ c = conjunction subjects objects in
      Option.value c ~default:(Constant true)
    end
  in
  Option.value c ~default:(Constant false)
