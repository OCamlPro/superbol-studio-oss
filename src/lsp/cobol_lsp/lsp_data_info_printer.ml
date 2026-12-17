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

open Cobol_data.Types
open Cobol_preproc.Env.TYPES
open Cobol_common.Srcloc.TYPES
open Cobol_common.Srcloc.INFIX

let size_in_bits size =
  try Some (Cobol_data.Memory.as_bits size)
  with Cobol_data.Memory.NOT_SCALAR _ -> None

(* Number and unit: bytes when [bits] is a whole number of bytes. *)
let bit_n_unit bits =
  if Int.rem bits 8 = 0 then bits / 8, "byte" else bits, "bit"

let pp_unit ppf (n, unit) =
  Fmt.pf ppf "%s%s" unit (if n <> 1 then "s" else "")

let pp_bits ppf bits =
  let n, unit = bit_n_unit bits in
  Fmt.pf ppf "%u %a" n pp_unit (n, unit)

let pp_readable_size ppf size =
  match size_in_bits size with
  | Some bits -> pp_bits ppf bits
  | None -> Fmt.pf ppf "*variable size*"

(* Size of a table: occurrences × size of one occurrence (= total). We drop
   the product when one of its factors is 1. *)
let pp_table_size ppf (span, occurrence_size, total_size) =
  let pp_count prefix n bits =
    let m, unit = bit_n_unit bits in
    let p = n * m in
    if n = 1 || m = 1 then
      Fmt.pf ppf "%s%u %a" prefix p pp_unit (p, unit)
    else
      Fmt.pf ppf "%s%u×%u (=%u) %a" prefix n m p pp_unit (p, unit)
  in
  match span, size_in_bits occurrence_size with
  | Fixed_span { occurs_times; _ }, Some bits ->
      pp_count "" ~&occurs_times bits
  | Depending_span { occurs_depending_max; _ }, Some bits ->
      pp_count "up to " ~&occurs_depending_max bits
  | _ ->
      pp_readable_size ppf total_size

(* Show the record name only for items that are inside a record. On a record
   itself it would just repeat the item name. *)
let enclosing_record ~record_name
  : Cobol_ptree.qualname option -> string option = function
  | Some (Cobol_ptree.Qual _) -> record_name
  | Some (Name _) -> None
  | None -> record_name                        (* FILLER: show the record name *)

(* Positions start at 1, as in reference modification: [X(4:1)] is the byte at
   position 4. We give no position for an item that is not in a record. *)
let pp_position_in record ppf offset =
  match record with
  | None -> ()
  | Some record ->
      match size_in_bits offset with
      | Some bits when Int.rem bits 8 = 0 ->
          Fmt.pf ppf "at position %u in `%s`" (bits / 8 + 1) record
      | Some bits ->
          Fmt.pf ppf "at bit position %u in `%s`" (bits + 1) record
      | None ->
          Fmt.pf ppf "at a variable position in `%s`" record

let pp_int' = Cobol_ptree.pp_with_loc Fmt.int

let pp_cobol_block: _ Fmt.t -> _ Fmt.t = fun pp ->
  Fmt.(any "@,@[<v>```cobol@,@[" ++ pp ++ any "@]@,```@]")

(* usage *)

let max_value digits scale =
  let s = "123456789123456789123456789123456789" in
  let whole = (digits - scale) in
  let scale = if scale < 0 then 0 else scale in
  let whole_part = Str.string_before s whole in
  let decimal_part = Str.string_before (Str.string_after s whole) scale in
  float_of_string (whole_part ^ "." ^ decimal_part)

let nbsp_repl = Str.global_replace (Str.regexp " ") " " (* <- utf8 nbsp *)

let pp_example_of ppf (picture: Cobol_data.Picture.t) =
  try
    match picture.category with
    | FixedNum { digits; scale; _ } ->
      let max = max_value digits scale in
      let max_str =
        if Float.is_integer max
        then string_of_int (int_of_float max)
        else string_of_float max in
      Fmt.pf ppf "@,*e.g,* [`%s`] (0), [`%s`] (%s)"
        (Lsp_picture_interp.example_of ~picture 0. |> nbsp_repl)
        (Lsp_picture_interp.example_of ~picture max |> nbsp_repl)
        max_str
    | _ -> ()

  with Invalid_argument _ -> ()

(* How to print COBOL code. *)
type code = { code: 'a. 'a Fmt.t -> 'a Fmt.t }

(* [pp_usage_with ~code ~examples] prints usages with [code] for COBOL code, and
   examples of values if [examples] holds. *)
let pp_usage_with ~code:{ code } ~examples : usage Pretty.printer =
  let pp_usage_with_picture ppf name (picture: Cobol_data.Picture.t) =
    code Fmt.(any "PIC " ++ Cobol_data.Picture.pp_picture_symbols ++ sp ++
              any "USAGE " ++ any name) ppf picture.pic;
    if examples then pp_example_of ppf picture
  and pp_width_tag ppf tag =
    Fmt.int ppf @@
    match tag with `W16 -> 16 | `W32 -> 32 | `W34 -> 34 | `W64 -> 64 | `W128 -> 128
  in
  let pp_usage_with_optional_picture ppf name signed picture =
    match picture with
    | Some picture ->
        pp_usage_with_picture ppf name picture
    | None ->
        code
          Fmt.(any "USAGE " ++ any name ++
               any (if signed then " SIGNED" else " UNSIGNED")) ppf ()
  in
  fun ppf -> function
    | Alphanumeric { picture; _ }
    | Display_numeric { picture; _ } ->
        pp_usage_with_picture ppf "DISPLAY" picture
    | Binary { picture; byte_size = Byte_size; signed;
               truncation = Truncate_to_native_size; _ } ->
        pp_usage_with_optional_picture ppf "BINARY-CHAR" signed picture
    | Binary { picture; byte_size = Short_size; signed;
               truncation = Truncate_to_native_size; _ } ->
        pp_usage_with_optional_picture ppf "BINARY-SHORT" signed picture
    | Binary { picture; byte_size = Long_size; signed;
               truncation = Truncate_to_native_size; _ } ->
        pp_usage_with_optional_picture ppf "BINARY-LONG" signed picture
    | Binary { picture; byte_size = Double_size; signed;
               truncation = Truncate_to_native_size; _ } ->
        pp_usage_with_optional_picture ppf "BINARY-DOUBLE" signed picture
    | Binary { picture; byte_size = C_long_size; signed;
               truncation = Truncate_to_native_size; _ } ->
        pp_usage_with_optional_picture ppf "BINARY-C-LONG" signed picture
    | Binary { picture; signed; _ } ->
        pp_usage_with_optional_picture ppf "BINARY" signed picture
    | Bit picture ->
        pp_usage_with_picture ppf "BIT" picture
    | Float_binary { width; endian = _ } ->
        Pretty.record [
          Fmt.(styled `Yellow @@ any "float-binary");
          Fmt.field "width" (fun () -> width) pp_width_tag;
        ] ppf ()
    | Float_decimal { width; endian = _; encoding = _ } ->
        Pretty.record [
          Fmt.(styled `Yellow @@ any "float-decimal");
          Fmt.field "width" (fun () -> width) pp_width_tag;
        ] ppf ()
    | Float_extended ->
        Pretty.print ppf "float-extended (long double)"
    | Float_long ->
        Pretty.print ppf "float-long (double)"
    | Float_short ->
        Pretty.print ppf "float-short (float)"
    | Function_pointer _ ->
        Pretty.print ppf "Function pointer"
    | Procedure_pointer ->
        Pretty.print ppf "Procedure pointer"
    | Index ->
        Pretty.print ppf "Index"
    | National picture ->
        pp_usage_with_picture ppf "NATIONAL" picture
    | Object_reference _ ->
        Pretty.print ppf "Object reference"
    | Packed_decimal { picture; with_sign_nibble } ->
        pp_usage_with_picture ppf
          (if with_sign_nibble then "PACKED-DECIMAL" else "PACKED-DECIMAL-NO-SIGN")
          picture
    | Pointer _ ->
        Pretty.print ppf "Pointer"
    | Program_pointer _ ->
        Pretty.print ppf "Program pointer"

let pp_usage = pp_usage_with ~code:{ code = pp_cobol_block } ~examples:true

(* table range/span *)

let pp_fixed_span: fixed_span Pretty.printer = fun ppf x ->
  Fmt.pf ppf "OCCURS %a TIMES" pp_int' x.occurs_times

and pp_depending_span: depending_span Pretty.printer = fun ppf x ->
  Fmt.pf ppf "OCCURS %a TO %a TIMES DEPENDING ON %a"
    pp_int' x.occurs_depending_min pp_int' x.occurs_depending_max
    Cobol_ptree.pp_qualname' x.occurs_depending

and pp_dynamic_span: dynamic_span Pretty.printer =
  Fmt.any "OCCURS DYNAMIC"

let pp_span: span Pretty.printer = fun ppf -> function
  | Fixed_span d -> pp_fixed_span ppf d
  | Depending_span d -> pp_depending_span ppf d
  | Dynamic_span d -> pp_dynamic_span ppf d

let pp_struct: item_definitions Pretty.printer = fun ppf subfields ->
  let n = List.length (NEL.to_list subfields) in
  Fmt.pf ppf "@,Group of %d subfield%s" n (if n > 1 then "s" else "")

(* items *)

let rec pp_item_definition: item_definition Pretty.printer = fun ppf -> function
  | Field def -> pp_field_definition ppf def
  | Table def -> pp_table_definition ppf def

and pp_item_definition': item_definition with_loc Pretty.printer = fun ppf ->
  Cobol_ptree.pp_with_loc pp_item_definition ppf

and pp_item_definitions: item_definitions Pretty.printer = fun ppf defs ->
  NEL.pp ~fopen:"" ~fsep:"" ~fclose:"" pp_item_definition' ppf defs

and pp_item_redefinitions: item_redefinitions Pretty.printer = fun ppf ->
  Fmt.(list ~sep:nop) pp_item_definition' ppf


(* fields *)

and pp_field_layout: field_layout Pretty.printer = fun ppf x ->
  match x with
  | Elementary_field { usage; init_value = _ } ->
      pp_usage ppf usage
  | Struct_field { subfields } ->
      pp_struct ppf subfields

and pp_field_definition: field_definition Pretty.printer = fun ppf x ->
  let definition_has_issues = x.field_has_definition_issues in
  let pp_qualname_opt_in_block' =
    pp_cobol_block Fmt.(option ~none:(any "FILLER") Cobol_ptree.pp_qualname')
  in
  let pp_redefines ppf x =
    Fmt.(option @@ any "@,- @[Redefines:@;`" ++ Cobol_ptree.pp_qualname' ++ any "`@]")
      ppf x.field_redefines
  in
  match x.field_layout with
  | Elementary_field _ when definition_has_issues ->
      Fmt.(const pp_qualname_opt_in_block' x.field_qualname ++
           any "@,*(layout omitted due to issues in item definition)*" ++
           pp_redefines)
        ppf x
  | _ ->
      Fmt.(any "@," ++
           const pp_qualname_opt_in_block' x.field_qualname ++
           any "@," ++
           const pp_field_layout x.field_layout ++
           pp_redefines)
        ppf x

and pp_field_definition': field_definition with_loc Pretty.printer = fun ppf ->
  Cobol_ptree.pp_with_loc pp_field_definition ppf

(* fields *)

and pp_table_definition: table_definition Pretty.printer = fun ppf x ->
  Fmt.(any "@,Table@," ++
       pp_cobol_block (const pp_span x.table_range.range_span ++
                       any "@;INDEXED BY " ++
                       const (list ~sep:comma Cobol_ptree.pp_qualname')
                         x.table_range.range_indexes) ++
       any "@,Fields:@;" ++
       const pp_field_definition' x.table_field)
    ppf x

and pp_table_definition': table_definition with_loc Pretty.printer = fun ppf ->
  Cobol_ptree.pp_with_loc pp_table_definition ppf


(* condition-names *)

and pp_condition_name: condition_name Pretty.printer = fun ppf x ->
  pp_cobol_block Fmt.(const Cobol_ptree.pp_condition_name_item x.condition_name_item) ppf x

and pp_condition_name': condition_name with_loc Pretty.printer = fun ppf ->
  Cobol_ptree.pp_with_loc pp_condition_name ppf

(* and pp_condition_names: condition_names Pretty.printer = fun ppf -> *)
(*   Fmt.(list ~sep:nop) pp_condition_name' ppf *)

let pp_renamed_item_layout: renamed_item_layout Pretty.printer = fun ppf x ->
  match x with
  | Renamed_elementary { usage } ->
      Fmt.const pp_usage usage ppf x
  | Renamed_struct { subfields } ->
      Fmt.const pp_struct subfields ppf x

let pp_record_renaming: record_renaming Pretty.printer = fun ppf r ->
  let open Fmt in begin
    pp_cobol_block begin
      const Cobol_ptree.pp_qualname' r.renaming_name ++ any "@\n" ++
      if r.renaming_has_definition_issues then nop else
        any "RENAMES " ++
        const Cobol_ptree.pp_qualname' r.renaming_from ++
        const (option (any "@\nTHRU " ++ Cobol_ptree.pp_qualname'))
          r.renaming_thru
    end ++ any "@\n@\n" ++
    if r.renaming_has_definition_issues then nop else
      const pp_renamed_item_layout r.renaming_layout
  end ppf r

let pp_record_renaming': record_renaming with_loc Pretty.printer = fun ppf ->
  Cobol_ptree.pp_with_loc pp_record_renaming ppf

(* let pp_record_renamings: record_renamings Pretty.printer = fun ppf -> *)
(*   Fmt.(list ~sep:nop) pp_record_renaming' ppf *)

(* let pp_record: record Pretty.printer = *)
(*   Pretty.record_with_conditional_fields [ *)
(*     T (Fmt.field "record" (fun x -> x.record_name) Fmt.string); *)
(*     T (Fmt.field "storage" (fun x -> x.record_storage) pp_data_storage); *)
(*     T (Pretty.vfield "item" (fun x -> x.record_item) pp_item_definition'); *)
(*     C ((fun x -> x.record_renamings <> []), *)
(*        Pretty.vfield "renamings" (fun x -> x.record_renamings) pp_record_renamings); *)
(*   ] *)

let pp_compilation_var_definition ppf (Preproc_var def | Compilation_var def) =
  Fmt.pf ppf "@,@[Compilation@ variable@ with@ value@ `%a`%t@]"
    Cobol_preproc.Env.pp_value def.src_payload.compvar_value.src_payload
    (fun ppf -> match def.src_payload.compvar_value.src with
       | Source_location _ ->
           ()
       | Process_parameter ->
           Fmt.pf ppf "@ (given@ as@ process@ parameter)"
       | Process_environment ->
           Fmt.pf ppf "@ (defined@ in@ process@ environment)")

let pp_data_definition ppf = function
  | Data_field { def; _ } ->
      pp_field_definition' ppf def
  | Data_renaming { def; _ } ->
      pp_record_renaming' ppf def
  | Data_condition { def; field; _ } ->
      pp_condition_name ppf ~&def;
      pp_field_definition ppf ~&field
  | Table_index { table; _ } ->
      pp_table_definition' ppf table

(* Size and offset of an item. They cannot be read in the source. *)

let named_record { record_name; record_item; _ } =
  match Cobol_data.Item.qualname ~&record_item with
  | None -> None
  | Some _ -> Some record_name

(* REDEFINES. The size of the other item cannot be read in the source. *)

(* Size of the redefinition, then size of the item it redefines. We give them
   only on a mismatch, as the card already shows them when they are equal. *)
let pp_redefinition ppf (name, redef, redefined) =
  let does_not_fit, mismatch =
    match size_in_bits redef, size_in_bits redefined with
    | Some a, Some b -> a > b, a <> b
    | _ -> false, false                    (* one of the sizes is variable *)
  in
  Fmt.pf ppf "@,- Redefined by `%s`" name;                (* TODO: escape '`' *)
  if mismatch then
    Fmt.pf ppf ": %a of %a%s" pp_readable_size redef pp_readable_size redefined
      (if does_not_fit then " ⚠️" else "")

(* The description already names the redefined item, so we do not repeat it.
   Redefinitions are in the same record, so their name is not qualified. A
   redefinition of the same size adds nothing to its own description, but on the
   item it redefines the note is the only sign that a redefinition exists. *)
let pp_redefinition_info ppf def =
  let open Cobol_data.Item in
  match def_item def with
  | None -> ()
  | Some item ->
      let own = size item in
      (* The line above already gives the size of [item], so we only give the
         difference with the redefined item. *)
      Option.iter begin fun redefined ->
        match size_in_bits own, size_in_bits (size redefined) with
        | Some a, Some b when a > b ->
            Fmt.pf ppf "@,- %a larger than the redefined item ⚠️"
              pp_bits (a - b)
        | Some a, Some b when a < b ->
            Fmt.pf ppf "@,- %a smaller than the redefined item"
              pp_bits (b - a)
        | _ -> ()
      end (def_redefined def);
      List.iter begin fun redef ->
        let name = match item_qualname ~&redef with
          | Some qn -> Cobol_unit.Qual.name_of ~&qn
          | None -> "FILLER"
        in
        pp_redefinition ppf (name, size ~&redef, own)
      end (redefinitions item)

let pp_memory_info ppf def =
  let open Cobol_data.Item in
  if not (def_has_issues def) then
    let pp_item_size ppf = function
      | Table_index { table; _ } ->      (* an index spans every occurrence *)
          pp_table_size ppf (~&table.table_range.range_span,
                             ~&(~&table.table_field).field_size,
                             ~&table.table_size)
      | Data_field { def; table_def = Some table; _ } ->
          (* The whole table is what the offsets and the notes below use. *)
          Fmt.pf ppf "%a per occurrence, in table of \
                     " pp_readable_size ~&def.field_size;
          pp_table_size ppf (~&table.table_range.range_span,
                             ~&def.field_size,
                             if Cobol_data.Memory.is_scalar ~&table.table_size
                             then ~&table.table_size
                             else ~&table.table_size_max);
      | def ->
          pp_readable_size ppf (def_size def)
    and record =
      enclosing_record ~record_name:(named_record (def_record def))
        (def_qualname def)
    in
    Fmt.pf ppf "@,- %a %a" pp_item_size def (pp_position_in record) (def_offset def);
    pp_redefinition_info ppf def

(* Plain text descriptions, for language models: what the definition does not
   say, or says in a way that takes reading around it (enclosing section and
   table, resolved PICTURE and USAGE). *)

let pp_usage_plain = pp_usage_with ~code:{ code = Fun.id } ~examples:false

let pp_storage_plain ppf = function
  | Working_storage ->
      Fmt.pf ppf "In WORKING-STORAGE SECTION"
  | Local_storage ->
      Fmt.pf ppf "In LOCAL-STORAGE SECTION"
  | Linkage ->
      Fmt.pf ppf "In LINKAGE SECTION (shared with the caller of the program)"
  | Generic_file { file_name; _ } ->
      Fmt.pf ppf "In a record of file %s" ~&file_name
  | Sort_merge_file { file_name } ->
      Fmt.pf ppf "In a record of sort-merge file %s" ~&file_name

let pp_qualname_plain ppf qn =
  Fmt.pf ppf "`%s`" @@ Pretty.to_string "@[<h>%a@]" Cobol_ptree.pp_qualname qn

let pp_field_plain ppf (field: field_definition) =
  if field.field_has_definition_issues then
    Fmt.pf ppf "@,- Layout unknown, due to issues in the definition"
  else begin
    match field.field_layout with
    | Elementary_field { usage; _ } ->
        Fmt.pf ppf "@,- @[<h>%a@]" pp_usage_plain usage
    | Struct_field { subfields } ->
        let n = List.length (NEL.to_list subfields) in
        Fmt.pf ppf "@,- Group of %d subfield%s" n (if n > 1 then "s" else "")
  end;
  Option.iter (Fmt.pf ppf "@,- Redefines %a" pp_qualname_plain)
    (Option.map (~&) field.field_redefines)

let pp_plain_description ppf def =
  Fmt.pf ppf "@,- %a" pp_storage_plain
    (Cobol_data.Item.def_record def).record_storage;
  begin match def with
    | Data_field { def; table_def; _ } ->
        Option.iter begin fun table ->
          Fmt.pf ppf "@,- @[<h>%a@]" pp_span ~&table.table_range.range_span
        end table_def;
        pp_field_plain ppf ~&def
    | Data_renaming { def; _ } ->
        if not ~&def.renaming_has_definition_issues then begin
          match ~&def.renaming_layout with
          | Renamed_elementary { usage } ->
              Fmt.pf ppf "@,- @[<h>%a@]" pp_usage_plain usage
          | Renamed_struct { subfields } ->
              let n = List.length (NEL.to_list subfields) in
              Fmt.pf ppf "@,- Group of %d subfield%s" n (if n > 1 then "s" else "")
        end
    | Data_condition { field; _ } ->
        Option.iter (Fmt.pf ppf "@,- Condition on %a" pp_qualname_plain)
          (Option.map (~&) ~&field.field_qualname);
        pp_field_plain ppf ~&field
    | Table_index { table; _ } ->
        Option.iter (Fmt.pf ppf "@,- Index of table %a" pp_qualname_plain)
          (Option.map (~&) ~&(~&table.table_field).field_qualname)
  end;
  pp_memory_info ppf def
