open Ppxlib
open Ast_builder.Default

(* ========================================================================= *)
(* General AST construction helpers                                          *)
(* ========================================================================= *)

let lambda_var ~loc name body = pexp_fun ~loc Nolabel None (pvar ~loc name) body

let make_case ~loc pattern expression =
  case ~lhs:pattern ~guard:None ~rhs:expression

let fail ~loc message =
  Location.raise_errorf ~loc "[@@deriving bliss_pretty]: %s" message

let lid ~loc name = { txt = Longident.Lident name; loc }

let constructor_pattern ~loc name payload =
  Ast_builder.Default.Latest.ppat_construct ~loc (lid ~loc name)
    (Option.map (fun pattern -> ([], pattern)) payload)

let type_core_type ~loc name = ptyp_constr ~loc (lid ~loc name) []

let rec longident_to_string = function
  | Longident.Lident name -> name
  | Longident.Ldot (prefix, name) -> longident_to_string prefix ^ "." ^ name
  | Longident.Lapply (fn, argument) ->
      longident_to_string fn ^ "(" ^ longident_to_string argument ^ ")"

let path_is path name =
  match path with
  | Longident.Lident actual -> actual = name
  | Longident.Ldot (Longident.Lident "Stdlib", actual) -> actual = name
  | _ -> false

(* Convert a type path into its generated printer path.
   Examples:
     node       -> doc_node
     Ast.node   -> Ast.doc_node
     A.B.node   -> A.B.doc_node
*)
let rec printer_path = function
  | Longident.Lident name -> Longident.Lident ("doc_" ^ name)
  | Longident.Ldot (prefix, name) -> Longident.Ldot (prefix, "doc_" ^ name)
  | Longident.Lapply (fn, argument) -> Longident.Lapply (fn, argument)

(* ========================================================================= *)
(* Doc builders for each type                                                *)
(* ========================================================================= *)

let atom ~loc text = [%expr Bliss_pretty_runtime.Atom [%e estring ~loc text]]

let make_atom_printer ~loc to_string =
  [%expr fun value -> Bliss_pretty_runtime.Atom ([%e to_string] value)]

(* Each printer is an expression of type [t -> Bliss_pretty_runtime.doc]. *)
let rec printer_for_core_type typ =
  let loc = typ.ptyp_loc in

  match typ.ptyp_desc with
  (* Built-in scalar types. *)
  | Ptyp_constr (path, []) when path_is path.txt "string" ->
      make_atom_printer ~loc [%expr Stdlib.Printf.sprintf "%S"]
  | Ptyp_constr (path, []) when path_is path.txt "char" ->
      make_atom_printer ~loc [%expr Stdlib.Printf.sprintf "%C"]
  | Ptyp_constr (path, []) when path_is path.txt "int" ->
      make_atom_printer ~loc [%expr Stdlib.string_of_int]
  | Ptyp_constr (path, []) when path_is path.txt "float" ->
      make_atom_printer ~loc [%expr Stdlib.string_of_float]
  | Ptyp_constr (path, []) when path_is path.txt "bool" ->
      make_atom_printer ~loc [%expr Stdlib.string_of_bool]
  | Ptyp_constr (path, []) when path_is path.txt "unit" ->
      [%expr fun _ -> [%e atom ~loc "()"]]
  (* Lists. *)
  | Ptyp_constr (path, [ element_type ]) when path_is path.txt "list" ->
      [%expr
        fun items ->
          Bliss_pretty_runtime.List
            (Stdlib.List.map [%e printer_for_core_type element_type] items)]
  (* Options. *)
  | Ptyp_constr (path, [ element_type ]) when path_is path.txt "option" ->
      [%expr
        function
        | None -> [%e atom ~loc "None"]
        | Some value ->
            Bliss_pretty_runtime.Wrap
              ("Some", [%e printer_for_core_type element_type] value)]
  (* Other named types use the generated doc_<type_name>. *)
  | Ptyp_constr (path, []) ->
      evar ~loc (longident_to_string (printer_path path.txt))
  | Ptyp_constr (path, _) ->
      fail ~loc
        ("parameterised type references are not supported yet: "
        ^ longident_to_string path.txt)
  (* Tuples. *)
  | Ptyp_tuple element_types -> make_tuple_printer ~loc element_types
  (* Type aliases. *)
  | Ptyp_alias (inner_type, _) -> printer_for_core_type inner_type
  | _ ->
      fail ~loc
        "unsupported field type. Supported types are string, int, float, bool, \
         char, unit, lists, options, tuples and named types with generated \
         printers."

and make_tuple_printer ~loc element_types =
  let variables =
    List.mapi
      (fun index _ -> "__bliss_tuple_" ^ string_of_int index)
      element_types
  in

  let docs =
    List.map2
      (fun typ variable ->
        pexp_apply ~loc
          (printer_for_core_type typ)
          [ (Nolabel, evar ~loc variable) ])
      element_types variables
  in

  pexp_fun ~loc Nolabel None
    (ppat_tuple ~loc (List.map (pvar ~loc) variables))
    [%expr Bliss_pretty_runtime.Args ("", [%e elist ~loc docs])]

(* ========================================================================= *)
(* Record printer generation                                                 *)
(* ========================================================================= *)

let make_record_variables fields =
  List.mapi
    (fun index field -> (field, "__bliss_field_" ^ string_of_int index))
    fields

let make_record_pattern ~loc variables =
  let pattern_fields =
    List.map
      (fun (field, variable) ->
        ( { txt = Longident.Lident field.pld_name.txt; loc = field.pld_name.loc },
          pvar ~loc variable ))
      variables
  in

  ppat_record ~loc pattern_fields Closed

let apply_printer ~loc typ variable =
  pexp_apply ~loc (printer_for_core_type typ) [ (Nolabel, evar ~loc variable) ]

let make_record_body ~loc ~prefix variables =
  let fields =
    List.map
      (fun (field, variable) ->
        pexp_tuple ~loc
          [
            estring ~loc field.pld_name.txt;
            apply_printer ~loc field.pld_type variable;
          ])
      variables
  in

  [%expr
    Bliss_pretty_runtime.Record
      ([%e estring ~loc prefix], [%e elist ~loc fields])]

(* ========================================================================= *)
(* Variant constructor generation                                            *)
(* ========================================================================= *)

let make_constructor_case constructor =
  let loc = constructor.pcd_loc in
  let name = constructor.pcd_name.txt in

  (* GADT constructors need additional handling. *)
  (match constructor.pcd_res with
  | Some _ -> fail ~loc ("GADT constructor " ^ name ^ " is not supported yet")
  | None -> ());

  match constructor.pcd_args with
  (* Constructor with an inline record payload:
       Program { body : node list }
  *)
  | Pcstr_record fields ->
      let variables = make_record_variables fields in

      let record_pattern = make_record_pattern ~loc variables in

      let pattern = constructor_pattern ~loc name (Some record_pattern) in

      let body = make_record_body ~loc ~prefix:name variables in

      make_case ~loc pattern body
  (* Nullary constructor:
       Unit
  *)
  | Pcstr_tuple [] ->
      let pattern = constructor_pattern ~loc name None in

      let body = atom ~loc name in

      make_case ~loc pattern body
  (* Constructor with one or more tuple payloads:
       String of string
       Pair of int * string
  *)
  | Pcstr_tuple argument_types ->
      let variables =
        List.mapi
          (fun index _ -> "__bliss_arg_" ^ string_of_int index)
          argument_types
      in

      let payload_pattern =
        match variables with
        | [ variable ] -> pvar ~loc variable
        | _ -> ppat_tuple ~loc (List.map (pvar ~loc) variables)
      in

      let pattern = constructor_pattern ~loc name (Some payload_pattern) in

      let docs = List.map2 (apply_printer ~loc) argument_types variables in

      (* A single argument hugs the parentheses: List([ ... ]) *)
      let body =
        match docs with
        | [ doc ] ->
            [%expr Bliss_pretty_runtime.Wrap ([%e estring ~loc name], [%e doc])]
        | _ ->
            [%expr
              Bliss_pretty_runtime.Args
                ([%e estring ~loc name], [%e elist ~loc docs])]
      in

      make_case ~loc pattern body

(* ========================================================================= *)
(* Type declaration generation                                               *)
(* ========================================================================= *)

let validate_type_declaration declaration =
  let loc = declaration.ptype_loc in
  let name = declaration.ptype_name.txt in

  if declaration.ptype_params <> [] then
    fail ~loc ("parameterised type " ^ name ^ " is not supported yet");

  if declaration.ptype_cstrs <> [] then
    fail ~loc ("type constraints on " ^ name ^ " are not supported yet")

let make_type_body declaration =
  let loc = declaration.ptype_loc in

  validate_type_declaration declaration;

  match declaration.ptype_kind with
  (* Variant type. *)
  | Ptype_variant constructors ->
      let cases = List.map make_constructor_case constructors in

      pexp_match ~loc (evar ~loc "__bliss_value") cases
  (* Record type. *)
  | Ptype_record fields ->
      let variables = make_record_variables fields in

      let pattern = make_record_pattern ~loc variables in

      let body = make_record_body ~loc ~prefix:"" variables in

      pexp_match ~loc
        (evar ~loc "__bliss_value")
        [ make_case ~loc pattern body ]
  (* Type alias. *)
  | Ptype_abstract -> (
      match declaration.ptype_manifest with
      | Some manifest ->
          pexp_apply ~loc
            (printer_for_core_type manifest)
            [ (Nolabel, evar ~loc "__bliss_value") ]
      | None ->
          fail ~loc
            ("abstract type " ^ declaration.ptype_name.txt
           ^ " has no manifest type"))
  (* Extensible variant types are not supported. *)
  | Ptype_open ->
      fail ~loc
        ("open type " ^ declaration.ptype_name.txt ^ " is not supported yet")

(* ========================================================================= *)
(* doc_<type>, pp_<type> and show_<type> generation                          *)
(* ========================================================================= *)

let make_doc_binding declaration =
  let loc = declaration.ptype_loc in
  let type_name = declaration.ptype_name.txt in

  let value_pattern =
    ppat_constraint ~loc
      (pvar ~loc "__bliss_value")
      (type_core_type ~loc type_name)
  in

  value_binding ~loc
    ~pat:(pvar ~loc ("doc_" ^ type_name))
    ~expr:
      (pexp_fun ~loc Nolabel None value_pattern (make_type_body declaration))

let make_pp_binding declaration =
  let loc = declaration.ptype_loc in
  let type_name = declaration.ptype_name.txt in
  let doc = evar ~loc ("doc_" ^ type_name) in

  value_binding ~loc
    ~pat:(pvar ~loc ("pp_" ^ type_name))
    ~expr:
      (lambda_var ~loc "fmt"
         (lambda_var ~loc "value"
            [%expr Bliss_pretty_runtime.pp fmt ([%e doc] value)]))

let make_show_binding declaration =
  let loc = declaration.ptype_loc in
  let type_name = declaration.ptype_name.txt in
  let doc = evar ~loc ("doc_" ^ type_name) in

  value_binding ~loc
    ~pat:(pvar ~loc ("show_" ^ type_name))
    ~expr:
      (lambda_var ~loc "value"
         [%expr Bliss_pretty_runtime.show ([%e doc] value)])

(* ========================================================================= *)
(* Signature generation                                                      *)
(* ========================================================================= *)

let make_signature_value ~loc name typ =
  let description =
    value_description ~loc ~name:{ txt = name; loc } ~type_:typ ~prim:[]
  in

  psig_value ~loc description

let make_pp_signature declaration =
  let loc = declaration.ptype_loc in
  let type_name = declaration.ptype_name.txt in

  validate_type_declaration declaration;

  let formatter_type = [%type: Stdlib.Format.formatter] in

  let value_type = type_core_type ~loc type_name in

  let unit_type = type_core_type ~loc "unit" in

  let string_type = type_core_type ~loc "string" in

  let pp_type =
    ptyp_arrow ~loc Nolabel formatter_type
      (ptyp_arrow ~loc Nolabel value_type unit_type)
  in

  let show_type = ptyp_arrow ~loc Nolabel value_type string_type in

  let doc_type =
    ptyp_arrow ~loc Nolabel value_type [%type: Bliss_pretty_runtime.doc]
  in

  [
    make_signature_value ~loc ("doc_" ^ type_name) doc_type;
    make_signature_value ~loc ("pp_" ^ type_name) pp_type;
    make_signature_value ~loc ("show_" ^ type_name) show_type;
  ]

(* ========================================================================= *)
(* PPXlib generators                                                         *)
(* ========================================================================= *)

let generate_impl ~ctxt (_rec_flag, declarations) =
  match declarations with
  | [] -> []
  | _ ->
      let loc = Expansion_context.Deriver.derived_item_loc ctxt in

      [
        (* All doc_* builders are mutually recursive. *)
        pstr_value ~loc Recursive (List.map make_doc_binding declarations);
        pstr_value ~loc Nonrecursive (List.map make_pp_binding declarations);
        pstr_value ~loc Nonrecursive (List.map make_show_binding declarations);
      ]

let generate_intf ~ctxt:_ (_rec_flag, declarations) =
  List.concat (List.map make_pp_signature declarations)

(* ========================================================================= *)
(* Register deriver                                                          *)
(* ========================================================================= *)

let impl_generator = Deriving.Generator.V2.make_noarg generate_impl
let intf_generator = Deriving.Generator.V2.make_noarg generate_intf

let () =
  ignore
    (Deriving.add "bliss_pretty" ~str_type_decl:impl_generator
       ~sig_type_decl:intf_generator)
