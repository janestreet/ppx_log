open! Ppx_helpers.Base_lite
open! Import
open! Ppxlib_with_sexp
open! Ast_builder.Default

type t =
  | Constant of constant
  | Type_constrained of expression * core_type
  | String_expression of expression
  | Here_extension
[@@deriving sexp_of]

let empty_attr name =
  Attribute.declare ("log." ^ name) Attribute.Context.core_type Ast_pattern.(pstr nil) ()
;;

let omit_nil_attr = empty_attr "sexp.omit_nil"
let option_attr = empty_attr "sexp.option"
let or_null_attr = empty_attr "sexp.or_null"

let parse e =
  let t =
    match Ppxlib_jane.Shim.Expression_desc.of_parsetree ~loc:e.pexp_loc e.pexp_desc with
    | Pexp_constant constant -> Constant constant
    | Pexp_constraint (expr, Some ctyp, _) -> Type_constrained (expr, ctyp)
    | _ ->
      (match e with
       | [%expr [%here]] -> Here_extension
       | e -> String_expression e)
  in
  { txt = t; loc = e.pexp_loc }
;;

let type_labelled_constant ~loc const =
  let e = pexp_constant ~loc const in
  match Ppxlib_jane.Shim.Constant.of_parsetree const with
  | Pconst_integer (_ : string * char option) -> [%expr Int [%e e]]
  | Pconst_char (_ : char) -> [%expr Char [%e e]]
  | Pconst_string (_ : string * location * string option) -> [%expr String [%e e]]
  | Pconst_float (_ : string * char option) -> [%expr Float [%e e]]
  | Pconst_unboxed_float _ | Pconst_unboxed_integer _ | Pconst_untagged_char _ ->
    Location.raise_errorf "Unboxed numeric constants not supported" ~loc
;;

let sexp_of_constraint ~loc expr ctyp =
  let sexp_of = Ppx_sexp_conv_expander.Sexp_of.core_type ctyp ~stackify:false in
  eapply ~loc sexp_of [ expr ]
;;

let log_json_attribute =
  Attribute.declare "@j" Attribute.Context.core_type Ast_pattern.(pstr nil) ()
;;

let list_attribute =
  Attribute.declare "@list" Attribute.Context.core_type Ast_pattern.(pstr nil) ()
;;

(* [omit_nil_expr] and [sexp_option_expr] are roughly copied from
   [ppx_sexp_message_expander]. *)
let omit_nil_expr expr ctyp ~loc =
  ( `Tag_option
  , [%expr
      match [%e sexp_of_constraint ~loc expr ctyp] with
      | Sexp.List [] -> None
      | sexp -> Some (Ppx_log_types.Tag_data.Sexp sexp)] )
;;

let tag_expr_of_primitive typ value ~loc =
  match typ with
  | [%type: int] -> `Tag [%expr Ppx_log_types.Tag_data.Int [%e value]]
  | [%type: string] -> `Tag [%expr Ppx_log_types.Tag_data.String [%e value]]
  | [%type: float] -> `Tag [%expr Ppx_log_types.Tag_data.Float [%e value]]
  | [%type: char] -> `Tag [%expr Ppx_log_types.Tag_data.Char [%e value]]
  | [%type: bool] -> `Tag [%expr Ppx_log_types.Tag_data.Bool [%e value]]
  | _ -> `Not_a_primitive
;;

let sexp_option_expr expr ~type_without_option:typ ~loc =
  let tag_expr_of_some value =
    match tag_expr_of_primitive typ value ~loc with
    | `Tag tag -> tag
    | `Not_a_primitive ->
      [%expr
        Ppx_log_types.Tag_data.Sexp
          ([%e Ppx_sexp_conv_expander.Sexp_of.core_type typ ~stackify:false] value)]
  in
  ( `Tag_option
  , [%expr
      match [%e expr] with
      | None -> None
      | Some value -> Some [%e tag_expr_of_some (evar ~loc "value")]] )
;;

let sexp_or_null_expr expr ~type_without_or_null:typ ~loc =
  let tag_expr_of_this value =
    match tag_expr_of_primitive typ value ~loc with
    | `Tag tag -> tag
    | `Not_a_primitive ->
      [%expr
        Ppx_log_types.Tag_data.Sexp
          ([%e Ppx_sexp_conv_expander.Sexp_of.core_type typ ~stackify:false] value)]
  in
  ( `Tag_option
  , [%expr
      match [%e expr] with
      | Null -> None
      | This value -> Some [%e tag_expr_of_this (evar ~loc "value")]] )
;;

let json_option_expr expr ~type_without_option:typ ~loc =
  ( `Tag_option
  , [%expr
      match [%e expr] with
      | None -> None
      | Some value -> Some (Ppx_log_types.Tag_data.Json ([%jsonaf_of: [%t typ]] value))] )
;;

let json_or_null_expr expr ~type_without_or_null:typ ~loc =
  ( `Tag_option
  , [%expr
      match [%e expr] with
      | Null -> None
      | This value -> Some (Ppx_log_types.Tag_data.Json ([%jsonaf_of: [%t typ]] value))] )
;;

let list_expr expr ~element_type ~loc =
  let sexp_of = Ppx_sexp_conv_expander.Sexp_of.core_type element_type ~stackify:false in
  ( `Tag_list
  , [%expr
      List.map [%e expr] ~f:(fun element ->
        Ppx_log_types.Tag_data.Sexp ([%e sexp_of] element))] )
;;

let default_non_optional ~loc expr ctyp =
  match Attribute.consume log_json_attribute ctyp with
  | Some (ctyp, ()) ->
    `Tag, [%expr Ppx_log_types.Tag_data.Json ([%jsonaf_of: [%t ctyp]] [%e expr])]
  | None ->
    (match Attribute.get omit_nil_attr ctyp with
     | Some () -> omit_nil_expr expr ctyp ~loc
     | None ->
       `Tag, [%expr Ppx_log_types.Tag_data.Sexp [%e sexp_of_constraint ~loc expr ctyp]])
;;

let overspecified_optional_constraint ~loc =
  ( `Tag
  , Ast_builder.Default.pexp_extension
      ~loc
      (Location.error_extensionf
         ~loc
         "Do not specify both [@sexp.option] and an optional label (?label).") )
;;

let overspecified_nullable_constraint ~loc =
  ( `Tag
  , Ast_builder.Default.pexp_extension
      ~loc
      (Location.error_extensionf
         ~loc
         "Do not specify both [@sexp.or_null] and an optional label (?label).") )
;;

let is_json ctyp =
  match Attribute.get log_json_attribute ctyp with
  | Some () -> `Is_json
  | None -> `Not_json
;;

let is_optional ~label_is_optional ctyp =
  match label_is_optional, Attribute.get option_attr ctyp with
  | true, Some () -> `Overspecified
  | true, None | false, Some () -> `Optional
  | false, None -> `Not_optional
;;

let is_nullable ~label_is_optional ctyp =
  match label_is_optional, Attribute.get or_null_attr ctyp with
  | true, Some () -> `Overspecified
  | true, None | false, Some () -> `Nullable
  | false, None -> `Not_nullable
;;

let is_list ctyp =
  match Attribute.get list_attribute ctyp with
  | Some () -> `Is_list
  | None -> `Not_list
;;

let type_labelled_constraint ~label_is_optional ~loc expr ctyp =
  match ctyp with
  | [%type: int] -> `Tag, [%expr Ppx_log_types.Tag_data.Int [%e expr]]
  | [%type: string] -> `Tag, [%expr Ppx_log_types.Tag_data.String [%e expr]]
  | [%type: float] -> `Tag, [%expr Ppx_log_types.Tag_data.Float [%e expr]]
  | [%type: char] -> `Tag, [%expr Ppx_log_types.Tag_data.Char [%e expr]]
  | [%type: bool] -> `Tag, [%expr Ppx_log_types.Tag_data.Bool [%e expr]]
  | [%type: [%t? type_without_list] list] ->
    (match is_list ctyp with
     | `Is_list -> list_expr expr ~element_type:type_without_list ~loc
     | `Not_list -> default_non_optional ~loc expr ctyp)
  | [%type: [%t? type_without_option] option] ->
    (match is_optional ~label_is_optional ctyp with
     | `Overspecified -> overspecified_optional_constraint ~loc
     | `Optional ->
       (match is_json ctyp with
        | `Is_json -> json_option_expr expr ~type_without_option ~loc
        | `Not_json -> sexp_option_expr expr ~type_without_option ~loc)
     | `Not_optional -> default_non_optional ~loc expr ctyp)
  | [%type: [%t? type_without_or_null] or_null] ->
    (match is_nullable ~label_is_optional ctyp with
     | `Overspecified -> overspecified_nullable_constraint ~loc
     | `Nullable ->
       (match is_json ctyp with
        | `Is_json -> json_or_null_expr expr ~type_without_or_null ~loc
        | `Not_json -> sexp_or_null_expr expr ~type_without_or_null ~loc)
     | `Not_nullable -> default_non_optional ~loc expr ctyp)
  | _ -> default_non_optional ~loc expr ctyp
;;

let render { txt = t; loc } ~label_is_optional =
  match t with
  | Constant const -> `Tag, type_labelled_constant ~loc const
  | Type_constrained (expr, ctyp) ->
    type_labelled_constraint ~label_is_optional ~loc expr ctyp
  | String_expression e -> `Tag, [%expr String [%e e]]
  | Here_extension ->
    `Tag, [%expr String [%e Ppx_here_expander.lift_position_as_string ~loc]]
;;
