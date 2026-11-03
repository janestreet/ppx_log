open! Ppx_helpers.Base_lite
open! Import
open Ppxlib

let single_expr_attr name =
  Attribute.declare name Pstr_eval Ast_pattern.(single_expr_payload __) (fun x -> x)
;;

let tags_attr = single_expr_attr "tags"
let time_attr = single_expr_attr "time"
let level_attr = single_expr_attr "level"
let loc_attr = single_expr_attr "loc"

type t =
  { args : expression
  ; tags_attr : expression option
  ; level_attr : expression option
  ; time_attr : expression option
  ; loc_attr : expression option
  }

let pattern () =
  let open Ast_pattern in
  pstr (as__ (pstr_eval __ drop) ^:: nil)
  |> map ~f:(fun f decl args ->
    { args
    ; tags_attr = Attribute.get tags_attr decl
    ; level_attr = Attribute.get level_attr decl
    ; time_attr = Attribute.get time_attr decl
    ; loc_attr = Attribute.get loc_attr decl
    }
    |> f)
;;
