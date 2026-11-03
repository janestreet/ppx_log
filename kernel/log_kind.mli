open! Ppx_helpers.Base_lite
open! Import
open Ppxlib

type 'data t =
  [ `Global
  | `Explicit_global
  | `Instance of 'data
  | `Portable_global
  | `Portable_instance of 'data
  ]
[@@deriving enumerate]

val extension_prefix : _ t -> string
val would_log : expression t -> level:Optional_arg.t -> loc:location -> expression
val log_function : _ t -> loc:location -> expression
val log_default : _ t -> loc:location -> Parsetree.expression
val log_arg : expression t -> (arg_label * expression) option
