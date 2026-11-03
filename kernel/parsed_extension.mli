open! Ppx_helpers.Base_lite
open! Import
open Ppxlib

type t =
  { args : expression
  ; tags_attr : expression option
  ; level_attr : expression option
  ; time_attr : expression option
  ; loc_attr : expression option
  }

val pattern : unit -> (payload, t -> 'a, 'a) Ast_pattern.t
