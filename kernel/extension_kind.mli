open! Ppx_helpers.Base_lite
open! Import
open Ppxlib

module Level : sig
  type t =
    [ `Debug
    | `Info
    | `Warn
    | `Error
    ]
  [@@deriving enumerate]

  val to_expression : t -> loc:location -> expression
end

module Format : sig
  type t =
    [ `String
    | `Message
    | `Sexp
    | `Printf
    | `Raw
    ]
end

type t =
  { level : Level.t option
  ; log_kind : unit Log_kind.t
  ; format : Format.t
  }
[@@deriving enumerate]

val name : t -> label
