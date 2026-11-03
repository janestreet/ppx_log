open! Base
open! Import

module Label = struct
  type t =
    | String of string
    | String_literal of string
  [@@deriving sexp_of]
end

type t =
  { label : Label.t option
  ; tags : Log_tag.t list
  }

let label t = t.label
let tags t = t.tags
let create label ~tags = { label; tags }

let render { label; tags } =
  (* [%message] has some magic in 2 cases:
     - "" = Nothing at all. So: [%message "hello" ~i:(3 : int) ~j:(3 : int)] -> (hello
       (i 3) (j 3)) [%message "" ~i:(3 : int) ~j:(3 : int)] -> ((i 3) (j 3))
     - If the final output has format (<one-elt>), the outer parentheses are removed.
       [%message "hello"] -> hello, NOT (hello) [%message "" ~i:(3 : int)] -> (i 3), NOT
       ((i 3))
     - However, [%message ""] = () = Sexp.List []. *)
  let label =
    Option.map label ~f:(fun (String str | String_literal str) -> Sexp.Atom str)
  in
  let tags = List.map tags ~f:[%sexp_of: Log_tag.For_message_sexp.t] in
  match label, tags with
  | None, [] -> Sexp.List []
  | Some sexp, [] -> sexp
  | None, [ tag ] -> tag
  | None, multiple_tags -> List multiple_tags
  | Some message, multiple_tags -> List (message :: multiple_tags)
;;

module Unstable = struct
  type nonrec t = t =
    { label : Label.t option [@sexp.option]
    ; tags : Log_tag.Verbose.t list
    }
  [@@deriving sexp_of]
end
