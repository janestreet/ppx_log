open! Core
open! Ppxlib
open Ppx_log_kernel.Log_tag

let%expect_test "parsing / rendering examples" =
  let loc = Location.none in
  let test e =
    Ast_pattern.(parse (pexp_apply drop __)) loc e (fun args ->
      match Or_error.try_with (fun () -> List.map args ~f:parse_arg) with
      | Ok ts ->
        print_s [%sexp (ts : t list)];
        Pprintast.string_of_expression (render_list ts ~loc) |> print_endline
      | Error e -> print_s [%sexp (e : Error.t)])
  in
  test [%expr "unused" ~x:123];
  [%expect
    {|
    ((x (Constant (Pconst_integer 123 ()))))
    [{ Ppx_log_types.Log_tag.name = "x"; data = (Int 123) }]
    |}];
  test [%expr "unused" ~x:(some ~expr)];
  [%expect
    {|
    ((x (String_expression "some ~expr")))
    [{ Ppx_log_types.Log_tag.name = "x"; data = (String (some ~expr)) }]
    |}];
  test [%expr "unused" ~x:(some ~expr : t)];
  [%expect
    {|
    ((x (Type_constrained "some ~expr" t)))
    [{
       Ppx_log_types.Log_tag.name = "x";
       data =
         (Ppx_log_types.Tag_data.Sexp (((sexp_of_t)[@merlin.hide ]) (some ~expr)))
     }]
    |}];
  test [%expr "unused" ~x];
  [%expect
    {|
    ((x (String_expression x)))
    [{ Ppx_log_types.Log_tag.name = "x"; data = (String x) }]
    |}];
  test [%expr "unused" (some ~expr : t)];
  [%expect
    {|
    (("some ~expr" (Type_constrained "some ~expr" t)))
    [{
       Ppx_log_types.Log_tag.name = "some ~expr";
       data =
         (Ppx_log_types.Tag_data.Sexp (((sexp_of_t)[@merlin.hide ]) (some ~expr)))
     }]
    |}];
  test [%expr "unused" (some ~expr)];
  [%expect
    {|
    (("" (String_expression "some ~expr")))
    [{ Ppx_log_types.Log_tag.name = ""; data = (String (some ~expr)) }]
    |}];
  test [%expr "unused" ~_:(some ~expr)];
  [%expect
    {|
    (("" (String_expression "some ~expr")))
    [{ Ppx_log_types.Log_tag.name = ""; data = (String (some ~expr)) }]
    |}];
  test [%expr "unused" ~_:(some ~expr : t)];
  [%expect
    {|
    (("" (Type_constrained "some ~expr" t)))
    [{
       Ppx_log_types.Log_tag.name = "";
       data =
         (Ppx_log_types.Tag_data.Sexp (((sexp_of_t)[@merlin.hide ]) (some ~expr)))
     }]
    |}];
  test
    [%expr
      "unused" ~x ~y (z : (int option[@sexp.option])) (t : (t[@sexp.omit_nil])) ~a ~b];
  [%expect
    {|
    ((x (String_expression x)) (y (String_expression y))
     (z (Type_constrained z "((int option)[@sexp.option ])"))
     (t (Type_constrained t "((t)[@sexp.omit_nil ])")) (a (String_expression a))
     (b (String_expression b)))
    { Ppx_log_types.Log_tag.name = "x"; data = (String x) } ::
    { Ppx_log_types.Log_tag.name = "y"; data = (String y) } ::
    (match ((match z with
             | None -> None
             | Some value -> Some (Ppx_log_types.Tag_data.Int value)),
             (match ((match ((sexp_of_t)[@merlin.hide ]) t with
                      | Sexp.List [] -> None
                      | sexp -> Some (Ppx_log_types.Tag_data.Sexp sexp)),
                      [{ Ppx_log_types.Log_tag.name = "a"; data = (String a) };
                      { Ppx_log_types.Log_tag.name = "b"; data = (String b) }])
              with
              | (None, tl) -> tl
              | (Some data, tl) -> { Ppx_log_types.Log_tag.name = "t"; data } ::
                  tl))
     with
     | (None, tl) -> tl
     | (Some data, tl) -> { Ppx_log_types.Log_tag.name = "z"; data } :: tl)
    |}];
  test [%expr "unused" ?z:(z : int option)];
  [%expect
    {|
    ((?z (Type_constrained z "int option")))
    match ((match z with
            | None -> None
            | Some value -> Some (Ppx_log_types.Tag_data.Int value)), [])
    with
    | (None, tl) -> tl
    | (Some data, tl) -> { Ppx_log_types.Log_tag.name = "z"; data } :: tl
    |}];
  test [%expr "unused" ?z:(z : (int option[@sexp.option]))];
  [%expect
    {|
    ((?z (Type_constrained z "((int option)[@sexp.option ])")))
    [{
       Ppx_log_types.Log_tag.name = "z";
       data =
         ([%ocaml.error
            "Do not specify both [@sexp.option] and an optional label (?label)."])
     }]
    |}];
  test [%expr "unused" ?z:(z : int or_null)];
  [%expect
    {|
    ((?z (Type_constrained z "int or_null")))
    match ((match z with
            | Null -> None
            | This value -> Some (Ppx_log_types.Tag_data.Int value)), [])
    with
    | (None, tl) -> tl
    | (Some data, tl) -> { Ppx_log_types.Log_tag.name = "z"; data } :: tl
    |}];
  test [%expr "unused" ?z:(z : (int or_null[@sexp.or_null]))];
  [%expect
    {|
    ((?z (Type_constrained z "((int or_null)[@sexp.or_null ])")))
    [{
       Ppx_log_types.Log_tag.name = "z";
       data =
         ([%ocaml.error
            "Do not specify both [@sexp.or_null] and an optional label (?label)."])
     }]
    |}]
;;
