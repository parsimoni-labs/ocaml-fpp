(** Tests for {!Fpp.Ast}. *)

open Fpp

let test_qual_ident_to_string () =
  let loc = Ast.dummy_loc in
  let id name = Ast.node loc name in
  let qi = Ast.Unqualified (id "Foo") in
  Alcotest.(check string) "unqualified" "Foo" (Ast.string_of_qual_ident qi);
  let qi2 = Ast.Qualified (Ast.node loc qi, id "Bar") in
  Alcotest.(check string) "qualified" "Foo.Bar" (Ast.string_of_qual_ident qi2)

let test_qual_ident_roundtrip () =
  let loc = Ast.dummy_loc in
  let ids = [ Ast.node loc "A"; Ast.node loc "B"; Ast.node loc "C" ] in
  let qi = Ast.qual_ident_of_list ids in
  let ids' = Ast.list_of_qual_ident qi in
  Alcotest.(check int) "length" 3 (List.length ids');
  Alcotest.(check string) "first" "A" (Ast.unnode (List.nth ids' 0));
  Alcotest.(check string) "second" "B" (Ast.unnode (List.nth ids' 1));
  Alcotest.(check string) "third" "C" (Ast.unnode (List.nth ids' 2))

let test_qual_ident_of_path () =
  let qi = Ast.qual_ident_of_path Ast.dummy_loc [ "Fw"; "Cmd" ] in
  Alcotest.(check string) "name" "Fw.Cmd" (Ast.string_of_qual_ident qi);
  Alcotest.(check bool) "absolute" true (Ast.is_absolute qi)

(* An expression that spells a name gives the name back. *)
let test_expr_of_qual_ident () =
  let name qi =
    Option.map Ast.string_of_qual_ident
      (Ast.qual_ident_of_expr
         (Ast.node Ast.dummy_loc (Ast.expr_of_qual_ident qi)))
  in
  let loc = Ast.dummy_loc in
  Alcotest.(check (option string))
    "absolute" (Some "Fw.Cmd")
    (name (Ast.qual_ident_of_path loc [ "Fw"; "Cmd" ]));
  Alcotest.(check (option string))
    "relative" (Some "A.b")
    (name (Ast.qual_ident_of_list [ Ast.node loc "A"; Ast.node loc "b" ]))

let test_in_modules () =
  let tu =
    Fpp.parse_string
      "constant a = 1\nmodule M { constant b = 2\nmodule N { constant c = 3 } }"
  in
  let name (path, ann) =
    let n =
      match (Ast.unannotate ann).Ast.data with
      | Ast.Def_constant c -> c.name.data
      | Ast.Def_module m -> m.name.data
      | _ -> "?"
    in
    String.concat "." (path @ [ n ])
  in
  Alcotest.(check (list string))
    "members in source order, with their paths"
    [ "a"; "M"; "M.b"; "M.N"; "M.N.c" ]
    (List.map name (Ast.in_modules tu.tu_members))

let suite =
  ( "ast",
    [
      Alcotest.test_case "string_of_qual_ident" `Quick test_qual_ident_to_string;
      Alcotest.test_case "qual_ident_roundtrip" `Quick test_qual_ident_roundtrip;
      Alcotest.test_case "qual_ident_of_path" `Quick test_qual_ident_of_path;
      Alcotest.test_case "expr_of_qual_ident" `Quick test_expr_of_qual_ident;
      Alcotest.test_case "in_modules" `Quick test_in_modules;
    ] )
