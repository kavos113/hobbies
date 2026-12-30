open Alcotest
open C_compiler_ocaml
open C_compiler_ocaml.Ast
open Test_util

let test_parser_single_expr () =
  check expr_test "3 + 5"
    (Parser.parse [ Token.Int 3; Token.Plus; Token.Int 5; Token.Eof ])
    (Binop (Add, Int 3, Int 5));
  check expr_test "200 - 22"
    (Parser.parse [ Token.Int 200; Token.Minus; Token.Int 22; Token.Eof ])
    (Binop (Sub, Int 200, Int 22));
  check expr_test "58 * 93"
    (Parser.parse [ Token.Int 58; Token.Star; Token.Int 93; Token.Eof ])
    (Binop (Mul, Int 58, Int 93));
  check expr_test "28 / 1340"
    (Parser.parse [ Token.Int 28; Token.Slash; Token.Int 1340; Token.Eof ])
    (Binop (Div, Int 28, Int 1340));
  check expr_test "abc"
    (Parser.parse [ Token.Ident "abc"; Token.Eof ])
    (Var "abc");
  check expr_test "int a = 1"
    (Parser.parse
       [ Token.K_Int; Token.Ident "a"; Token.Equal; Token.Int 1; Token.Eof ])
    (Newvar ("a", Int 1))

let test_parser_multi_expr () =
  check expr_test "2 * (3 + 4)"
    (Parser.parse
       [
         Token.Int 2;
         Token.Star;
         Token.Lparen;
         Token.Int 3;
         Token.Plus;
         Token.Int 4;
         Token.Rparen;
         Token.Eof;
       ])
    (Binop (Mul, Int 2, Binop (Add, Int 3, Int 4)));
  check expr_test "1 + 2 - 3"
    (Parser.parse
       [
         Token.Int 1;
         Token.Plus;
         Token.Int 2;
         Token.Minus;
         Token.Int 3;
         Token.Eof;
       ])
    (Binop (Sub, Binop (Add, Int 1, Int 2), Int 3));
  check expr_test "1 + 3 / 6"
    (Parser.parse
       [
         Token.Int 1;
         Token.Plus;
         Token.Int 3;
         Token.Slash;
         Token.Int 6;
         Token.Eof;
       ])
    (Binop (Add, Int 1, Binop (Div, Int 3, Int 6)));
  check expr_test "10 + 2 * (3 + 8) / (9 - 2)"
    (Parser.parse
       [
         Token.Int 10;
         Token.Plus;
         Token.Int 2;
         Token.Star;
         Token.Lparen;
         Token.Int 3;
         Token.Plus;
         Token.Int 8;
         Token.Rparen;
         Token.Slash;
         Token.Lparen;
         Token.Int 9;
         Token.Minus;
         Token.Int 2;
         Token.Rparen;
         Token.Eof;
       ])
    (Binop
       ( Add,
         Int 10,
         Binop
           ( Div,
             Binop (Mul, Int 2, Binop (Add, Int 3, Int 8)),
             Binop (Sub, Int 9, Int 2) ) ));
  check expr_test "10 * (30 - (4 * 5))"
    (Parser.parse
       [
         Token.Int 10;
         Token.Star;
         Token.Lparen;
         Token.Int 30;
         Token.Minus;
         Token.Lparen;
         Token.Int 4;
         Token.Star;
         Token.Int 5;
         Token.Rparen;
         Token.Rparen;
         Token.Eof;
       ])
    (Binop (Mul, Int 10, Binop (Sub, Int 30, Binop (Mul, Int 4, Int 5))));
  check expr_test "int abc = 3 * 5"
    (Parser.parse
       [
         Token.K_Int;
         Token.Ident "abc";
         Token.Equal;
         Token.Int 3;
         Token.Star;
         Token.Int 5;
         Token.Eof;
       ])
    (Newvar ("abc", Binop (Mul, Int 3, Int 5)));
  check expr_test "a + 2 * b"
    (Parser.parse
       [
         Token.Ident "a";
         Token.Plus;
         Token.Int 2;
         Token.Star;
         Token.Ident "b";
         Token.Eof;
       ])
    (Binop (Add, Var "a", Binop (Mul, Int 2, Var "b")))

let test_parser_syntax_error () =
  let open C_compiler_ocaml.Token in
  check_raises "no EOF" Parser.Syntax_error (fun () ->
      ignore (Parser.parse [ Int 2; Plus; Int 2 ]));
  check_raises "empty" Parser.Syntax_error (fun () -> ignore (Parser.parse []));
  check_raises "token after EOF" Parser.Syntax_error (fun () ->
      ignore (Parser.parse [ Int 3; Eof; Plus; Int 5 ]));
  check_raises "multiple operator" Parser.Syntax_error (fun () ->
      ignore (Parser.parse [ Int 4; Plus; Minus; Int 2; Eof ]));
  check_raises "no operator" Parser.Syntax_error (fun () ->
      ignore (Parser.parse [ Int 3; Int 20; Eof ]));
  check_raises "start with operator" Parser.Syntax_error (fun () ->
      ignore (Parser.parse [ Minus; Int 5; Eof ]));
  check_raises "paren not closing" Parser.Syntax_error (fun () ->
      ignore (Parser.parse [ Lparen; Int 3; Plus; Int 5; Eof ]));
  check_raises "paren not opening" Parser.Syntax_error (fun () ->
      ignore (Parser.parse [ Int 3; Plus; Int 5; Rparen; Eof ]));
  check_raises "some paren not closing" Parser.Syntax_error (fun () ->
      ignore
        (Parser.parse
           [
             Int 4;
             Plus;
             Lparen;
             Int 5;
             Minus;
             Lparen;
             Int 19;
             Star;
             Int 1;
             Rparen;
             Eof;
           ]));
  check_raises "operator need before paren" Parser.Syntax_error (fun () ->
      ignore (Parser.parse [ Int 3; Lparen; Int 4; Plus; Int 5; Rparen; Eof ]));
  check_raises "oparator need after paren" Parser.Syntax_error (fun () ->
      ignore (Parser.parse [ Lparen; Int 4; Plus; Int 5; Rparen; Int 3; Eof ]))

let cases =
  [
    test_case "single expr" `Quick test_parser_single_expr;
    test_case "multi expr" `Quick test_parser_multi_expr;
    test_case "error case" `Quick test_parser_syntax_error;
  ]
