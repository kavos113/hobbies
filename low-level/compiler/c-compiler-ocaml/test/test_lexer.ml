open Alcotest
open C_compiler_ocaml.Token
open C_compiler_ocaml
open Test_util

let test_lexer_single_token () =
  check (list token) "plus"
    (Lexer.tokenize (Lexer.lexer_of_string "+"))
    [ Plus; Eof ];
  check (list token) "minus"
    (Lexer.tokenize (Lexer.lexer_of_string "-"))
    [ Minus; Eof ];
  check (list token) "star"
    (Lexer.tokenize (Lexer.lexer_of_string "*"))
    [ Star; Eof ];
  check (list token) "slash"
    (Lexer.tokenize (Lexer.lexer_of_string "/"))
    [ Slash; Eof ];
  check (list token) "single number"
    (Lexer.tokenize (Lexer.lexer_of_string "1"))
    [ Int 1; Eof ];
  check (list token) "multilength number"
    (Lexer.tokenize (Lexer.lexer_of_string "243"))
    [ Int 243; Eof ];
  check (list token) "lparen"
    (Lexer.tokenize (Lexer.lexer_of_string "("))
    [ Lparen; Eof ];
  check (list token) "rparen"
    (Lexer.tokenize (Lexer.lexer_of_string ")"))
    [ Rparen; Eof ];
  check (list token) "int keyword"
    (Lexer.tokenize (Lexer.lexer_of_string "int"))
    [ K_Int; Eof ];
  check (list token) "identifier"
    (Lexer.tokenize (Lexer.lexer_of_string "abc"))
    [ Ident "abc"; Eof ];
  check (list token) "identifier with _"
    (Lexer.tokenize (Lexer.lexer_of_string "abc_def"))
    [ Ident "abc_def"; Eof ];
  check (list token) "equal"
    (Lexer.tokenize (Lexer.lexer_of_string "="))
    [ Equal; Eof ]

let test_lexer_multi_token () =
  check (list token) "single operator"
    (Lexer.tokenize (Lexer.lexer_of_string "2 + 19"))
    [ Int 2; Plus; Int 19; Eof ];
  check (list token) "multiple operator"
    (Lexer.tokenize (Lexer.lexer_of_string "3 - 10 * 2"))
    [ Int 3; Minus; Int 10; Star; Int 2; Eof ];
  check (list token) "skip many blanks"
    (Lexer.tokenize (Lexer.lexer_of_string "1    + 39   /     3 + + 356 *  3"))
    [ Int 1; Plus; Int 39; Slash; Int 3; Plus; Plus; Int 356; Star; Int 3; Eof ];
  check (list token) "with paren"
    (Lexer.tokenize (Lexer.lexer_of_string "2 * (3 + 5)"))
    [ Int 2; Star; Lparen; Int 3; Plus; Int 5; Rparen; Eof ];
  check (list token) "ident def"
    (Lexer.tokenize (Lexer.lexer_of_string "int a = 1"))
    [ K_Int; Ident "a"; Equal; Int 1; Eof ];
  check (list token) "expression with ident"
    (Lexer.tokenize (Lexer.lexer_of_string "a + b * (12 - d)"))
    [
      Ident "a";
      Plus;
      Ident "b";
      Star;
      Lparen;
      Int 12;
      Minus;
      Ident "d";
      Rparen;
      Eof;
    ]

let cases =
  [
    test_case "single token" `Quick test_lexer_single_token;
    test_case "multiple token" `Quick test_lexer_multi_token;
  ]
