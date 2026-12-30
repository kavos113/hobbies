let () =
  Alcotest.run "c-compiler"
    [ ("Lexer", Test_lexer.cases); ("Parser", Test_parser.cases) ]
