let () =
  Alcotest.run "dentaku"
    [ ("Lexer", Test_lexer.cases); ("Parser", Test_parser.cases) ]
