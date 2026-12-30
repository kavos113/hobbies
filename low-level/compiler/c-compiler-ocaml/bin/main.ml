open C_compiler_ocaml

let rec repl () =
  Printf.printf "> %!";
  match In_channel.input_line stdin with
  | Some line ->
      if line = "exit" then print_endline "bye."
      else (
        (try
           print_int
             (Eval.eval
                (Parser.parse (Lexer.tokenize (Lexer.lexer_of_string line))))
         with
        | Parser.Syntax_error -> print_string "Syntax Error"
        | Lexer.Invalid_char -> print_string "Invalid Char");
        print_newline ();
        repl ())
  | None -> ()

let () =
  print_endline "----- DENTAKU 1.0.0 ------\n";
  repl ()
