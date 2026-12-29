open Dentaku_ocaml

let pp_token fmt = function
  | Token.Int n -> Format.fprintf fmt "Int(%d)" n
  | Token.Plus -> Format.pp_print_string fmt "Plus"
  | Token.Minus -> Format.pp_print_string fmt "Minus"
  | Token.Star -> Format.pp_print_string fmt "Star"
  | Token.Slash -> Format.pp_print_string fmt "Slash"
  | Token.Lparen -> Format.pp_print_string fmt "Lparen"
  | Token.Rparen -> Format.pp_print_string fmt "Rparen"
  | Token.Eof -> Format.pp_print_string fmt "EOF"

let token = Alcotest.testable pp_token ( = )
