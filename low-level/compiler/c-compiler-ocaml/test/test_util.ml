open C_compiler_ocaml

let pp_token fmt = function
  | Token.Int n -> Format.fprintf fmt "Int(%d)" n
  | Token.Plus -> Format.pp_print_string fmt "Plus"
  | Token.Minus -> Format.pp_print_string fmt "Minus"
  | Token.Star -> Format.pp_print_string fmt "Star"
  | Token.Slash -> Format.pp_print_string fmt "Slash"
  | Token.Equal -> Format.pp_print_string fmt "Equal"
  | Token.Lparen -> Format.pp_print_string fmt "Lparen"
  | Token.Rparen -> Format.pp_print_string fmt "Rparen"
  | Token.Eof -> Format.pp_print_string fmt "EOF"
  | Token.Ident str -> Format.fprintf fmt "Ident(%s)" str
  | Token.K_Int -> Format.pp_print_string fmt "INT"

let token = Alcotest.testable pp_token ( = )

let rec pp_op fmt = function
  | Ast.Add -> Format.pp_print_string fmt "Add"
  | Ast.Sub -> Format.pp_print_string fmt "Sub"
  | Ast.Mul -> Format.pp_print_string fmt "Mul"
  | Ast.Div -> Format.pp_print_string fmt "Div"

let rec pp_expr fmt = function
  | Ast.Int n -> Format.fprintf fmt "Int(%d)" n
  | Ast.Var name -> Format.fprintf fmt "Var(%s)" name
  | Ast.Binop (op, e1, e2) ->
      Format.fprintf fmt "%a(%a, %a)" pp_op op pp_expr e1 pp_expr e2
  | Ast.Newvar (name, e) -> Format.fprintf fmt "NewVar(%s = %a)" name pp_expr e

let expr_test = Alcotest.testable pp_expr ( = )
