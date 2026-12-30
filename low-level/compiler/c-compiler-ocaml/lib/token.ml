type t =
  | Int of int
  | Plus
  | Minus
  | Star
  | Slash
  | Lparen
  | Rparen
  | Ident of string
  | K_Int
  | Eof

let ident_of_string str = match str with "int" -> K_Int | _ -> Ident str
