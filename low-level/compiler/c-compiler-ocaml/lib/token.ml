type t =
  | Int of int
  | Ident of string
  (* operators *)
  | Plus
  | Minus
  | Star
  | Slash
  | Equal
  | Lparen
  | Rparen
  (* keywords *)
  | K_Int
  | Eof

let ident_of_string str =
  match str with
  | "int" -> K_Int
  | _ -> Ident str
