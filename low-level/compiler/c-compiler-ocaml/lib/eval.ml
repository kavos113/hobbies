open Ast

let rec eval = function
  | Int n -> n
  | Binop (op, e1, e2) -> (
      match op with
      | Add -> eval e1 + eval e2
      | Sub -> eval e1 - eval e2
      | Mul -> eval e1 * eval e2
      | Div -> eval e1 / eval e2)
  | _ -> 0
