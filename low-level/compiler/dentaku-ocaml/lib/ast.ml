type op =
  | Add
  | Sub
  | Mul
  | Div

type expr =
  | Int of int
  | Binop of op * expr * expr
