type op =
  | Add
  | Sub
  | Mul
  | Div

type expr =
  | Int of int
  | Var of string
  | Binop of op * expr * expr
  | Newvar of string * expr
