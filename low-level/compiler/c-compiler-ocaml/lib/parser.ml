exception Syntax_error

(*
  <term>   ::= INT | IDENT | "(" <add> ")"
  <mul>    ::= <term> <mulop>
  <mulop>  ::= (NO) | "*" <term> <mulop> | "/" <term> <mulop>
  <add>    ::= <mul> <addop>
  <addop>  ::= (NO) | "+" <mul> <addop> | "-" <mul> <addop>
  <assign> ::= "int" IDENT "=" <add> | <add>
  <expr>   ::= <assign> EOF

  TODO: a = 5 (すでに定義済み)はどうするの
*)

let rec parse_term tokens =
  match tokens with
  | [] -> raise Syntax_error
  | t :: rest -> (
      match t with
      | Token.Int n -> (Ast.Int n, rest)
      | Token.Ident name -> (Ast.Var name, rest)
      | Token.Lparen -> (
          let expr, ts = parse_add rest in
          match ts with
          | [] -> raise Syntax_error
          | Token.Rparen :: other -> (expr, other)
          | _ -> raise Syntax_error)
      | _ -> raise Syntax_error)

and parse_mul tokens =
  let lhs, list = parse_term tokens in
  match list with
  | [] -> raise Syntax_error
  | _ -> parse_mulop list lhs

and parse_mulop tokens before_mul =
  match tokens with
  | Token.Star :: rest ->
      let rhs, r = parse_term rest in
      parse_mulop r (Ast.Binop (Ast.Mul, before_mul, rhs))
  | Token.Slash :: rest ->
      let rhs, r = parse_term rest in
      parse_mulop r (Ast.Binop (Ast.Div, before_mul, rhs))
  | _ :: _ -> (before_mul, tokens)
  | [] -> raise Syntax_error

and parse_add tokens =
  let lhs, list = parse_mul tokens in
  match list with
  | [] -> raise Syntax_error
  | _ -> parse_addop list lhs

and parse_addop tokens before_add =
  match tokens with
  | Token.Plus :: rest ->
      let rhs, r = parse_mul rest in
      parse_addop r (Ast.Binop (Ast.Add, before_add, rhs))
  | Token.Minus :: rest ->
      let rhs, r = parse_mul rest in
      parse_addop r (Ast.Binop (Ast.Sub, before_add, rhs))
  | _ :: _ -> (before_add, tokens)
  | [] -> raise Syntax_error

and parse_assign tokens =
  match tokens with
  | Token.K_Int :: Token.Ident name :: Token.Equal :: rest ->
      let rhs, r = parse_add rest in
      (Ast.Newvar (name, rhs), r)
  | _ -> parse_add tokens

and parse_expr tokens =
  let expr, rest = parse_assign tokens in
  match rest with
  | [ Token.Eof ] -> expr
  | _ -> raise Syntax_error

let parse tokens = parse_expr tokens
