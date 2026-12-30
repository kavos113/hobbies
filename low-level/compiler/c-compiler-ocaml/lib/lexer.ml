type lexer = {
  source : string;
  pos : int;
  read_pos : int;
}

let lexer_of_string s = { source = s; pos = 0; read_pos = 0 }

exception Invalid_char

let rec scan_num l =
  let get_num lexer =
    int_of_string
      (String.sub lexer.source lexer.pos (lexer.read_pos - lexer.pos))
  in
  if l.read_pos >= String.length l.source then (get_num l, l.read_pos)
  else
    match l.source.[l.read_pos] with
    | '0' .. '9' -> scan_num { l with read_pos = l.read_pos + 1 }
    | _ -> (get_num l, l.read_pos)

let rec scan_str l =
  let get_str lexer =
    Token.ident_of_string
      (String.sub lexer.source lexer.pos (lexer.read_pos - lexer.pos))
  in
  if l.read_pos >= String.length l.source then (get_str l, l.read_pos)
  else
    match l.source.[l.read_pos] with
    | 'a' .. 'z'
    | 'A' .. 'Z'
    | '0' .. '9'
    | '_' ->
        scan_str { l with read_pos = l.read_pos + 1 }
    | _ -> (get_str l, l.read_pos)

let tokenize lexer =
  let rec scan l =
    if l.pos >= String.length l.source then [ Token.Eof ]
    else
      match l.source.[l.pos] with
      | ' ' -> scan { l with pos = l.pos + 1; read_pos = l.pos + 1 }
      | '+' ->
          Token.Plus :: scan { l with pos = l.pos + 1; read_pos = l.pos + 1 }
      | '-' ->
          Token.Minus :: scan { l with pos = l.pos + 1; read_pos = l.pos + 1 }
      | '*' ->
          Token.Star :: scan { l with pos = l.pos + 1; read_pos = l.pos + 1 }
      | '/' ->
          Token.Slash :: scan { l with pos = l.pos + 1; read_pos = l.pos + 1 }
      | '=' ->
          Token.Equal :: scan { l with pos = l.pos + 1; read_pos = l.pos + 1 }
      | '(' ->
          Token.Lparen :: scan { l with pos = l.pos + 1; read_pos = l.pos + 1 }
      | ')' ->
          Token.Rparen :: scan { l with pos = l.pos + 1; read_pos = l.pos + 1 }
      | '0' .. '9' ->
          let num, read = scan_num { l with read_pos = l.read_pos + 1 } in
          Token.Int num :: scan { l with pos = read; read_pos = read }
      | 'a' .. 'z'
      | 'A' .. 'Z'
      | '_' ->
          let tok, read = scan_str { l with read_pos = l.read_pos + 1 } in
          tok :: scan { l with pos = read; read_pos = read }
      | _ -> raise Invalid_char
  in
  scan lexer
