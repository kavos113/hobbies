let tokenize source =
  let rec scan pos =
    if pos >= String.length source then [ Token.Eof ]
    else
      match source.[pos] with
      | ' ' -> scan (pos + 1)
      | '+' -> Token.Plus :: scan (pos + 1)
      | '-' -> Token.Minus :: scan (pos + 1)
      | '*' -> Token.Star :: scan (pos + 1)
      | '/' -> Token.Slash :: scan (pos + 1)
      | _ -> scan (pos + 1)
  in
  scan 0
