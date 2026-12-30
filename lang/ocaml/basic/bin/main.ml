let somelist = [1; 2; 3; 4; 5]

let () = 
  match somelist with 
    | 1 :: 2 :: 3 :: rest -> print_endline "matched!"
    | _ -> print_endline "not matched"