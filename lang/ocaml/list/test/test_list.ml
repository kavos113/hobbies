open Mylist
open Alcotest

let test_sum () =
  check int "int list" 15 (List.sum [ 1; 2; 3; 4; 5 ]);
  check int "empty list" 0 (List.sum [])

let test_length () =
  check int "int list" 5 (List.length [ 1; 2; 3; 4; 5 ]);
  check int "string list" 3 (List.length [ "a"; "b"; "c" ]);
  check int "empty list" 0 (List.length [])

let test_append () =
  check (list int) "int list" [ 1; 2; 3; 4; 5 ]
    (List.append [ 1; 2; 3 ] [ 4; 5 ]);
  check (list string) "string list" [ "a"; "b"; "c"; "d" ]
    (List.append [ "a"; "b" ] [ "c"; "d" ]);
  check (list int) "append to empty list" [ 1; 2; 3 ]
    (List.append [] [ 1; 2; 3 ])

let test_reverse () =
  check (list int) "int list" [ 5; 4; 3; 2; 1 ] (List.reverse [ 1; 2; 3; 4; 5 ]);
  check (list string) "string list" [ "d"; "c"; "b"; "a" ]
    (List.reverse [ "a"; "b"; "c"; "d" ]);
  check (list int) "empty list" [] (List.reverse [])

let test_map () =
  check (list int) "int list" [ 2; 4; 6; 8; 10 ]
    (List.map (fun x -> x * 2) [ 1; 2; 3; 4; 5 ]);
  check (list string) "string list" [ "A"; "B"; "C" ]
    (List.map String.uppercase_ascii [ "a"; "b"; "c" ]);
  check (list int) "empty list" [] (List.map (fun x -> x * 2) [])

let test_filter () =
  check (list int) "int list" [ 2; 4 ]
    (List.filter (fun x -> x mod 2 = 0) [ 1; 2; 3; 4; 5 ]);
  check (list string) "string list" [ "a"; "c" ]
    (List.filter (fun x -> String.length x = 1) [ "a"; "bb"; "c"; "ddd" ])

let test_forall () =
  check bool "int list" true (List.forall (fun x -> x > 0) [ 1; 2; 3; 4; 5 ]);
  check bool "string list" false
    (List.forall (fun x -> String.length x = 1) [ "a"; "bb"; "c"; "ddd" ]);
  check bool "empty list" true (List.forall (fun x -> x > 0) [])

let test_exists () =
  check bool "int list" true
    (List.exists (fun x -> x mod 2 = 0) [ 1; 2; 3; 4; 5 ]);
  check bool "string list" false
    (List.exists (fun x -> String.length x = 2) [ "a"; "bb"; "c"; "ddd" ]);
  check bool "empty list" false (List.exists (fun x -> x mod 2 = 0) [])

let test_fold_right () =
  check int "int list" 15
    (List.fold_right (fun x acc -> x + acc) [ 1; 2; 3; 4; 5 ] 0);
  check string "string list" "abc"
    (List.fold_right (fun x acc -> x ^ acc) [ "a"; "b"; "c" ] "");
  check int "empty list" 0 (List.fold_right (fun x acc -> x + acc) [] 0)

let test_fold_left () =
  check int "int list" 15
    (List.fold_left (fun acc x -> acc + x) 0 [ 1; 2; 3; 4; 5 ]);
  check string "string list" "abc"
    (List.fold_left (fun acc x -> acc ^ x) "" [ "a"; "b"; "c" ]);
  check int "empty list" 0 (List.fold_left (fun acc x -> acc + x) 0 [])

let test_zip () =
  check
    (list (pair int string))
    "int list and string list"
    [ (1, "a"); (2, "b"); (3, "c") ]
    (List.zip [ 1; 2; 3 ] [ "a"; "b"; "c" ]);
  check
    (list (pair int string))
    "int list and empty list" []
    (List.zip [ 1; 2; 3 ] []);
  check
    (list (pair int string))
    "empty list and string list" []
    (List.zip [] [ "a"; "b"; "c" ]);
  check (list (pair int string)) "empty list and empty list" [] (List.zip [] []);
  check
    (list (pair int string))
    "first list longer"
    [ (1, "a"); (2, "b") ]
    (List.zip [ 1; 2; 3 ] [ "a"; "b" ]);
  check
    (list (pair int string))
    "second list longer"
    [ (1, "a"); (2, "b") ]
    (List.zip [ 1; 2 ] [ "a"; "b"; "c" ])
