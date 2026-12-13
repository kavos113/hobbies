let rec sum = function [] -> 0 | n :: rest -> n + sum rest
let rec length = function [] -> 0 | _ :: rest -> 1 + length rest

let rec append l1 l2 =
  match l1 with [] -> l2 | v :: rest -> v :: append rest l2

let reverse l =
  let rec revAppend l1 l2 =
    match l1 with [] -> l2 | v :: rest -> revAppend rest (v :: l2)
  in
  revAppend l []

let rec map f = function [] -> [] | x :: rest -> f x :: map f rest

let rec filter f = function
  | [] -> []
  | x :: rest -> if f x then x :: filter f rest else filter f rest

let rec forall f = function [] -> true | x :: rest -> f x && forall f rest
let rec exists f = function [] -> false | x :: rest -> f x || exists f rest

let rec fold_right f l e =
  match l with [] -> e | x :: rest -> f x (fold_right f rest e)

let rec fold_left f e l =
  match l with [] -> e | x :: rest -> fold_left f (f e x) rest

let rec zip l1 l2 =
  match l1 with
  | [] -> []
  | x :: rest1 -> (
      match l2 with [] -> [] | y :: rest2 -> (x, y) :: zip rest1 rest2)

let rec take l n =
  if n = 0 then []
  else match l with [] -> [] | x :: rest -> x :: take rest (n - 1)

