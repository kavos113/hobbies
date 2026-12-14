def neg (b : Bool) : Bool :=
  if b then false else true

#eval neg true
#eval neg false

theorem neg_neg (b : Bool) :neg (neg b) = b := by
  match b with
  | true => rfl
  | false => rfl
