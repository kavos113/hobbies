def double (n : Nat) : Nat :=
  n + n

#eval double 2
#check double

theorem double_zero : double 0 = 0 := by
  rfl
