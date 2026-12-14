def hello := "world"

inductive MyList (α : Type) : Type where
  | nil : MyList α
  | cons : α → MyList α → MyList α

#check MyList
#check MyList.nil

def somelist : MyList Nat :=
  MyList.cons 1
    (MyList.cons 2
      (MyList.cons 3 MyList.nil))

#check somelist

