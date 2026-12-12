import GigaLean

example (a b : Nat) : a + b = b + a := by
  gl_goal
  exact Nat.add_comm a b

#guard (GigaLean.decode .paper "{\"papers\":[]}").toOption.map Array.size == some 0
#guard (GigaLean.decode .signature "{}").toOption.isNone
