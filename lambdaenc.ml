(* UConn CSE 4102, HW4 *)

open Lambda

let app2 (f: expr) (a1: expr) (a2: expr) =
  App (App (f, a1), a2)

let if_enc (cond : expr) (tbranch : expr) (fbranch : expr) : expr =
  app2 cond tbranch fbranch
let true_enc = Lambda ("t", Lambda ("f", Var "t"))
let false_enc = Lambda ("t", Lambda ("f", Var "f"))

let pair_enc (a: expr) (b: expr) : expr =
 Lambda ("selector", app2 (Var "selector") a b)

let fst_enc (e: expr) : expr =
  App (e, true_enc)
let snd_enc (e: expr) : expr =
  App (e, false_enc)
