(* UConn CSE 4102, HW4 *)

type typ =
  | Bool
  | Arrow of typ * typ
  | Prod of typ * typ

type expr =
  | Var of string
  | Lambda of string * typ * expr
  | App of expr * expr
  | BoolConst of bool
  | If of expr * expr * expr (* (condition, true branch, false branch) *)
  | Pair of expr * expr
  | Fst of expr
  | Snd of expr

module Ctx = Map.Make(String)

let rec pretty_print_typ (t : typ) : string =
  let maybe_paren t =
    match t with
    | Bool -> "bool"
    | _ -> "(" ^ (pretty_print_typ t) ^ ")"
  in
  match t with
  | Bool -> "bool"
  | Arrow (t1, t2) ->
     (maybe_paren t1) ^ " -> " ^ (pretty_print_typ t2)
  | Prod (t1, t2) ->
     (maybe_paren t1) ^ " * " ^ (maybe_paren t2)

let rec pretty_print (e: expr) : string =
  match e with
  | Var x -> x
  | Lambda (x, t, e) ->
     "\\" ^ x ^ " : " ^ (pretty_print_typ t) ^ " . " ^ (pretty_print e)
  | App (e1, e2) ->
     (match e1 with
        Lambda _ -> "(" ^ (pretty_print e1) ^ ")"
      | _ -> pretty_print e1)
     ^ " " ^
       (match e2 with
        | Var _ | BoolConst _ -> pretty_print e2
        | _ -> "(" ^ (pretty_print e2) ^ ")")
  | BoolConst b -> string_of_bool b
  | If (e1, e2, e3) ->
     "if " ^ (pretty_print e1) ^ " then " ^ (pretty_print e2)
     ^ " else " ^ (pretty_print e3)
  | Pair (e1, e2) -> "(" ^ (pretty_print e1) ^ ", " ^ (pretty_print e2) ^ ")"
  | Fst e -> pretty_print (App (Var "fst", e))
  | Snd e -> pretty_print (App (Var "snd", e))


exception TypeError of string

let rec types_eq t1 t2 =
  match (t1, t2) with
  | (Bool, Bool) -> true
  | ((Arrow (t1, t2)), Arrow (t1', t2')) -> types_eq t1 t1' && types_eq t2 t2'
  | ((Prod (t1, t2)), Prod (t1', t2')) -> types_eq t1 t1' && types_eq t2 t2'
  | _ -> false

type context = typ Ctx.t

let rec typecheck (ctx: context) (e: expr) : typ =
  match e with
  | Var x -> 
      (match Ctx.find_opt ctx with
      | Some t  -> t
      | None    -> raise (TypeError ("Unbound var: " ^ x)))
  | Lambda (x, t, e) ->
      let new_ctx = Ctx.add x t ctx in
      let type_body = typecheck new_ctx e in
      Arrow (t, type_body)
  | App (e1, e2) ->





open Lambdaenc
module L = Lambda

let rec compile (e: expr) : L.expr =
  match e with
  | Var x -> L.Var x
  | Lambda (x, _, e) -> L.Lambda (x, compile e)
  | App (e1, e2) -> L.App (compile e1, compile e2)
  | BoolConst true -> true_enc
  | BoolConst false -> false_enc
  | If (e1, e2, e3) -> if_enc (compile e1) (compile e2) (compile e3)
  | Pair (e1, e2) -> pair_enc (compile e1) (compile e2)
  | Fst e -> fst_enc (compile e)
  | Snd e -> snd_enc (compile e)
