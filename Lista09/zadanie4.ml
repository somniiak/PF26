module QBF = struct
  type var = string

  type formula =
  | Var of var               (* zmienne zdaniowe *)
  | Bot                      (* spójnik fałszu (⊥)*)
  | Not of formula           (* negacja (¬φ)*)
  | And of formula * formula (* koniunkcja (φ ∧ ψ)*)
  | All of var * formula     (* kwantyfikacja uniwersalna (∀p.φ)*)

  type env = var -> bool

  let rec eval (env : env) (f : formula) : bool =
    match f with
    | Var x -> env x
    | Bot -> false
    | Not f -> not (eval env f)
    | And (f, g) -> eval env f && eval env g
    | All (x, f) ->
      eval (fun y -> if x = y then true else env y) f &&
      eval (fun y -> if x = y then false else env y) f

  let is_true (f : formula) : bool =
    eval (fun _ -> failwith "Free variable") f
end;;

open QBF;;
is_true Bot;;
is_true (Not Bot);;
is_true (All ("p", Var "p"));;
is_true (All ("p", Not (Var "p")));;
is_true (All ("p", Not (And (Var "p", Not (Var "p")))));;
