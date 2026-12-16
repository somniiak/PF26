type empty = |

let absurd (x : empty) = match x with | _ -> .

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
end

module NestedQBF = struct
  type 'v inc = Z | S of 'v

  type 'v formula =
  | Var of 'v
  | Bot
  | Not of 'v formula
  | And of 'v formula * 'v formula
  | All of 'v inc formula

  let rec eval : type v. (v -> bool) -> v formula -> bool =
    fun env f ->
      match f with
      | Var x -> env x
      | Bot -> false
      | Not f -> not (eval env f)
      | And (f, g) -> eval env f && eval env g
      | All f ->
          eval (function Z -> true | S x -> env x) f &&
          eval (function Z -> false | S x -> env x) f

  let is_true (f : empty formula) : bool =
    eval absurd f
end

type 'v env = QBF.var -> 'v

let rec scope_check : type v. v env -> QBF.formula -> v NestedQBF.formula =
  fun env f ->
    match f with
    | QBF.Var x -> NestedQBF.Var (env x)
    | QBF.Bot -> NestedQBF.Bot
    | QBF.Not f -> NestedQBF.Not (scope_check env f)
    | QBF.And (f, g) ->
        NestedQBF.And (scope_check env f, scope_check env g)
    | QBF.All (x, f) ->
        NestedQBF.All (scope_check (fun y ->
          if x = y then NestedQBF.Z else NestedQBF.S (env y)) f)

let convert (f : QBF.formula) : 'v NestedQBF.formula =
  scope_check (fun x -> failwith ("Free variable: " ^ x)) f;;
