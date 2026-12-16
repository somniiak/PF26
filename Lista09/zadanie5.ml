type empty = |

let absurd (x : empty) = match x with | _ -> .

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
end;;

open NestedQBF;;

is_true Bot;;
is_true (Not Bot);;
is_true (All (Var Z));;
is_true (All (Not (And (Var Z, Not (Var Z)))));;
is_true (All (All (And (Var (S Z), Var Z))));;
