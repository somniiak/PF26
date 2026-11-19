(* Kombinator punktu stałego *)
let rec fix f x = f (fix f) x

(* Typ rekurencyjny *)
type ('a, 'b) self =
  Roll of (('a, 'b) self -> 'a -> 'b)

let unroll (Roll g) = g

let fix_typ (f : ('a -> 'b) -> 'a -> 'b) : 'a -> 'b =
  let g w = fun x -> f (fun y -> unroll w w y) x in g (Roll g)

(* Mutowalny stan *)
let fix_mut (f : ('a -> 'b) -> 'a -> 'b) : 'a -> 'b =
  let r = ref (fun _ -> failwith "not initialized") in
  let g x = f !r x in r := g; g

let fib_f fib n =
  if n <= 1 then n
  else fib (n-1) + fib (n-2)

let fib_typ = fix_typ fib_f

let fib_mut = fix_mut fib_f
