(* Kombinator punktu stałego *)
let rec fix f x = f (fix f) x

(* kombinator z parametrem oznaczającym maksymalną głębokość rekursji *)
let rec fix_with_limit (n : int) (f: (('a -> 'b) -> 'a -> 'b)) (x : 'a) : 'b =
  if n > 0 then
    f (fix_with_limit (n - 1) f) x
  else
    failwith "osiągnięto maksymalną głębokość rekursji"

(* kombinator implementujący spamiętywanie *)
let fix_memo (f: (('a -> 'b) -> 'a -> 'b)) : 'a -> 'b =
  let tbl = Hashtbl.create (-1) in
  let rec fix x =
    match Hashtbl.find_opt tbl x with
    | Some v -> v
    | None ->
      let v = f fix x in
      Hashtbl.replace tbl x v;
      v
  in fix

let fib_f fib n =
  if n <= 1 then n
  else fib (n-1) + fib (n-2)

let fib_fix = fix fib_f

let fib_with_limit depth = fix_with_limit depth fib_f

let fib_memo = fix_memo fib_f
