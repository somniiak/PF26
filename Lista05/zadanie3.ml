type 'a my_lazy = (unit -> 'a, 'a) Either.t ref

let from_fun (f : unit -> 'a) = ref (Either.Left f)

let force (x : 'a my_lazy) =
  match !x with
  | Right v -> v
  | Left  f -> let v = f () in x := Right v; v

(* Leniwe drzewo binarne: nieskończone / bez liści *)
type 'a lazy_tree =
  Node of ('a lazy_tree) my_lazy * 'a * ('a lazy_tree) my_lazy

let rec build_tree (a, b) (c, d) =
  let m = (a + c, b + d) in
  Node(
    from_fun (fun () -> build_tree (a, b) m),
    m,
    from_fun (fun () -> build_tree m (c, d))
  )

(* let rec level_values n (Node (l, v, r)) =
  if n = 0 then []
  else v :: (level_values (n-1) (force l) @ level_values (n-1) (force r))
 *)
