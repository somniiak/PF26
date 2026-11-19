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

let rec tree_to_seq (Node(l, v, r)) : (int * int) Seq.t =
  fun () ->
    Seq.Cons(v, Seq.interleave(tree_to_seq (force l)) (tree_to_seq (force r)))

let positive_rationals = tree_to_seq (build_tree (0,1) (1,0))

(*
positive_rationals
|> Seq.take 7
|> Seq.iter (fun (p, q) -> Printf.printf "%d/%d " p q)
*)