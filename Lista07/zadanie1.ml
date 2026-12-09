module type RandomMonad = sig
  type 'a t
  val return : 'a -> 'a t
  val bind : 'a t -> ('a -> 'b t) -> 'b t
  val random : int t
end

module Shuffle (R : RandomMonad) : sig
  val shuffle : 'a list -> 'a list R.t
end = struct
  let rec take_nth n xs =
    match xs with
    | [] -> failwith "Invalid index"
    | hd :: tl ->
      if n = 0 then
        (hd, tl)
      else
        let y, ys = take_nth (n - 1) tl in
        (y, hd :: ys)

  let rec shuffle xs =
    match xs with
    | [] -> R.return []
    | _ ->
      R.bind R.random (fun n ->
        let idx = n mod List.length xs in
        let chosen, rest = take_nth idx xs in

        R.bind (shuffle rest) (fun shuffled ->
          R.return (chosen :: shuffled)
        )
      )
end