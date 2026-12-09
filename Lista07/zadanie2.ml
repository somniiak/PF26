module type RandomMonad = sig
  type 'a t
  val return : 'a -> 'a t
  val bind : 'a t -> ('a -> 'b t) -> 'b t
  val random : int t
end

module RS : sig include RandomMonad val run : int -> 'a t -> 'a end = struct
  type 'a t = int -> 'a * int

  let return x =
    (fun seed -> (x, seed))

  let bind m f =
    fun seed ->
      let (x, seed') = m seed in
      f x seed'

  let random =
    fun a ->
      let b = 16807 * (a mod 127773) - 2836 * (a / 127773) in
      let a' = if b > 0 then b else b + 2147483647 in
      (a', a')

  let run seed m = fst (m seed)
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