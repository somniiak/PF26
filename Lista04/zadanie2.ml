(*
(left, right):
left - elementy na lewo od kursora, odwrócone (najbliższy kursorowi jest pierwszy)
right - elementy od kursora w prawo
*)

type 'a zlist = 'a list * 'a list

(* utworzenie nowej listy z kursorem ustawionym na początek *)
let of_list (lst : 'a list) : 'a zlist = ([], lst)

(* konwersja do zwykłych list, zapominająca o pozycji kursora *)
let to_list ((left, right) : 'a zlist) : 'a list = List.rev_append left right

(* pierwszy element za kursorem (lub None jeśli kursor jest na końcu) *)
let elem ((_, right) : 'a zlist) : 'a option =
  match right with
  | [] -> None
  | x :: _ -> Some(x)

(* przesunięcie kursora w lewo *)
let move_left ((left, right) : 'a zlist) : 'a zlist =
  match left with
  | [] -> ([], right)
  | x :: left' ->
    (left', x :: right)

(* przesunięcie kursora w prawo *)
let move_right ((left, right) : 'a zlist) : 'a zlist =
  match right with
  | [] -> (left, [])
  | x :: right' ->
    (x :: left, right')

(* wstawienie nowego elementu i przesunięcie kursora za ten element *)
let insert (x : 'a) ((left, right) : 'a zlist) : 'a zlist =
  (x :: left, right)

(* usunięcie elementu przed kursorem *)
let remove ((left, right) : 'a zlist) : 'a zlist =
  match left with
  | [] -> ([], right)
  | _ :: left' -> (left', right)
