type ('a, 'b) format = (string -> 'b) -> string -> 'a

(* stała napisowa (nie oczekuje żadnego parametru) *)
let lit (s : string) : ('a, 'a) format =
  fun k acc -> k (acc ^ s)

(* liczba typu int *)
let int : (int -> 'a, 'a) format =
  fun k acc n -> k (acc ^ string_of_int n)

(* napis typu string *)
let str : (string -> 'a, 'a) format =
  fun k acc s -> k (acc ^ s)

(* konkatenacja dyrektyw formatujących *)
let ( ^^ ) (f : ('a, 'b) format) (g : ('b, 'c) format) : ('a, 'c) format =
  fun k -> f (g k)

let ksprintf (fmt : ('a, 'b) format) (k : string -> 'b) : 'a =
  fmt k ""

let sprintf (fmt : ('a, string) format) : 'a =
  ksprintf fmt (fun s -> s)

let ala_fun = sprintf (lit "Ala ma " ^^ int ^^ lit " kot" ^^ str ^^ lit ".")
let ala_apply = ala_fun 5 "a"