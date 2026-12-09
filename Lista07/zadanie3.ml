module IdMonad : sig
  type 'a t = 'a
  val return : 'a -> 'a t
  val bind : 'a t -> ('a -> 'b t) -> 'b t
end = struct
  type 'a t = 'a
  
  let return x = x
  let bind m f = f m
end

module DelayMonad : sig
  type 'a t = unit -> 'a
  val return : 'a -> 'a t
  val bind : 'a t -> ('a -> 'b t) -> 'b t
end = struct
  type 'a t = unit -> 'a
  let return x = fun () -> x
  let bind m f = fun () -> (f (m ())) ()
end