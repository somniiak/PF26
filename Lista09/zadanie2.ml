type empty = |

type _ fin_type =
  | Unit   : unit fin_type
  | Bool   : bool fin_type
  | Pair   : 'a fin_type * 'b fin_type -> ('a * 'b) fin_type
  | Empty  : empty fin_type
  | Either : 'a fin_type * 'b fin_type -> ('a, 'b) Either.t fin_type

let rec all_values : type a. a fin_type -> a Seq.t =
  fun t ->
    match t with
    | Unit -> Seq.return ()
    | Bool -> List.to_seq [true; false]
    | Pair(l, r) ->
      Seq.flat_map (fun x ->
        Seq.map (fun y -> (x, y)) (all_values r)) (all_values l)
    | Empty -> Seq.empty
    | Either (ta, tb) ->
      Seq.append
        (Seq.map (fun x -> Either.Left x) (all_values ta))
        (Seq.map (fun x -> Either.Right x) (all_values tb))
