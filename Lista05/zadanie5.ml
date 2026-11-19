type 'a dllist =
  'a dllist_data lazy_t
and 'a dllist_data = {
  prev : 'a dllist;
  elem : 'a;
  next : 'a dllist;
}

let prev (d : 'a dllist) = (Lazy.force d).prev

let elem (d : 'a dllist) = (Lazy.force d).elem

let next (d : 'a dllist) = (Lazy.force d).next

let rec of_list (xs : 'a list) : 'a dllist =
  match xs with
  | [] -> failwith "empty list"
  | _ ->
    let arr = Array.of_list xs in
    let len = Array.length arr in
    let nodes = Array.make len (lazy (failwith "undefined")) in
    for i = 0 to len - 1 do
      nodes.(i) <- lazy {
        prev = nodes.((i + len - 1) mod len);
        elem = arr.(i);
        next = nodes.((i + len + 1) mod len);
      }
    done;
    nodes.(0)