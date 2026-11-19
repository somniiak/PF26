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

let integers : int dllist =
  let rec left_of q n =
    let rec node = lazy {
      prev = left_of node (n - 1);
      elem = n;
      next = q;
    } in node
  and right_of p n =
    let rec node = lazy {
      prev = p;
      elem = n;
      next = right_of node (n + 1);
    } in node
  in
  let rec zero = lazy {
      prev = left_of zero (-1);
      elem = 0;
      next = right_of zero 1;
    }
  in zero
