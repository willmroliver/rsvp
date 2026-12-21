let fresh ~digits =
  let bound = List.fold_left ( * ) 1 (List.init digits (Fun.const 10)) in
  let n =
    String.fold_left (fun n c -> (n * 256) + Char.code c) 0 (Dream.random 4)
  in
  Printf.sprintf "%0*d" digits (n mod bound)
