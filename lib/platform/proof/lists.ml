type 'a non_empty = { head : 'a; tail : 'a list }

let make head tail = { head; tail }
let singleton head = make head []
let of_list = function [] -> None | head :: tail -> Some (make head tail)
let to_list { head; tail } = head :: tail
let length { tail; _ } = 1 + List.length tail
let append a b = make a.head (a.tail @ to_list b)
let map f { head; tail } = make (f head) (List.map f tail)

let concat_map f { head; tail } =
  List.fold_left (fun acc x -> append acc (f x)) (f head) tail

let rec group key = function
  | [] -> []
  | x :: rest ->
      let same, others = List.partition (fun y -> key y = key x) rest in
      make x same :: group key others
