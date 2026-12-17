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

type 'a focus = { before : 'a list; here : 'a; after : 'a list }

let first { head; tail } = { before = []; here = head; after = tail }

let last { head; tail } =
  List.fold_left
    (fun z x -> { before = z.here :: z.before; here = x; after = [] })
    { before = []; here = head; after = [] }
    tail

let here z = z.here
let set here z = { z with here }

let next = function
  | { after = []; _ } -> None
  | { before; here; after = x :: after } ->
      Some { before = here :: before; here = x; after }

let previous = function
  | { before = []; _ } -> None
  | { before = x :: before; here; after } ->
      Some { before; here = x; after = here :: after }

let all { before; here; after } =
  List.fold_left (fun l x -> make x (to_list l)) (make here after) before
