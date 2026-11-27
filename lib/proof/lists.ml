type 'a non_empty = { head : 'a; tail : 'a list }

let make head tail = { head; tail }
let singleton head = make head []
let of_list = function [] -> None | head :: tail -> Some (make head tail)
let to_list { head; tail } = head :: tail
let append a b = make a.head (a.tail @ to_list b)
