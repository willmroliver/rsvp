type 'a io = ('a, Error.t) result Lwt.t

let rec all f = function
  | [] -> Lwt_result.return []
  | x :: xs ->
      Lwt_result.bind (f x) (fun y -> Lwt_result.map (List.cons y) (all f xs))

module type Context = sig
  type db
  type t = { db : db }
end
