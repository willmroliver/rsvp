module Error = struct
  type t = Not_found | Conflict of string | Backend of string

  let to_string = function
    | Not_found -> "not found"
    | Conflict m -> "conflict: " ^ m
    | Backend m -> "backend: " ^ m
end

type 'a io = ('a, Error.t) result Lwt.t

let rec all f = function
  | [] -> Lwt_result.return []
  | x :: xs ->
      Lwt_result.bind (f x) (fun y -> Lwt_result.map (List.cons y) (all f xs))

let rec each f = function
  | [] -> Lwt_result.return ()
  | x :: xs -> Lwt_result.bind (f x) (fun () -> each f xs)

module type Context = sig
  type db
  type t = { db : db }
end

module type Files = sig
  type bucket

  val put : bucket:bucket -> kind:string -> string -> string -> unit io
  val get : bucket:bucket -> string -> string io
  val delete : bucket:bucket -> string -> unit io
end
