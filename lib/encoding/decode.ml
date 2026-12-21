module Lists = Proof.Lists

module Make (E : sig
  type t

  val append : t -> t -> t
end) =
struct
  let ( let* ) = Result.bind
  let ( let+ ) r f = Result.map f r

  let ( and+ ) a b =
    match (a, b) with
    | Ok a, Ok b -> Ok (a, b)
    | Error e, Ok _ | Ok _, Error e -> Error e
    | Error e, Error f -> Error (E.append e f)

  let rec all = function
    | [] -> Ok []
    | r :: rs ->
        let+ v = r and+ vs = all rs in
        v :: vs

  let every (rs : _ Lists.non_empty) =
    let+ head = rs.head and+ tail = all rs.tail in
    Lists.make head tail
end

include Make (struct
  type t = Error.t Lists.non_empty

  let append = Lists.append
end)

let values fields name =
  List.filter_map (fun (k, v) -> if k = name then Some v else None) fields

let only names fields =
  match
    List.filter (fun (k, _) -> not (List.mem k names)) fields
    |> List.map (fun (field, _) -> Error.{ field; reason = Unexpected })
    |> Lists.of_list
  with
  | None -> Ok ()
  | Some es -> Error es
