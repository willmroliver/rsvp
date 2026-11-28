module Lists = Proof.Lists

module Error = struct
  type reason = Missing | Duplicate | Unexpected | Invalid of string
  type t = { field : string; reason : reason }
  type errors = t Lists.non_empty

  let one field reason = Lists.singleton { field; reason }

  let reason_to_string = function
    | Missing -> "missing"
    | Duplicate -> "given more than once"
    | Unexpected -> "unexpected"
    | Invalid m -> m

  let to_string { field; reason } = field ^ ": " ^ reason_to_string reason

  let errors_to_string es =
    String.concat ", " @@ List.map to_string @@ Lists.to_list es

  let for_field (es : errors) name =
    List.find_map
      (fun e -> if e.field = name then Some e.reason else None)
      (Lists.to_list es)
end

module Decode = struct
  let ( let+ ) r f = Result.map f r

  let ( and+ ) a b =
    match (a, b) with
    | Ok a, Ok b -> Ok (a, b)
    | Error e, Ok _ | Ok _, Error e -> Error e
    | Error e, Error f -> Error (Lists.append e f)

  let rec all = function
    | [] -> Ok []
    | r :: rs ->
        let+ v = r and+ vs = all rs in
        v :: vs

  let every (rs : _ Lists.non_empty) =
    let+ head = rs.head and+ tail = all rs.tail in
    Lists.make head tail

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
end

module Listing = struct
  open Core.Common.Listing

  let param fields name of_int default =
    match Decode.values fields name with
    | [] -> Ok default
    | [ v ] ->
        Option.bind (int_of_string_opt v) of_int
        |> Option.to_result
             ~none:(Error.one name (Invalid ("out of range: " ^ v)))
    | _ -> Error (Error.one name Duplicate)

  let decode fields =
    let open Decode in
    let+ () = only [ "from"; "size" ] fields
    and+ off = param fields "from" Offset.of_int default.off
    and+ lim = param fields "size" Limit.of_int default.lim in
    { off; lim }

  let encode { off; lim } =
    [
      ("from", string_of_int @@ Offset.to_int off);
      ("size", string_of_int @@ Limit.to_int lim);
    ]
end
