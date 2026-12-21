type edit = Remove of int | Up of int | Down of int

let index s =
  match int_of_string_opt s with
  | Some n when n >= 0 && string_of_int n = s -> Ok n
  | _ -> Error ("not a row: " ^ s)

let edit_codec =
  Codec.
    {
      encode =
        (function
        | Remove i -> "remove:" ^ string_of_int i
        | Up i -> "up:" ^ string_of_int i
        | Down i -> "down:" ^ string_of_int i);
      decode =
        (fun s ->
          match String.split_on_char ':' s with
          | [ "remove"; i ] -> Result.map (fun i -> Remove i) (index i)
          | [ "up"; i ] -> Result.map (fun i -> Up i) (index i)
          | [ "down"; i ] -> Result.map (fun i -> Down i) (index i)
          | _ -> Error ("not an edit: " ^ s));
    }

let read ~key ~value fields =
  let keys = Decode.values fields key and values = Decode.values fields value in
  match List.compare_lengths keys values with
  | 0 -> Ok (List.combine keys values)
  | _ -> Error (Error.one value (Invalid "a row without its key"))

let write ~key ~value rows =
  List.concat_map (fun (k, v) -> [ (key, k); (value, v) ]) rows

let nth rows i = if i < 0 then None else List.nth_opt rows i

let swap i j rows =
  match (nth rows i, nth rows j) with
  | Some a, Some b ->
      List.mapi (fun k r -> if k = i then b else if k = j then a else r) rows
  | _ -> rows

let apply change rows =
  match change with
  | Remove i -> List.filteri (fun k _ -> k <> i) rows
  | Up i -> swap (i - 1) i rows
  | Down i -> swap i (i + 1) rows

let edit ~key ~value change fields =
  Result.map
    (fun rows ->
      List.filter (fun (k, _) -> k <> key && k <> value) fields
      @ write ~key ~value
          (List.filter (fun (_, v) -> String.trim v <> "") (apply change rows)))
    (read ~key ~value fields)
