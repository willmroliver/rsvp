let primary s =
  match String.index_opt s '-' with Some i -> String.sub s 0 i | None -> s

let range part =
  match String.split_on_char ';' (String.trim part) with
  | [] -> None
  | tag :: params ->
      let q =
        List.find_map
          (fun p ->
            match String.split_on_char '=' (String.trim p) with
            | [ "q"; v ] -> float_of_string_opt v
            | _ -> None)
          params
      in
      let q = Option.value q ~default:1. in
      if q > 0. then Some (q, String.lowercase_ascii (String.trim tag))
      else None

let language tag all header =
  List.filter_map range (String.split_on_char ',' header)
  |> List.stable_sort (fun (a, _) (b, _) -> Float.compare b a)
  |> List.find_map (fun (_, wanted) ->
      List.find_opt
        (fun l ->
          let t = String.lowercase_ascii (tag l) in
          t = wanted || primary t = primary wanted)
        all)
