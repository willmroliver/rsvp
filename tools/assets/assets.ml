let fail fmt =
  Printf.ksprintf
    (fun m ->
      prerr_endline m;
      exit 1)
    fmt

let read path =
  (Filename.basename path, In_channel.with_open_bin path In_channel.input_all)

let rec unique = function
  | [] -> ()
  | (name, _) :: rest ->
      if List.mem_assoc name rest then fail "asset %S is defined twice" name;
      unique rest

let () =
  match Array.to_list Sys.argv with
  | _ :: paths ->
      let files =
        List.sort
          (fun (a, _) (b, _) -> String.compare a b)
          (List.map read paths)
      in
      unique files;
      Printf.printf "let digest = %S\n"
        (Digest.to_hex
           (Digest.string
              (String.concat ""
                 (List.concat_map (fun (name, body) -> [ name; body ]) files))));
      Printf.printf "let files = [ %s ]\n"
        (String.concat "; "
           (List.map
              (fun (name, body) -> Printf.sprintf "(%S, %S)" name body)
              files))
  | _ -> fail "usage: assets FILE..."
