let ident = String.map (function '-' -> '_' | c -> c)

let fail fmt =
  Printf.ksprintf
    (fun m ->
      prerr_endline m;
      exit 1)
    fmt

let rec uncomment s =
  match String.index_opt s '/' with
  | Some i when i + 1 < String.length s && s.[i + 1] = '*' ->
      let rest = String.sub s (i + 2) (String.length s - i - 2) in
      let rec close j =
        if j + 1 >= String.length rest then fail "unclosed comment"
        else if rest.[j] = '*' && rest.[j + 1] = '/' then j + 2
        else close (j + 1)
      in
      let j = close 0 in
      String.sub s 0 i ^ uncomment (String.sub rest j (String.length rest - j))
  | Some i ->
      String.sub s 0 (i + 1)
      ^ uncomment (String.sub s (i + 1) (String.length s - i - 1))
  | None -> s

let rec close css depth i =
  if i >= String.length css then fail "unbalanced braces"
  else
    match css.[i] with
    | '{' -> close css (depth + 1) (i + 1)
    | '}' when depth = 1 -> i + 1
    | '}' -> close css (depth - 1) (i + 1)
    | _ -> close css depth (i + 1)

let rec rules css i =
  match String.index_from_opt css i '{' with
  | None when String.trim (String.sub css i (String.length css - i)) = "" -> []
  | None -> fail "text after the last rule"
  | Some start ->
      let stop = close css 0 start in
      ( String.trim (String.sub css i (start - i)),
        String.trim (String.sub css i (stop - i)) )
      :: rules css stop

let valid =
  String.for_all (function 'a' .. 'z' | '0' .. '9' | '-' -> true | _ -> false)

let classes file =
  let base = Filename.remove_extension (Filename.basename file) in
  let css = uncomment (In_channel.with_open_bin file In_channel.input_all) in
  List.map
    (fun (selector, rule) ->
      match String.split_on_char '.' selector with
      | [ ""; name ]
        when valid name
             && (name = base || String.starts_with ~prefix:(base ^ "-") name) ->
          (name, rule ^ "\n")
      | _ -> fail "%s: %S is not .%s or .%s-<part>" file selector base base)
    (rules css 0)

let rec unique = function
  | [] -> ()
  | (name, _) :: rest ->
      if List.mem_assoc name rest then fail "class %S is defined twice" name;
      unique rest

let embed header files =
  let all = List.concat_map classes files in
  unique all;
  print_string header;
  List.iter
    (fun (name, css) ->
      Printf.printf "let %s = { name = %S; css = {css|%s|css} }\n" (ident name)
        name css)
    all;
  List.map (fun (name, _) -> ident name) all

let () =
  match Array.to_list Sys.argv with
  | _ :: arg :: files when String.starts_with ~prefix:"base=" arg ->
      let base = String.sub arg 5 (String.length arg - 5) in
      Printf.printf "let all = %s.all @ [ %s ]\n" base
        (String.concat "; " (embed ("include " ^ base ^ "\n") files))
  | _ :: files ->
      Printf.printf "let all = [ %s ]\n"
        (String.concat "; "
           (embed
              "type t = { name : string; css : string }\n\
               let name t = t.name\n\
               let cls t = Tyxml.Html.a_class [ t.name ]\n\
               let sheet ts = String.concat \"\\n\" (List.map (fun t -> t.css) \
               ts)\n"
              files))
  | _ -> fail "usage: embed [base=MODULE] FILE.css..."
