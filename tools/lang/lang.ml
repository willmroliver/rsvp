let fail fmt =
  Printf.ksprintf
    (fun m ->
      prerr_endline m;
      exit 1)
    fmt

type part =
  | Text of string
  | Arg of string
  | Number of string
  | Plural of string * (string * part list) list
  | Count

let rec parts s i stop =
  let rec text j =
    if
      j >= String.length s || s.[j] = '{' || s.[j] = '}' || (stop && s.[j] = '#')
    then j
    else text (j + 1)
  in
  if i >= String.length s || s.[i] = '}' then ([], i)
  else if stop && s.[i] = '#' then
    let rest, k = parts s (i + 1) stop in
    (Count :: rest, k)
  else if s.[i] = '{' then
    let close = String.index_from s i '}' in
    let inner = String.sub s (i + 1) (close - i - 1) in
    match List.map String.trim (String.split_on_char ',' inner) with
    | [ name ] ->
        let rest, k = parts s (close + 1) stop in
        (Arg name :: rest, k)
    | [ name; "number" ] ->
        let rest, k = parts s (close + 1) stop in
        (Number name :: rest, k)
    | name :: "plural" :: _ ->
        let start = String.index_from s i ',' in
        let start = String.index_from s (start + 1) ',' + 1 in
        let cases, k = branches s start in
        let rest, k = parts s (k + 1) stop in
        (Plural (name, cases) :: rest, k)
    | _ -> fail "unsupported placeholder {%s} in %S" inner s
  else
    let j = text i in
    let rest, k = parts s j stop in
    (Text (String.sub s i (j - i)) :: rest, k)

and branches s i =
  let i = skip s i in
  if s.[i] = '}' then ([], i)
  else
    let brace = String.index_from s i '{' in
    let case = String.trim (String.sub s i (brace - i)) in
    let body, k = parts s (brace + 1) true in
    let rest, k = branches s (k + 1) in
    ((case, body) :: rest, k)

and skip s i = if s.[i] = ' ' then skip s (i + 1) else i

let message key s =
  if String.contains s '\'' && (String.contains s '{' || String.contains s '}')
  then fail "%s: quoting with ' is not supported" key;
  fst (parts s 0 false)

let rec args = function
  | [] -> []
  | Text _ :: rest | Count :: rest -> args rest
  | Arg n :: rest -> (n, "string") :: args rest
  | Number n :: rest -> (n, "int") :: args rest
  | Plural (n, cases) :: rest ->
      ((n, "int") :: List.concat_map (fun (_, body) -> args body) cases)
      @ args rest

let signature parts = List.sort_uniq compare (args parts)

let rec expr count parts =
  "String.concat \"\" ["
  ^ String.concat "; "
      (List.map
         (function
           | Text t -> Printf.sprintf "%S" t
           | Arg n -> n
           | Number n -> "string_of_int " ^ n
           | Count -> "string_of_int " ^ count
           | Plural (n, cases) ->
               let case (c, body) =
                 let pattern =
                   match c with
                   | "one" -> "1"
                   | "other" -> "_"
                   | c when c.[0] = '=' -> String.sub c 1 (String.length c - 1)
                   | c -> fail "unsupported plural case %s" c
                 in
                 Printf.sprintf "| %s -> %s" pattern (expr n body)
               in
               let exact, other =
                 List.partition (fun (c, _) -> c <> "other") cases
               in
               Printf.sprintf "(match %s with %s)" n
                 (String.concat " " (List.map case (exact @ other))))
         parts)
  ^ "]"

let value parts =
  match (signature parts, parts) with
  | [], [ Text t ] -> Printf.sprintf "%S" t
  | [], _ -> expr "" parts
  | sig_, _ ->
      Printf.sprintf "(fun %s -> %s)"
        (String.concat " " (List.map (fun (n, _) -> "~" ^ n) sig_))
        (expr "" parts)

let typ parts =
  String.concat ""
    (List.map (fun (n, t) -> Printf.sprintf "%s:%s -> " n t) (signature parts))
  ^ "string"

type entry = Message of string | Group of (string * string) list

let read path =
  let strings key = function
    | `String s -> s
    | _ -> fail "%s: %s is not a string" path key
  in
  match Yojson.Safe.from_file path with
  | `Assoc fields ->
      List.map
        (fun (key, v) ->
          match v with
          | `Assoc group ->
              (key, Group (List.map (fun (k, v) -> (k, strings k v)) group))
          | v -> (key, Message (strings key v)))
        fields
  | _ -> fail "%s: expected an object" path

let tag path = Filename.remove_extension (Filename.basename path)
let name_key = "this_language"

let constructor tag =
  String.capitalize_ascii
    (String.lowercase_ascii (String.map (function '-' -> '_' | c -> c) tag))

let flatten entries =
  List.concat_map
    (function
      | key, Message m -> [ (key, m) ]
      | key, Group g -> List.map (fun (k, m) -> (key ^ "." ^ k, m)) g)
    entries

let agree files =
  match files with
  | [] -> fail "no languages"
  | (first, entries) :: others ->
      let shape entries =
        List.sort compare
          (List.map
             (fun (k, m) -> (k, signature (message k m)))
             (flatten entries))
      in
      let expected = shape entries in
      List.iter
        (fun (path, entries) ->
          let actual = shape entries in
          let missing =
            List.filter (fun e -> not (List.mem e actual)) expected
          in
          let extra = List.filter (fun e -> not (List.mem e expected)) actual in
          if missing <> [] || extra <> [] then
            fail "%s and %s disagree on: %s" first path
              (String.concat ", " (List.map fst (missing @ extra))))
        others

let parse paths =
  let files = List.map (fun p -> (p, read p)) paths in
  agree files;
  files

let language files =
  let tags = List.map (fun (p, _) -> tag p) files in
  Out_channel.with_open_text "language.ml" (fun oc ->
      Printf.fprintf oc "type t = %s\n"
        (String.concat " | " (List.map constructor tags));
      Printf.fprintf oc "let all = [ %s ]\n"
        (String.concat "; " (List.map constructor tags));
      Printf.fprintf oc "let tag = function %s\n"
        (String.concat " "
           (List.map
              (fun t -> Printf.sprintf "| %s -> %S" (constructor t) t)
              tags));
      Printf.fprintf oc
        "let of_tag t = List.find_opt (fun l -> tag l = t) all\n";
      Printf.fprintf oc "let name = function %s\n"
        (String.concat " "
           (List.map
              (fun (path, entries) ->
                match List.assoc_opt name_key entries with
                | Some (Message m) ->
                    Printf.sprintf "| %s -> %S" (constructor (tag path)) m
                | _ -> fail "%s: %s is not a message" path name_key)
              files)))

let lang groups files =
  let tags = List.map (fun (p, _) -> tag p) files in
  let files =
    List.map (fun (p, e) -> (p, List.remove_assoc name_key e)) files
  in
  let group key = Option.value ~default:key (List.assoc_opt key groups) in
  Out_channel.with_open_text "lang.ml" (fun oc ->
      let _, entries = List.hd files in
      List.iter
        (function
          | key, Group g when not (List.mem_assoc key groups) ->
              Printf.fprintf oc "type %s = { %s }\n" key
                (String.concat "; "
                   (List.map (fun (k, m) -> k ^ " : " ^ typ (message k m)) g))
          | _ -> ())
        entries;
      Printf.fprintf oc "type t = { language : Language.t; %s }\n"
        (String.concat "; "
           (List.map
              (function
                | key, Message m -> key ^ " : " ^ typ (message key m)
                | key, Group _ -> key ^ " : " ^ group key)
              entries));
      List.iter
        (fun (path, entries) ->
          Printf.fprintf oc "let %s = { language = Language.%s; %s }\n"
            (String.uncapitalize_ascii (constructor (tag path)))
            (constructor (tag path))
            (String.concat "; "
               (List.map
                  (function
                    | key, Message m -> key ^ " = " ^ value (message key m)
                    | key, Group g ->
                        Printf.sprintf "%s = ({ %s } : %s)" key
                          (String.concat "; "
                             (List.map
                                (fun (k, m) -> k ^ " = " ^ value (message k m))
                                g))
                          (group key))
                  entries)))
        files;
      Printf.fprintf oc "let get = function %s\n"
        (String.concat " "
           (List.map
              (fun t ->
                Printf.sprintf "| Language.%s -> %s" (constructor t)
                  (String.uncapitalize_ascii (constructor t)))
              tags)))

let ident = function
  | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '\'' -> true
  | _ -> false

let occurs ?(whole = false) s sub =
  let n = String.length sub in
  let edge i =
    (not whole) || i < 0 || i = String.length s || not (ident s.[i])
  in
  let rec go i =
    i + n <= String.length s
    && (String.sub s i n = sub
        && edge (i + n)
        && (sub.[0] = '.' || edge (i - 1))
       || go (i + 1))
  in
  go 0

let check json sources =
  let code =
    List.map
      (fun p -> (p, In_channel.with_open_text p In_channel.input_all))
      sources
  in
  let used key =
    key = name_key
    ||
    let name =
      match String.split_on_char '.' key with [ _ ] -> "." ^ key | _ -> key
    in
    List.exists (fun (_, s) -> occurs ~whole:true s name) code
  in
  let unused = List.filter (fun (k, _) -> not (used k)) (flatten (read json)) in
  let literal =
    List.filter
      (fun (_, s) ->
        List.exists
          (fun c -> occurs s ("txt \"" ^ String.make 1 c))
          (List.init 26 (fun i -> Char.chr (65 + i))))
      code
  in
  if unused <> [] then
    fail "unused keys in %s: %s" json (String.concat ", " (List.map fst unused));
  if literal <> [] then
    fail "literal text instead of a Lang key in: %s"
      (String.concat ", " (List.map fst literal))

let () =
  match Array.to_list Sys.argv with
  | _ :: "language" :: paths -> language (parse paths)
  | _ :: "lang" :: rest ->
      let groups, paths =
        List.partition_map
          (fun a ->
            match String.index_opt a '=' with
            | Some i ->
                Either.Left
                  ( String.sub a 0 i,
                    String.sub a (i + 1) (String.length a - i - 1) )
            | None -> Either.Right a)
          rest
      in
      lang groups (parse paths)
  | _ :: "check" :: json :: sources -> check json sources
  | _ ->
      fail
        "usage: lang language FILE.json... | lang lang GROUP=TYPE... \
         FILE.json... | lang check FILE.json SOURCE.ml..."
