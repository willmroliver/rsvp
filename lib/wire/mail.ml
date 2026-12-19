open Platform.Encoding
open Field
open GADT
open Domain.Mail

let sep = ":"
let len s = String.length s |> string_of_int

let hook_codec =
  Codec.enum ~all:hooks (function Invited -> "invited" | Replied -> "replied")

let level_codec =
  Codec.enum ~all:levels (function
    | H1 -> "1"
    | H2 -> "2"
    | H3 -> "3"
    | H4 -> "4"
    | H5 -> "5"
    | H6 -> "6")

let rec expr_encode (leaf : ('a, string, string) Codec.t) (e : 'a expr) : string
    =
  let code = function
    | Divider -> "d"
    | Text t -> "t" ^ len (leaf.encode t)
    | Header (level, t) ->
        "h" ^ level_codec.encode level ^ sep ^ len (leaf.encode t)
    | Event id -> "e" ^ Event.id_codec.encode id
    | Invite -> "i"
    | Replies -> "a"
    | Row l -> "r" ^ (Lists.length l |> string_of_int)
    | Col l -> "c" ^ (Lists.length l |> string_of_int)
  in

  let inner = function
    | Divider -> ""
    | Text t -> sep ^ leaf.encode t
    | Header (_, t) -> sep ^ leaf.encode t
    | Event _ -> ""
    | Invite -> ""
    | Replies -> ""
    | Row l | Col l ->
        List.map
          (fun expr ->
            let s = expr_encode leaf expr in
            (string_of_int @@ String.length s) ^ s)
          (Lists.to_list l)
        |> String.concat ""
        |> fun s -> sep ^ s
  in

  "<" ^ code e ^ inner e ^ ">"

let rec expr_decode (leaf : ('a, string, string) Codec.t) (s : string) :
    ('a expr, string) result =
  let bind_result f r = Result.bind r f in

  let length (s : string) : int option =
    match int_of_string_opt s with
    | Some n when n >= 0 && string_of_int n = s -> Some n
    | _ -> None
  in

  let text (s : string) : ('a expr, string) result =
    String.find_first ~sub:sep s
    |> Option.to_result ~none:("text: sep not found: " ^ s)
    |> bind_result (fun i ->
        String.sub s 0 i |> length
        |> Option.to_result ~none:("text: invalid int: " ^ s)
        |> Result.map (fun n -> (i + 1, n)))
    |> bind_result (fun (i, n) ->
        if n <> String.length s - i then Error ("text: wrong length: " ^ s)
        else Ok (String.sub s i n))
    |> bind_result (fun s ->
        leaf.decode s
        |> Result.map_error (fun e -> "text: " ^ e)
        |> Result.map (fun t -> Domain.Mail.Text t))
  in

  let header (s : string) : ('a expr, string) result =
    String.find_first ~sub:sep s
    |> Option.to_result ~none:("header: sep not found: " ^ s)
    |> bind_result (fun i ->
        String.find_first ~sub:sep ~start:(i + 1) s
        |> Option.to_result ~none:("header: sep not found: " ^ s)
        |> Result.map (fun j -> (i, j)))
    |> bind_result (fun (i, j) ->
        Option.product
          (String.sub s 0 i |> level_codec.decode |> Result.to_option)
          (String.sub s (i + 1) (j - (i + 1)) |> length)
        |> Option.to_result ~none:("header: invalid level or length: " ^ s)
        |> bind_result (fun (level, size) ->
            if size <> String.length s - (j + 1) then
              Error ("header: wrong length: " ^ s)
            else
              leaf.decode @@ String.sub s (j + 1) size
              |> Result.map_error (fun e -> "header: " ^ e)
              |> Result.map (fun t -> Domain.Mail.Header (level, t))))
  in

  let event (s : string) : ('a expr, string) result =
    Event.id_codec.decode s |> Result.map (fun id -> Domain.Mail.Event id)
  in

  let rec elements (rem : int) (s : string) : ('a expr list, string) result =
    if rem = 0 then if s = "" then Ok [] else Error ("elements: malformed: " ^ s)
    else
      String.find_first ~sub:"<" s
      |> Option.to_result ~none:("element: sep not found: " ^ s)
      |> bind_result (fun i ->
          String.sub s 0 i |> length
          |> Option.to_result ~none:("element: invalid int: " ^ s)
          |> bind_result (fun n ->
              if n > String.length s - i then Error ("element: too short: " ^ s)
              else
                Result.product
                  (expr_decode leaf @@ String.sub s i n)
                  (elements (rem - 1) (String.drop_first (n + i) s))
                |> Result.map (fun (h, t) -> h :: t)))
  in

  let list (s : string) : ('a expr Lists.non_empty, string) result =
    String.find_first ~sub:sep s
    |> Option.to_result ~none:("row: sep not found: " ^ s)
    |> bind_result (fun i ->
        String.sub s 0 i |> length
        |> Option.to_result ~none:("row: invalid int: " ^ s)
        |> bind_result (fun n -> elements n @@ String.drop_first (i + 1) s))
    |> bind_result (fun l ->
        Lists.of_list l |> Option.to_result ~none:("row: empty: " ^ s))
  in

  if String.length s < 3 then Result.error s
  else
    let b, s = String.cut_first 1 s in
    let s, e = String.cut_last 1 s in
    if b <> "<" || e <> ">" then Result.error ("expr: bad delims: " ^ b ^ s ^ e)
    else
      match String.cut_first 1 s with
      | "d", "" -> Ok Divider
      | "t", s -> text s
      | "h", s -> header s
      | "e", s -> event s
      | "i", "" -> Ok Invite
      | "a", "" -> Ok Replies
      | "c", s -> list s |> Result.map (fun l -> Col l)
      | "r", s -> list s |> Result.map (fun l -> Row l)
      | _ -> Error "not supported"

let expr_codec leaf =
  Codec.{ encode = expr_encode leaf; decode = expr_decode leaf }

let content_codec = expr_codec (optional Localised.id_codec)

module Model =
  Make
    (struct
      include Domain.Mail

      type 'id t = Language.t * ('id, Domain.Localised.id option) Domain.Mail.t
    end)
    (struct
      let name : type a. a field -> string = function
        | Subject -> "subject"
        | Content -> "content"

      let wire : type a. a field -> a wire = function
        | Subject -> One Domain.Text.codec
        | Content -> One content_codec
    end)

let action = "action"
let hook = "hook"

let path_codec =
  Codec.
    {
      encode = (fun path -> String.concat "-" (List.map string_of_int path));
      decode =
        (fun s ->
          List.fold_right
            (fun part found ->
              match (int_of_string_opt part, found) with
              | Some n, Ok path when n >= 0 && string_of_int n = part ->
                  Ok (n :: path)
              | _ -> Error ("not a path: " ^ s))
            (match s with "" -> [] | s -> String.split_on_char '-' s)
            (Ok []));
    }

let named prefix path = prefix ^ "-" ^ path_codec.encode path
let text_name = named "text"
let level_name = named "level"
let blank = Text (None, "")

let blanks events =
  [
    blank;
    Header (H2, (None, ""));
    Divider;
    Invite;
    Replies;
    Row (Lists.singleton blank);
    Col (Lists.singleton blank);
  ]
  @ List.map (fun e -> Event e) events

let blank_codec events =
  Codec.enum ~all:(blanks events) (function
    | Text _ -> "text"
    | Header _ -> "header"
    | Divider -> "divider"
    | Invite -> "invite"
    | Replies -> "replies"
    | Row _ -> "row"
    | Col _ -> "column"
    | Event e -> "event-" ^ Event.id_codec.encode e)

let edit_codec events =
  let blank = blank_codec events in
  Codec.
    {
      encode =
        (function
        | Add (path, node) ->
            "add:" ^ path_codec.encode path ^ ":" ^ blank.encode node
        | Remove path -> "remove:" ^ path_codec.encode path
        | Up path -> "up:" ^ path_codec.encode path
        | Down path -> "down:" ^ path_codec.encode path);
      decode =
        (fun s ->
          match String.split_on_char ':' s with
          | [ "add"; path; node ] ->
              Result.bind (path_codec.decode path) (fun path ->
                  Result.map (fun node -> Add (path, node)) (blank.decode node))
          | [ "remove"; path ] ->
              Result.map (fun path -> Remove path) (path_codec.decode path)
          | [ "up"; path ] ->
              Result.map (fun path -> Up path) (path_codec.decode path)
          | [ "down"; path ] ->
              Result.map (fun path -> Down path) (path_codec.decode path)
          | _ -> Error ("not an edit: " ^ s));
    }

let edit events fields =
  one ~missing:"" (optional (edit_codec events)) fields action

let chosen fields = one hook_codec fields hook

let rec fill (leaf : ('t, string, string) Codec.t) make fields path = function
  | Divider -> Ok Divider
  | Text id ->
      Result.map (fun t -> Text (make id t)) (one leaf fields (text_name path))
  | Header (_, id) ->
      let open Decode in
      let+ level = one level_codec fields (level_name path)
      and+ t = one leaf fields (text_name path) in
      Header (level, make id t)
  | Event e -> Ok (Event e)
  | Invite -> Ok Invite
  | Replies -> Ok Replies
  | Row l -> Result.map (fun l -> Row l) (children leaf make fields path l)
  | Col l -> Result.map (fun l -> Col l) (children leaf make fields path l)

and children leaf make fields path (l : _ Lists.non_empty) =
  let open Decode in
  let+ head = fill leaf make fields (path @ [ 0 ]) l.head
  and+ tail =
    all
      (List.mapi (fun i e -> fill leaf make fields (path @ [ i + 1 ]) e) l.tail)
  in
  Lists.make head tail

let draft fields =
  Result.bind
    (Model.field fields Content)
    (fill Codec.identity (fun id s -> (id, s)) fields [])

let parse language fields =
  let open Decode in
  let+ subject = Model.field fields Subject
  and+ content =
    Result.bind
      (Model.field fields Content)
      (fill Domain.Text.codec
         (fun id text ->
           ({ id; text = Domain.Localised.make language text }
             : (_, _) Domain.Localised.text))
         fields [])
  in
  ({ id = (); subject = Domain.Localised.make language subject; content }
    : (draft, Domain.Localised.id option) t)

let rec inputs path = function
  | Text (_, s) -> [ (text_name path, s) ]
  | Header (level, (_, s)) ->
      [ (level_name path, level_codec.encode level); (text_name path, s) ]
  | Row l | Col l ->
      List.concat
        (List.mapi (fun i e -> inputs (path @ [ i ]) e) (Lists.to_list l))
  | Divider | Event _ | Invite | Replies -> []

let encode subject tree =
  (Model.name Subject, subject)
  :: (Model.name Content, content_codec.encode (map fst tree))
  :: inputs [] tree

let editing language (m : (_, Domain.Localised.id) t) =
  map
    (fun (t : (_, _) Domain.Localised.text) ->
      (Some t.id, Domain.Text.local language t.text))
    m.content

let audience_name = "audience"
let guest = "guest"

let audience_codec =
  Codec.
    {
      encode =
        (function
        | Everyone -> ("everyone", None)
        | Invitees e -> ("invited", Some e)
        | Responded (e, response) ->
            (Event.response_codec.encode response, Some e)
        | Unreplied e -> ("unreplied", Some e));
      decode =
        (function
        | "everyone", None -> Ok Everyone
        | "invited", Some e -> Ok (Invitees e)
        | "unreplied", Some e -> Ok (Unreplied e)
        | kind, Some e ->
            Result.map
              (fun response -> Responded (e, response))
              (Event.response_codec.decode kind)
        | kind, None -> Error ("no event for " ^ kind));
    }

let audience fields =
  let open Decode in
  Result.join
    (let+ kind = one ~missing:"everyone" Codec.identity fields audience_name
     and+ event =
       one ~missing:"" (optional Event.id_codec) fields Selection.Name.event
     in
     Result.map_error
       (fun e -> Error.one audience_name (Invalid e))
       (audience_codec.decode (kind, event)))

let audience_query a =
  let kind, event = audience_codec.encode a in
  (audience_name, kind)
  :: Option.to_list
       (Option.map
          (fun e -> (Selection.Name.event, Event.id_codec.encode e))
          event)

let guests fields =
  (many User.id_codec).decode (Decode.values fields guest)
  |> Result.map_error (fun m -> Error.one guest (Invalid m))
