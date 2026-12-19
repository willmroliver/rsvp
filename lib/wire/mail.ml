open Platform.Encoding
open Field
open GADT
open Domain.Mail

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

let expr_codec (leaf : ('a, string, string) Codec.t) =
  let ( let* ) = Result.bind in
  let rec encode e =
    let node tag payload =
      tag ^ string_of_int (String.length payload) ^ ":" ^ payload
    in
    match e with
    | Divider -> node "d" ""
    | Invite -> node "i" ""
    | Replies -> node "a" ""
    | Text t -> node "t" (leaf.encode t)
    | Header (level, t) -> node "h" (level_codec.encode level ^ leaf.encode t)
    | Event id -> node "e" (Event.id_codec.encode id)
    | Row l -> node "r" (String.concat "" (List.map encode (Lists.to_list l)))
    | Col l -> node "c" (String.concat "" (List.map encode (Lists.to_list l)))
  in
  let length digits =
    match int_of_string_opt digits with
    | Some n when n >= 0 && string_of_int n = digits -> Ok n
    | _ -> Error ("not a length: " ^ digits)
  in
  let rec node s =
    let tag, s = String.cut_first 1 s in
    let* i =
      Option.to_result ~none:("no length: " ^ s) (String.find_first ~sub:":" s)
    in
    let* n = length (String.sub s 0 i) in
    let* () =
      if n <= String.length s - (i + 1) then Ok () else Error ("too short: " ^ s)
    in
    let payload = String.sub s (i + 1) n in
    let* e =
      match (tag, payload) with
      | "d", "" -> Ok Divider
      | "i", "" -> Ok Invite
      | "a", "" -> Ok Replies
      | "t", p -> Result.map (fun t -> Text t) (leaf.decode p)
      | "h", p ->
          let level, p = String.cut_first 1 p in
          let* level = level_codec.decode level in
          Result.map (fun t -> Header (level, t)) (leaf.decode p)
      | "e", p -> Result.map (fun id -> Event id) (Event.id_codec.decode p)
      | "r", p -> Result.map (fun l -> Row l) (some p)
      | "c", p -> Result.map (fun l -> Col l) (some p)
      | tag, _ -> Error ("not a node: " ^ tag)
    in
    Ok (e, String.drop_first (i + 1 + n) s)
  and nodes s =
    match s with
    | "" -> Ok []
    | s ->
        let* e, rest = node s in
        Result.map (List.cons e) (nodes rest)
  and some s =
    let* l = nodes s in
    Option.to_result ~none:"no parts" (Lists.of_list l)
  in
  let decode s =
    let* e, rest = node s in
    match rest with "" -> Ok e | rest -> Error ("after the mail: " ^ rest)
  in
  Codec.{ encode; decode }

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
