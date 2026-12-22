open Encoding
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

open Codec.Syntax

let rec expr_encode (text : ('t, string, string) Codec.t) e =
  let part tag contents =
    tag ^ string_of_int (String.length contents) ^ ":" ^ contents
  in
  let parts l =
    String.concat "" (List.map (expr_encode text) (Lists.to_list l))
  in
  match e with
  | Divider -> part "d" ""
  | Invite -> part "i" ""
  | Replies -> part "a" ""
  | Text t -> part "t" (text.encode t)
  | Header (level, t) -> part "h" (level_codec.encode level ^ text.encode t)
  | Event id -> part "e" (Event.id_codec.encode id)
  | Form id -> part "f" (Form.id_codec.encode id)
  | Photo id -> part "p" (Photo.id_codec.encode id)
  | Attachment id -> part "x" (Photo.id_codec.encode id)
  | Album id -> part "g" (Photo.Album.id_codec.encode id)
  | Row l -> part "r" (parts l)
  | Col l -> part "c" (parts l)

let length digits =
  match int_of_string_opt digits with
  | Some n when n >= 0 && string_of_int n = digits -> Ok n
  | _ -> Error ("not a length: " ^ digits)

let part s =
  let tag, s = String.cut_first 1 s in
  let* i =
    Option.to_result ~none:("no length: " ^ s) (String.find_first ~sub:":" s)
  in
  let* n = length (String.sub s 0 i) in
  if n > String.length s - (i + 1) then Error ("too short: " ^ s)
  else Ok (tag, String.sub s (i + 1) n, String.drop_first (i + 1 + n) s)

let rec of_part (text : ('t, string, string) Codec.t) = function
  | "d", "" -> Ok Divider
  | "i", "" -> Ok Invite
  | "a", "" -> Ok Replies
  | "t", contents -> Result.map (fun t -> Text t) (text.decode contents)
  | "h", contents ->
      let level, contents = String.cut_first 1 contents in
      let+ level = level_codec.decode level and+ t = text.decode contents in
      Header (level, t)
  | "e", contents ->
      Result.map (fun id -> Event id) (Event.id_codec.decode contents)
  | "f", contents ->
      Result.map (fun id -> Form id) (Form.id_codec.decode contents)
  | "p", contents ->
      Result.map (fun id -> Photo id) (Photo.id_codec.decode contents)
  | "x", contents ->
      Result.map (fun id -> Attachment id) (Photo.id_codec.decode contents)
  | "g", contents ->
      Result.map (fun id -> Album id) (Photo.Album.id_codec.decode contents)
  | "r", contents -> Result.map (fun l -> Row l) (parts text contents)
  | "c", contents -> Result.map (fun l -> Col l) (parts text contents)
  | tag, _ -> Error ("not a part: " ^ tag)

and parts text s =
  let rec all = function
    | "" -> Ok []
    | s ->
        let* tag, contents, rest = part s in
        let* e = of_part text (tag, contents) in
        Result.map (List.cons e) (all rest)
  in
  let* l = all s in
  Option.to_result ~none:"no parts" (Lists.of_list l)

let expr_decode text s =
  let* tag, contents, rest = part s in
  match rest with
  | "" -> of_part text (tag, contents)
  | rest -> Error ("after the mail: " ^ rest)

let expr_codec text =
  Codec.{ encode = expr_encode text; decode = expr_decode text }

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
        | Subject -> One Text.codec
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

let blanks ~events ~forms ~photos ~albums =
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
  @ List.map (fun f -> Form f) forms
  @ List.map (fun p -> Photo p) photos
  @ List.map (fun p -> Attachment p) photos
  @ List.map (fun a -> Album a) albums

let blank_codec ~events ~forms ~photos ~albums =
  Codec.enum ~all:(blanks ~events ~forms ~photos ~albums) (function
    | Text _ -> "text"
    | Header _ -> "header"
    | Divider -> "divider"
    | Invite -> "invite"
    | Replies -> "replies"
    | Row _ -> "row"
    | Col _ -> "column"
    | Event e -> "event-" ^ Event.id_codec.encode e
    | Form f -> "form-" ^ Form.id_codec.encode f
    | Photo p -> "photo-" ^ Photo.id_codec.encode p
    | Attachment p -> "attachment-" ^ Photo.id_codec.encode p
    | Album a -> "album-" ^ Photo.Album.id_codec.encode a)

let edit_codec ~events ~forms ~photos ~albums =
  let blank = blank_codec ~events ~forms ~photos ~albums in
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
              let+ path = path_codec.decode path
              and+ node = blank.decode node in
              Add (path, node)
          | [ "remove"; path ] ->
              Result.map (fun path -> Remove path) (path_codec.decode path)
          | [ "up"; path ] ->
              Result.map (fun path -> Up path) (path_codec.decode path)
          | [ "down"; path ] ->
              Result.map (fun path -> Down path) (path_codec.decode path)
          | _ -> Error ("not an edit: " ^ s));
    }

let edit ~events ~forms ~photos ~albums fields =
  one ~missing:""
    (optional (edit_codec ~events ~forms ~photos ~albums))
    fields action

let chosen fields = one hook_codec fields hook

let rec fill (text : ('t, string, string) Codec.t) make fields path = function
  | Divider -> Ok Divider
  | Text id ->
      Result.map (fun t -> Text (make id t)) (one text fields (text_name path))
  | Header (_, id) ->
      let open Decode in
      let+ level = one level_codec fields (level_name path)
      and+ t = one text fields (text_name path) in
      Header (level, make id t)
  | Event e -> Ok (Event e)
  | Form f -> Ok (Form f)
  | Photo p -> Ok (Photo p)
  | Attachment p -> Ok (Attachment p)
  | Album a -> Ok (Album a)
  | Invite -> Ok Invite
  | Replies -> Ok Replies
  | Row l -> Result.map (fun l -> Row l) (children text make fields path l)
  | Col l -> Result.map (fun l -> Col l) (children text make fields path l)

and children text make fields path (l : _ Lists.non_empty) =
  let open Decode in
  let+ head = fill text make fields (path @ [ 0 ]) l.head
  and+ tail =
    all
      (List.mapi (fun i e -> fill text make fields (path @ [ i + 1 ]) e) l.tail)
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
      (fill Text.codec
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
  | Divider | Event _ | Form _ | Photo _ | Attachment _ | Album _ | Invite
  | Replies ->
      []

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
        | Everyone -> ("everyone", None, None)
        | Invitees e -> ("invited", Some e, None)
        | Responded (e, response) ->
            (Event.response_codec.encode response, Some e, None)
        | Unreplied e -> ("unreplied", Some e, None)
        | Unanswered f -> ("unanswered", None, Some f));
      decode =
        (function
        | "everyone", None, None -> Ok Everyone
        | "invited", Some e, None -> Ok (Invitees e)
        | "unreplied", Some e, None -> Ok (Unreplied e)
        | "unanswered", None, Some f -> Ok (Unanswered f)
        | kind, Some e, None ->
            Result.map
              (fun response -> Responded (e, response))
              (Event.response_codec.decode kind)
        | kind, _, _ -> Error ("not an audience: " ^ kind));
    }

let audience fields =
  let open Decode in
  Result.join
    (let+ kind = one ~missing:"everyone" Codec.identity fields audience_name
     and+ event =
       one ~missing:"" Selection.event_codec fields Selection.Name.event
     and+ form =
       one ~missing:"" Selection.form_codec fields Selection.Name.form
     in
     Result.map_error
       (fun e -> Error.one audience_name (Invalid e))
       (audience_codec.decode (kind, event, form)))

let audience_query a =
  let kind, event, form = audience_codec.encode a in
  (audience_name, kind)
  :: Option.to_list
       (Option.map
          (fun e -> (Selection.Name.event, Event.id_codec.encode e))
          event)
  @ Option.to_list
      (Option.map (fun f -> (Selection.Name.form, Form.id_codec.encode f)) form)

let guests fields =
  (many User.id_codec).decode (Decode.values fields guest)
  |> Result.map_error (fun m -> Error.one guest (Invalid m))
