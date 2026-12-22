module Lists = Proof.Lists

type id = Id of int
type draft = unit

let id_to_int (Id id) = id

type hook = Invited | Replied

let hooks = [ Invited; Replied ]

type level = H1 | H2 | H3 | H4 | H5 | H6

let levels = [ H1; H2; H3; H4; H5; H6 ]

type 'text expr =
  | Divider
  | Text of 'text
  | Header of level * 'text
  | Event of Event.id
  | Form of Form.id
  | Photo of Photo.id
  | Attachment of Photo.id
  | Album of Photo.Album.id
  | Invite
  | Replies
  | Row of 'text expr Lists.non_empty
  | Col of 'text expr Lists.non_empty

let rec map f = function
  | Divider -> Divider
  | Text t -> Text (f t)
  | Header (level, t) -> Header (level, f t)
  | Event id -> Event id
  | Form id -> Form id
  | Photo id -> Photo id
  | Attachment id -> Attachment id
  | Album id -> Album id
  | Invite -> Invite
  | Replies -> Replies
  | Row l -> Row (Lists.map (map f) l)
  | Col l -> Col (Lists.map (map f) l)

let rec nodes e =
  e
  ::
  (match e with
  | Row l | Col l -> List.concat_map nodes (Lists.to_list l)
  | Divider | Text _ | Header _ | Event _ | Form _ | Photo _ | Attachment _
  | Album _ | Invite | Replies ->
      [])

let texts e =
  List.filter_map
    (function
      | Text t | Header (_, t) -> Some t
      | Divider | Event _ | Form _ | Photo _ | Attachment _ | Album _ | Invite
      | Replies | Row _ | Col _ ->
          None)
    (nodes e)

let events e =
  List.filter_map
    (function
      | Event id -> Some id
      | Divider | Text _ | Header _ | Form _ | Photo _ | Attachment _ | Album _
      | Invite | Replies | Row _ | Col _ ->
          None)
    (nodes e)

let forms e =
  List.filter_map
    (function
      | Form id -> Some id
      | Divider | Text _ | Header _ | Event _ | Photo _ | Attachment _ | Album _
      | Invite | Replies | Row _ | Col _ ->
          None)
    (nodes e)

let photos e =
  List.filter_map
    (function
      | Photo id | Attachment id -> Some id
      | Divider | Text _ | Header _ | Event _ | Form _ | Album _ | Invite
      | Replies | Row _ | Col _ ->
          None)
    (nodes e)

type ('event, 'form, 'photo, 'album) available = {
  events : 'event list;
  forms : 'form list;
  photos : 'photo list;
  albums : 'album list;
}

type ('id, 't) t = {
  id : 'id;
  subject : Text.t Localised.t;
  content : ('t, Text.t) Localised.text expr;
}

type _ field =
  | Subject : Text.t field
  | Content : Localised.id option expr field

type any = Any : _ field -> any

let all = [ Any Subject; Any Content ]

let get : type a. Language.t * (_, Localised.id option) t -> a field -> a =
 fun (language, m) -> function
  | Subject -> Localised.get language m.subject
  | Content -> map (fun (t : (_, _) Localised.text) -> t.id) m.content

let update language (old : (id, Localised.id) t)
    (m : (draft, Localised.id option) t) : (id, Localised.id option) t =
  let stored = texts old.content in
  let edit text previous =
    Localised.update language (Localised.get language text) previous
  in
  {
    id = old.id;
    subject = edit m.subject old.subject;
    content =
      map
        (fun (t : (Localised.id option, Text.t) Localised.text) ->
          match
            Option.bind t.id (fun id ->
                List.find_opt
                  (fun (s : (_, _) Localised.text) -> s.id = id)
                  stored)
          with
          | Some s ->
              ({ id = Some s.id; text = edit t.text s.text }
                : (_, _) Localised.text)
          | None -> { t with id = None })
        m.content;
  }

type path = int list

type 'text edit =
  | Add of path * 'text expr
  | Remove of path
  | Up of path
  | Down of path

let nth items i = if i < 0 then None else List.nth_opt items i

let rec within path f e =
  let container l rebuild =
    let items = Lists.to_list l in
    let changed =
      match path with
      | [] -> f items
      | i :: rest ->
          Option.bind (nth items i) (fun child ->
              Option.map
                (fun child ->
                  List.mapi (fun j c -> if j = i then child else c) items)
                (within rest f child))
    in
    Option.map rebuild (Option.bind changed Lists.of_list)
  in
  match e with
  | Row l -> container l (fun l -> Row l)
  | Col l -> container l (fun l -> Col l)
  | Divider | Text _ | Header _ | Event _ | Form _ | Photo _ | Attachment _
  | Album _ | Invite | Replies ->
      None

let swap i j items =
  match (nth items i, nth items j) with
  | Some a, Some b ->
      Some
        (List.mapi
           (fun k c -> if k = i then b else if k = j then a else c)
           items)
  | _ -> None

let edit change e =
  let parent path f =
    match List.rev path with
    | i :: rest -> within (List.rev rest) (f i) e
    | [] -> None
  in
  match change with
  | Add (path, node) -> within path (fun items -> Some (items @ [ node ])) e
  | Remove path ->
      parent path (fun i items ->
          Option.map
            (fun _ -> List.filteri (fun k _ -> k <> i) items)
            (nth items i))
  | Up path -> parent path (fun i -> swap i (i - 1))
  | Down path -> parent path (fun i -> swap i (i + 1))

type 'form audience =
  | Everyone
  | Invitees of Event.id
  | Responded of Event.id * Event.response
  | Unreplied of Event.id
  | Unanswered of 'form

let chosen audience ~received users (event_users : Event.user list) =
  let at event reply =
    List.filter_map
      (fun (r : Event.user) ->
        if r.event.id = event && reply r.response then Some r.user.id else None)
      event_users
  in
  List.filter
    (fun u -> not (List.mem u received))
    (match audience with
    | Everyone -> users
    | Invitees e -> at e (Fun.const true)
    | Responded (e, response) -> at e (( = ) (Some response))
    | Unreplied e -> at e Option.is_none
    | Unanswered (form, answers) ->
        List.filter_map
          (fun u ->
            match List.find_opt (fun a -> Form.Answer.user a = u) answers with
            | Some _ -> None
            | None -> Some u)
          (Event.asked form event_users Fun.id users))

let albums e =
  List.filter_map
    (function
      | Album id -> Some id
      | Divider | Text _ | Header _ | Event _ | Form _ | Photo _ | Attachment _
      | Invite | Replies | Row _ | Col _ ->
          None)
    (nodes e)
