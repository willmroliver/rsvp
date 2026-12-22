type id = Id of int
type draft = unit

let id_to_int (Id id) = id

type size = Xs | Sm | Md | Lg | Xl

let sizes = [ Xs; Sm; Md; Lg; Xl ]

let edge = function
  | Xs -> Some 480
  | Sm -> Some 1280
  | Md -> Some 2048
  | Lg -> Some 2880
  | Xl -> None

type format = Jpeg | Heic | Png | Webp | Avif

let formats = [ Jpeg; Heic; Png; Webp; Avif ]

type dims = { width : int; height : int }
type digest = string

let hex = function '0' .. '9' | 'a' .. 'f' -> true | _ -> false

let digest s =
  if String.length s = 64 && String.for_all hex s then Some s else None

let fit size dims =
  let long = max dims.width dims.height in
  match edge size with
  | Some e when e < long ->
      {
        width = max 1 (dims.width * e / long);
        height = max 1 (dims.height * e / long);
      }
  | Some _ | None -> dims

type 'id t = {
  id : 'id;
  digest : digest;
  uploader : User.id option;
  format : format;
  dims : dims;
  taken : Calendar.datetime option;
  caption : Text.t option;
}

type _ field = Caption : Text.t option field
type any = Any : _ field -> any

let all = [ Any Caption ]
let get : type a. _ t -> a field -> a = fun p -> function Caption -> p.caption

let during (span : Calendar.span) p =
  Option.bind p.taken (fun taken ->
      match
        (Calendar.compare span.from taken, Calendar.compare taken span.until)
      with
      | (LT | Eq), (LT | Eq) -> Some p
      | _ -> None)

let uploaded_by user p =
  match p.uploader with Some u when u = user -> Some p | Some _ | None -> None

let taken_order a b =
  match (a.taken, b.taken) with
  | Some x, Some y -> (
      match Calendar.compare x y with
      | LT -> -1
      | GT -> 1
      | Eq -> compare a.id b.id)
  | Some _, None -> -1
  | None, Some _ -> 1
  | None, None -> compare a.id b.id

let chronological photos = List.sort taken_order photos

let around photos id =
  let rec go before = function
    | p :: rest when p.id = id ->
        Some (before, match rest with next :: _ -> Some next | [] -> None)
    | p :: rest -> go (Some p) rest
    | [] -> None
  in
  go None photos

module Album = struct
  type id = Id of int
  type draft = unit

  let id_to_int (Id id) = id

  type access = Hidden | Viewing | Sharing

  let accesses = [ Hidden; Viewing; Sharing ]

  type ('user, 'household, 'event, 'form) member =
    | User of 'user
    | Household of 'household
    | Event of 'event
    | Form of 'form

  type group = (User.id, Household.id, Event_id.t, Form_id.t) member
  type audience = Everyone | Only of group Proof.Lists.non_empty

  let audience groups =
    match Proof.Lists.of_list (List.sort_uniq compare groups) with
    | Some gs -> Only gs
    | None -> Everyone

  let groups = function Everyone -> [] | Only gs -> Proof.Lists.to_list gs

  type 'id t = {
    id : 'id;
    title : Text.t Localised.t;
    description : Text.t Localised.t option;
    audience : audience;
    access : access;
  }

  type _ field =
    | Title : Text.t field
    | Description : Text.t option field
    | Access : access field
    | Audience : group list field

  type any = Any : _ field -> any

  let all = [ Any Title; Any Description; Any Access; Any Audience ]

  let get : type a. Language.t * _ t -> a field -> a =
   fun (language, a) -> function
    | Title -> Localised.get language a.title
    | Description -> Option.map (Localised.get language) a.description
    | Access -> a.access
    | Audience -> groups a.audience

  let update language old (a : draft t) =
    let edit text = Localised.update language (Localised.get language text) in
    {
      a with
      id = old.id;
      title = edit a.title old.title;
      description =
        Option.map
          (fun d -> Option.fold ~none:d ~some:(edit d) old.description)
          a.description;
    }

  let person ~user ~household ~events ~forms =
    User user :: Household household
    :: (List.map (fun e -> Event e) events @ List.map (fun f -> Form f) forms)

  let reaches person a =
    match (a.access, a.audience) with
    | Hidden, _ -> None
    | (Viewing | Sharing), Everyone -> Some a
    | (Viewing | Sharing), Only gs ->
        List.find_map
          (fun g -> if List.mem g person then Some a else None)
          (Proof.Lists.to_list gs)

  let sharing a =
    match a.access with Sharing -> Some a | Hidden | Viewing -> None
end

type ('user, 'household, 'event, 'album, 'form) within =
  | Everything
  | Uploaded_by of 'user
  | Household of 'household
  | During of 'event
  | Album of 'album
  | Answered of 'form

type selection = (User.id, Household.id, Event_id.t, Album.id, Form_id.t) within
