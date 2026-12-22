open Platform.Ui
module D = Domain
module A = D.Photo.Album
module W = Wire.Photo.Album.Model

let access (l : Lang.t) : A.access -> string = function
  | Hidden -> l.albums.hidden
  | Viewing -> l.albums.viewing
  | Sharing -> l.albums.sharing

include Spec.Make (struct
  include A
  include W

  type 'id t = Language.t * 'id A.t
  type lang = Lang.t

  let words (l : Lang.t) = l.words

  let label : type a. Lang.t -> a field -> string =
   fun l -> function
    | Title -> l.albums.title
    | Description -> l.albums.description
    | Access -> l.albums.access
    | Audience -> l.albums.audience

  let widget : type a. Lang.t -> a field -> a Widget.t =
   fun l -> function
    | Title -> Input { kind = Text; placeholder = "" }
    | Description -> Area { placeholder = "" }
    | Access -> Choice (List.map (fun a -> (a, access l a)) accesses)
    | Audience -> Checks []

  let show : type a. Lang.t -> a field -> a -> string =
   fun l -> function
    | Title -> D.Text.to_string
    | Description -> Spec.optional D.Text.to_string
    | Access -> access l
    | Audience -> fun _ -> ""
end)

let named language : Core.Albums.member -> string = function
  | User u -> D.User.full_name u
  | Household h -> Household.title h
  | Event e -> D.Text.local language e.title
  | Form f -> D.Text.local language f.title

let audience (l : Lang.t) : Core.Albums.member list -> string = function
  | [] -> l.albums.everyone
  | members -> String.concat ", " (List.map (named l.language) members)

let display (l : Lang.t) (v : Core.Albums.listed) =
  List.map2
    (fun (A.Any f) (label, shown) ->
      match f with
      | Audience -> (label, audience l v.audience)
      | Title | Description | Access -> (label, shown))
    A.all
    (display l (l.language, v.album))

let groups (l : Lang.t) (c : Core.Albums.choices) =
  let of_kind make id items =
    List.map (fun i -> (id i, named l.language (make i))) items
  in
  [
    ( l.albums.invited_to,
      of_kind
        (fun e -> A.Event e)
        (fun (e : _ D.Event.t) -> A.Event e.id)
        c.events );
    ( l.albums.asked,
      of_kind (fun f -> A.Form f) (fun (f : _ D.Form.t) -> A.Form f.id) c.forms
    );
    ( l.albums.households,
      of_kind
        (fun h -> A.Household h)
        (fun (h : D.Household.t) -> A.Household h.id)
        c.households );
    ( l.albums.guests,
      of_kind
        (fun u -> A.User u)
        (fun (u : _ D.User.t) -> A.User u.id)
        (D.Household.users c.households) );
  ]

let inputs (l : Lang.t) ?scope choices entry =
  List.map
    (fun (A.Any f) ->
      match f with
      | Audience ->
          Tyxml.Html.div
            (Tyxml.Html.p [ Tyxml.Html.txt l.albums.choose_who ]
            :: List.filter_map
                 (fun (legend, options) ->
                   match options with
                   | [] -> None
                   | options ->
                       Some
                         (Tyxml.Html.details
                            (Tyxml.Html.summary [ Tyxml.Html.txt legend ])
                            [
                              Widget.render ~words:l.words ?scope
                                ~name:(W.name Audience) ~label:legend
                                ~encode:(fun v ->
                                  List.map snd (W.encode_field Audience v))
                                (Checks options) entry;
                            ]))
                 (groups l choices))
      | Title | Description | Access -> input l ?scope entry f)
    A.all
