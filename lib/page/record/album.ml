open Platform.Ui
module Album = Domain.Photo.Album

let access (l : Lang.t) : Album.access -> string = function
  | Hidden -> l.albums.hidden
  | Viewing -> l.albums.viewing
  | Sharing -> l.albums.sharing

include Spec.Make (struct
  include Album
  include Wire.Photo.Album.Model

  type 'id t = Language.t * 'id Album.t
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
    | Title -> Domain.Text.to_string
    | Description -> Spec.optional Domain.Text.to_string
    | Access -> access l
    | Audience -> fun _ -> ""
end)

let named language : Core.Albums.member -> string = function
  | User u -> Domain.User.full_name u
  | Household h -> Household.title h
  | Event e -> Domain.Text.local language e.title
  | Form f -> Domain.Text.local language f.title

let audience (l : Lang.t) : Core.Albums.member list -> string = function
  | [] -> l.albums.everyone
  | members -> String.concat ", " (List.map (named l.language) members)

let display (l : Lang.t) album members =
  List.map2
    (fun (Album.Any f) (label, shown) ->
      match f with
      | Audience -> (label, audience l members)
      | Title | Description | Access -> (label, shown))
    Album.all
    (display l (l.language, album))

let groups (l : Lang.t) (c : Core.Albums.choices) =
  let of_kind make id items =
    List.map (fun i -> (id i, named l.language (make i))) items
  in
  [
    ( l.albums.invited_to,
      of_kind
        (fun e -> Album.Event e)
        (fun (e : _ Domain.Event.t) -> Album.Event e.id)
        c.events );
    ( l.albums.asked,
      of_kind
        (fun f -> Album.Form f)
        (fun (f : _ Domain.Form.t) -> Album.Form f.id)
        c.forms );
    ( l.albums.households,
      of_kind
        (fun h -> Album.Household h)
        (fun (h : Domain.Household.t) -> Album.Household h.id)
        c.households );
    ( l.albums.guests,
      of_kind
        (fun u -> Album.User u)
        (fun (u : _ Domain.User.t) -> Album.User u.id)
        (Domain.Household.users c.households) );
  ]

let inputs (l : Lang.t) ?scope choices entry =
  List.map
    (fun (Album.Any f) ->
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
                                ~name:(Wire.Photo.Album.Model.name Audience)
                                ~label:legend
                                ~encode:(fun v ->
                                  List.map snd
                                    (Wire.Photo.Album.Model.encode_field
                                       Audience v))
                                (Checks options) entry;
                            ]))
                 (groups l choices))
      | Title | Description | Access -> input l ?scope entry f)
    Album.all
