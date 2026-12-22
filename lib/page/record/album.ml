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

let named language (c : Core.Albums.choices) : A.group -> string = function
  | User u ->
      Option.fold ~none:"" ~some:D.User.full_name
        (List.find_opt
           (fun (p : _ D.User.t) -> p.id = u)
           (D.Household.users c.households))
  | Household h ->
      Option.fold ~none:"" ~some:Household.title
        (List.find_opt (fun (x : D.Household.t) -> x.id = h) c.households)
  | Event e ->
      Option.fold ~none:""
        ~some:(fun (x : _ D.Event.t) -> D.Text.local language x.title)
        (List.find_opt (fun (x : _ D.Event.t) -> x.id = e) c.events)
  | Form f ->
      Option.fold ~none:""
        ~some:(fun (x : _ D.Form.t) -> D.Text.local language x.title)
        (List.find_opt (fun (x : _ D.Form.t) -> x.id = f) c.forms)

let audience (l : Lang.t) choices (a : _ A.t) =
  match a.audience with
  | Everyone -> l.albums.everyone
  | Only gs ->
      String.concat ", "
        (List.map (named l.language choices) (Proof.Lists.to_list gs))

let display (l : Lang.t) choices (a : _ A.t) =
  List.map2
    (fun (A.Any f) (label, shown) ->
      match f with
      | Audience -> (label, audience l choices a)
      | Title | Description | Access -> (label, shown))
    A.all
    (display l (l.language, a))

let groups (l : Lang.t) (c : Core.Albums.choices) =
  let named = named l.language c in
  let of_kind make items =
    List.map
      (fun i ->
        let g = make i in
        (g, named g))
      items
  in
  [
    ( l.albums.invited_to,
      of_kind (fun (e : _ D.Event.t) -> A.Event e.id) c.events );
    (l.albums.asked, of_kind (fun (f : _ D.Form.t) -> A.Form f.id) c.forms);
    ( l.albums.households,
      of_kind (fun (h : D.Household.t) -> A.Household h.id) c.households );
    ( l.albums.guests,
      of_kind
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
