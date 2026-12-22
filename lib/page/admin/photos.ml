open Tyxml.Html
open Platform.Ui
module D = Domain
module A = D.Photo.Album

let href selection =
  Part.Photo.within selection (Path.link Path.admin_photos ())

let photo selection (p : _ D.Photo.t) =
  Part.Photo.within selection (Path.link Path.admin_photo p.id)

let shown (o : Core.Photos.overview) text selection =
  (text, href selection, selection = o.selection)

let filters (o : Core.Photos.overview) (l : Lang.t) =
  [ Tabs.view ~label:l.photos.all [ shown o l.photos.all Everything ] ]
  @ (match o.events with
    | [] -> []
    | events ->
        [
          strong [ txt l.photos.taken_during ];
          Tabs.view ~label:l.photos.taken_during
            (List.map
               (fun (e : _ D.Event.t) ->
                 shown o (D.Text.local l.language e.title) (During e.id))
               events);
        ])
  @
  match o.albums with
  | [] -> []
  | albums ->
      [
        strong [ txt l.photos.in_albums ];
        Tabs.view ~label:l.photos.in_albums
          (List.map
             (fun (a : _ A.t) ->
               shown o (D.Text.local l.language a.title) (Album a.id))
             albums);
      ]

let guests (o : Core.Photos.overview) (l : Lang.t) =
  match o.uploads with
  | [] -> []
  | uploads ->
      [
        h2 [ txt l.photos.by_guest ];
        Details.rich
          (List.map
             (fun ((h : D.Household.t), counts) ->
               ( Record.Household.title h,
                 [
                   Forms.link (href (Household h.id))
                     [
                       txt
                         (l.albums.photos
                            ~count:
                              (List.fold_left (fun t (_, n) -> t + n) 0 counts));
                     ];
                   ul
                     (List.map
                        (fun ((u : _ D.User.t), n) ->
                          li
                            [
                              Forms.link (href (Uploaded_by u.id))
                                [
                                  txt
                                    (D.User.full_name u ^ " · "
                                   ^ l.albums.photos ~count:n);
                                ];
                            ])
                        counts);
                 ] ))
             uploads);
      ]

let add (o : Core.Photos.overview) (ctx : Common.Context.t) =
  match (o.photos, o.albums) with
  | [], _ | _, [] -> []
  | photos, albums ->
      [
        Forms.form ~csrf:ctx.csrf
          ~action:(Path.link Path.admin_photos_added ())
          ~submit:[ txt ctx.lang.photos.add ]
          (List.map
             (fun (p : _ D.Photo.t) ->
               Forms.hidden (Wire.Photo.chosen, Wire.Photo.id_codec.encode p.id))
             photos
          @ [
              Widget.render ~words:ctx.lang.words ~name:Wire.Photo.Album.within
                ~label:ctx.lang.photos.add_to_album
                ~encode:(fun a -> [ Wire.Photo.Album.id_codec.encode a ])
                (Choice
                   (List.map
                      (fun (a : _ A.t) ->
                        (a.id, D.Text.local ctx.lang.language a.title))
                      albums))
                Entry.blank;
            ]);
      ]

let list (o : Core.Photos.overview) (ctx : Common.Context.t) =
  Layout.admin ~title:ctx.lang.nav.photos ctx
    [
      Card.view [ Part.Photo.upload ctx (Path.link Path.admin_photos ()) ];
      Card.view (filters o ctx.lang @ guests o ctx.lang);
      Card.view
        ((match o.photos with
         | [] -> p [ txt ctx.lang.photos.no_photos_yet ]
         | photos -> Part.Photo.grid ctx ~link:(photo o.selection) photos)
        :: add o ctx);
    ]

let named (l : Lang.t) (o : Core.Photos.overview) =
  let users =
    List.concat_map (fun (_, counts) -> List.map fst counts) o.uploads
  in
  let title text = D.Text.local l.language text in
  function
  | D.Photo.Everything -> None
  | Uploaded_by u ->
      Option.map D.User.full_name
        (List.find_opt (fun (x : _ D.User.t) -> x.id = u) users)
  | Household h ->
      Option.map
        (fun (x, _) -> Record.Household.title x)
        (List.find_opt (fun ((x : D.Household.t), _) -> x.id = h) o.uploads)
  | During e ->
      Option.map
        (fun (x : _ D.Event.t) -> title x.title)
        (List.find_opt (fun (x : _ D.Event.t) -> x.id = e) o.events)
  | Album a ->
      Option.map
        (fun (x : _ A.t) -> title x.title)
        (List.find_opt (fun (x : _ A.t) -> x.id = a) o.albums)

let crumbs (l : Lang.t) (o : Core.Photos.overview) =
  match (o.selection, named l o o.selection) with
  | Album a, Some name ->
      [
        (l.nav.albums, Path.link Path.admin_albums ());
        (name, Path.link Path.admin_album a);
      ]
  | selection, Some name ->
      [ (l.nav.photos, Path.link Path.admin_photos ()); (name, href selection) ]
  | _, None -> [ (l.nav.photos, Path.link Path.admin_photos ()) ]

let albums (ctx : Common.Context.t) (v : Core.Photos.shown) =
  let p = v.photo and chosen = v.chosen in
  match v.overview.albums with
  | [] -> []
  | all ->
      [
        Card.view
          [
            Forms.form ~csrf:ctx.csrf
              ~action:
                (Part.Photo.within v.overview.selection
                   (Path.link Path.admin_photo_albums p.id))
              ~submit:[ txt ctx.lang.words.save ]
              [
                Widget.render ~words:ctx.lang.words
                  ~name:Wire.Photo.Album.within ~label:ctx.lang.photos.albums
                  ~encode:(List.map Wire.Photo.Album.id_codec.encode)
                  (Checks
                     (List.map
                        (fun (a : _ A.t) ->
                          (a.id, D.Text.local ctx.lang.language a.title))
                        all))
                  (Entry.of_values
                     (List.map
                        (fun a ->
                          ( Wire.Photo.Album.within,
                            Wire.Photo.Album.id_codec.encode a ))
                        chosen));
              ];
          ];
      ]

let view focus (v : Core.Photos.shown) (ctx : Common.Context.t) =
  let p = v.photo in
  Layout.admin ~title:(Part.Photo.alt ctx p)
    ~crumbs:(crumbs ctx.lang v.overview)
    ~actions:
      [
        Part.Photo.downloads ctx p;
        Delete.standalone ~label:ctx.lang.photos.delete_photo
          (Delete.make ~id:"photo" (Path.link Path.admin_photo_delete p.id))
          ~csrf:ctx.csrf;
      ]
    ctx
    ([
       Part.Photo.view ctx p;
       Part.Photo.steps ctx ~link:(photo v.overview.selection) v.before v.after;
       Card.view
         [
           Editable.view ~id:"photo" ~editing:(Panel.editing () focus)
             ~values:(Wire.Photo.encode p)
             (Details.view
                (Record.Photo.display ctx.lang p
                @ Record.Photo.details ctx.lang p v.uploader))
             (fun entry ->
               Editor.view ~words:ctx.lang.words ~csrf:ctx.csrf
                 ~action:
                   (Part.Photo.within v.overview.selection
                      (Path.link Path.admin_photo p.id))
                 entry
                 (Record.Photo.inputs ctx.lang ~scope:"photo" entry));
         ];
     ]
    @ albums ctx v)
