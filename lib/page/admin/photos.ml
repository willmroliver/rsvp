open Tyxml.Html
open Platform.Ui
module D = Domain
module A = D.Photo.Album

let href selection =
  Path.with_query
    (Wire.Photo.selection_query selection)
    (Path.link Path.admin_photos ())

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
         | photos ->
             Part.Photo.grid ctx
               ~link:(fun (p : _ D.Photo.t) -> Path.link Path.admin_photo p.id)
               photos)
        :: add o ctx);
    ]

let albums (ctx : Common.Context.t) (p : _ D.Photo.t) (all, chosen) =
  match all with
  | [] -> []
  | all ->
      [
        Card.view
          [
            Forms.form ~csrf:ctx.csrf
              ~action:(Path.link Path.admin_photo_albums p.id)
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

let view focus (((p : D.Photo.id D.Photo.t), uploader), albummed)
    (ctx : Common.Context.t) =
  Layout.admin ~title:(Part.Photo.alt ctx p)
    ~crumbs:[ (ctx.lang.nav.photos, Path.link Path.admin_photos ()) ]
    ~actions:
      (Part.Photo.downloads ctx p
      :: [
           Delete.standalone ~label:ctx.lang.photos.delete_photo
             (Delete.make ~id:"photo" (Path.link Path.admin_photo_delete p.id))
             ~csrf:ctx.csrf;
         ])
    ctx
    ([
       Part.Photo.view ctx p;
       Card.view
         [
           Editable.view ~id:"photo" ~editing:(Panel.editing () focus)
             ~values:(Wire.Photo.encode p)
             (Details.view
                (Record.Photo.display ctx.lang p
                @ Record.Photo.details ctx.lang p uploader))
             (fun entry ->
               Editor.view ~words:ctx.lang.words ~csrf:ctx.csrf
                 ~action:(Path.link Path.admin_photo p.id)
                 entry
                 (Record.Photo.inputs ctx.lang ~scope:"photo" entry));
         ];
     ]
    @ albums ctx p albummed)
