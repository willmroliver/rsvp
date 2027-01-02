open Tyxml.Html
open Platform.Ui

let list_link selection =
  Part.Photo.with_selection selection (Path.link Path.admin_photos ())

let photo selection (p : _ Domain.Photo.t) =
  Part.Photo.with_selection selection (Path.link Path.admin_photo p.id)

let tab (o : Core.Photos.overview) text selection =
  (text, list_link selection, selection = o.selection)

let filters (o : Core.Photos.overview) (l : Lang.t) =
  [ Tabs.view ~label:l.photos.all [ tab o l.photos.all Everything ] ]
  @ (match o.events with
    | [] -> []
    | events ->
        [
          strong [ txt l.photos.taken_during ];
          Tabs.view ~label:l.photos.taken_during
            (List.map
               (fun (e : _ Domain.Event.t) ->
                 tab o (Domain.Text.local l.language e.title) (During e.id))
               events);
        ])
  @ (match o.forms with
    | [] -> []
    | forms ->
        [
          strong [ txt l.photos.from_forms ];
          Tabs.view ~label:l.photos.from_forms
            (List.map
               (fun (f : _ Domain.Form.t) ->
                 tab o (Domain.Text.local l.language f.title) (Answered f.id))
               forms);
        ])
  @
  match o.albums with
  | [] -> []
  | albums ->
      [
        strong [ txt l.photos.in_albums ];
        Tabs.view ~label:l.photos.in_albums
          (List.map
             (fun (a : _ Domain.Photo.Album.t) ->
               tab o (Domain.Text.local l.language a.title) (Album a.id))
             albums);
      ]

let uploads (o : Core.Photos.overview) (l : Lang.t) =
  match o.uploads with
  | [] -> []
  | uploads ->
      [
        strong [ txt l.photos.by_guest ];
        Details.rich
          (List.map
             (fun ((h : Domain.Household.t), counts) ->
               let counts = Proof.Lists.to_list counts in
               ( Record.Household.title h,
                 [
                   Forms.link
                     (list_link (Household h.id))
                     [
                       txt
                         (l.albums.photos
                            ~count:
                              (List.fold_left (fun t (_, n) -> t + n) 0 counts));
                     ];
                   ul
                     (List.map
                        (fun ((u : Domain.User.t), n) ->
                          li
                            [
                              Forms.link
                                (list_link (Uploaded_by u.id))
                                [
                                  txt
                                    (Domain.User.full_name u ^ " · "
                                   ^ l.albums.photos ~count:n);
                                ];
                            ])
                        counts);
                 ] ))
             uploads);
      ]

let add (o : Core.Photos.overview) (ctx : Common.Context.t) =
  match (o.photos.items, o.albums) with
  | [], _ | _, [] -> []
  | _ :: _, albums ->
      [
        Forms.form ~csrf:ctx.csrf
          ~action:(Path.link Path.admin_photos_added ())
          ~submit:[ txt ctx.lang.photos.add ]
          (List.map Forms.hidden (Wire.Photo.selection_query o.selection)
          @ [
              Widget.render ~words:ctx.lang.words
                ~name:Wire.Photo.Album.selected
                ~label:ctx.lang.photos.add_to_album
                ~encode:(fun a -> [ Wire.Photo.Album.id_codec.encode a ])
                (Choice
                   (List.map
                      (fun (a : _ Domain.Photo.Album.t) ->
                        (a.id, Domain.Text.local ctx.lang.language a.title))
                      albums))
                Entry.blank;
            ]);
      ]

let list (o : Core.Photos.overview) (ctx : Common.Context.t) =
  Layout.admin ~title:ctx.lang.nav.photos ctx
    [
      Card.view [ Part.Photo.upload ctx (Path.link Path.admin_photos ()) ];
      Card.view (filters o ctx.lang @ uploads o ctx.lang);
      Card.view
        ((match o.photos.items with
         | [] -> p [ txt ctx.lang.photos.no_photos_yet ]
         | photos -> Part.Photo.grid ctx ~link:(photo o.selection) photos)
        :: Part.Photo.pages
             (Path.link Path.admin_photos ())
             ~keep:(Wire.Photo.selection_query o.selection)
             ctx o.photos
        :: add o ctx);
    ]

let crumbs (l : Lang.t) (subject : Core.Photos.subject) =
  let photos = (l.nav.photos, Path.link Path.admin_photos ()) in
  let trail name =
    [ photos; (name, list_link (Core.Photos.selection subject)) ]
  in
  match subject with
  | Everything -> [ photos ]
  | Uploaded_by u -> trail (Domain.User.full_name u)
  | Household h -> trail (Record.Household.title h)
  | During e -> trail (Domain.Text.local l.language e.title)
  | Album a ->
      [
        (l.nav.albums, Path.link Path.admin_albums ());
        (Domain.Text.local l.language a.title, Path.link Path.admin_album a.id);
      ]
  | Answered f -> trail (Domain.Text.local l.language f.title)
  | Users u -> trail (Domain.User.full_name u)

let users ?(entry = Entry.blank) (ctx : Common.Context.t) selection
    (p : _ Domain.Photo.t) (listing : Core.Admin.Photo_users.listing) =
  let l = ctx.lang in
  let context = Wire.Photo.selection_query selection in
  let here = Path.link Path.admin_photo p.id in
  let action route =
    Path.with_query
      (context
      @ Wire.Photo.search_query
          { term = listing.term; args = listing.users.args })
      (Path.link route p.id)
  in
  let chosen = Entry.values entry Wire.Photo.users in
  let row (u : Domain.User.t) mark =
    let value = Wire.User.id_codec.encode u.id in
    [
      [
        input
          ~a:
            ([
               a_input_type `Checkbox;
               a_name Wire.Photo.users;
               a_value value;
               a_aria "label"
                 [ l.households.select ~name:(Domain.User.full_name u) ];
             ]
            @ if List.mem value chosen then [ a_checked () ] else [])
          ();
      ];
      [ Forms.link (list_link (Users u.id)) [ txt (Domain.User.full_name u) ] ];
      mark;
    ]
  in
  Card.view
    [
      h2 [ txt l.nav.guests ];
      Search.view ~label:l.photos.search_guests ~action:here ~keep:context
        ~name:Encoding.Listing.search ~results:"photo-users"
        (Option.fold ~none:"" ~some:Domain.Text.to_string listing.term);
      div
        ~a:[ a_id "photo-users" ]
        [
          Forms.post ~csrf:ctx.csrf
            ~action:(action Path.admin_photo_users)
            (Entry.problems l.words entry
            @ [
                Stack.view ~dir:Row ~gap:Small
                  [
                    button
                      ~a:[ a_button_type `Submit; a_user_data "primary" "" ]
                      [ txt l.photos.add_to_photo ];
                    button
                      ~a:
                        [
                          a_button_type `Submit;
                          a_formaction
                            (Path.to_string
                               (action Path.admin_photo_users_delete));
                          a_class [ Forms.Class.quiet ];
                        ]
                      [ Icon.(view Close); txt l.photos.remove_from_photo ];
                  ];
                Table.view ~empty:l.photos.no_guests_found
                  ~headers:[ ""; l.table.guest; "" ]
                  ~row:(function
                    | Domain.Photo.Tagged u ->
                        row u [ small [ txt l.photos.in_this_photo ] ]
                    | Untagged u -> row u [])
                  listing.users.items;
              ]);
          Pager.view ~words:l.words
            ~keep:(context @ Wire.Photo.term_query listing.term)
            here listing.users;
        ];
    ]

let albums (ctx : Common.Context.t) (v : Core.Photos.filed Core.Photos.view) =
  let filed = v.from in
  match filed.albums with
  | [] -> []
  | all ->
      [
        Card.view
          [
            Forms.form ~csrf:ctx.csrf
              ~action:
                (Part.Photo.with_selection
                   (Core.Photos.selection filed.subject)
                   (Path.link Path.admin_photo_albums v.photo.id))
              ~submit:[ txt ctx.lang.words.save ]
              [
                Widget.render ~words:ctx.lang.words
                  ~name:Wire.Photo.Album.selected ~label:ctx.lang.photos.albums
                  ~encode:(List.map Wire.Photo.Album.id_codec.encode)
                  (Checks
                     (List.map
                        (fun (a : _ Domain.Photo.Album.t) ->
                          (a.id, Domain.Text.local ctx.lang.language a.title))
                        all))
                  (Entry.of_values
                     (List.map
                        (fun a ->
                          ( Wire.Photo.Album.selected,
                            Wire.Photo.Album.id_codec.encode a ))
                        filed.selected));
              ];
          ];
      ]

let view ?entry focus ((v : Core.Photos.filed Core.Photos.view), listing)
    (ctx : Common.Context.t) =
  let p = v.photo and selection = Core.Photos.selection v.from.subject in
  Layout.admin ~title:(Part.Photo.alt ctx p)
    ~crumbs:(crumbs ctx.lang v.from.subject)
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
       Part.Photo.steps ctx ~link:(photo selection) v.before v.after;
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
                   (Part.Photo.with_selection selection
                      (Path.link Path.admin_photo p.id))
                 entry
                 (Record.Photo.inputs ctx.lang ~scope:"photo" entry));
         ];
     ]
    @ albums ctx v
    @ [ users ?entry ctx selection p listing ])
