open Tyxml.Html
open Platform.Ui
module D = Domain
module A = D.Photo.Album

let list albums (ctx : Common.Context.t) =
  Layout.admin ~title:ctx.lang.nav.albums
    ~actions:
      [
        Forms.button_link
          (Path.link Path.admin_album_new ())
          [ Icon.(view Plus); txt ctx.lang.albums.new_album ];
      ]
    ~intro:[ p [ txt ctx.lang.albums.intro ] ]
    ctx
    [
      Table.view ~empty:ctx.lang.albums.no_albums_yet
        ~headers:
          [
            ctx.lang.albums.album;
            ctx.lang.albums.access;
            ctx.lang.albums.audience;
            ctx.lang.nav.photos;
          ]
        ~row:(fun ({ album = a; photos; audience } : Core.Albums.listed) ->
          [
            [
              Forms.link
                (Path.link Path.admin_album a.id)
                [ txt (D.Text.local ctx.lang.language a.title) ];
            ];
            [ txt (Record.Album.access ctx.lang a.access) ];
            [ txt (Record.Album.audience ctx.lang audience) ];
            [ txt (ctx.lang.albums.photos ~count:(List.length photos)) ];
          ])
        albums;
    ]

let create choices state (ctx : Common.Context.t) =
  Layout.admin ~title:ctx.lang.albums.new_album
    ~crumbs:[ (ctx.lang.nav.albums, Path.link Path.admin_albums ()) ]
    ctx
    [
      Card.view
        [
          Editor.view ~words:ctx.lang.words
            ~action:(Path.link Path.admin_albums ())
            state
            (Record.Album.inputs ctx.lang choices state)
            ~csrf:ctx.csrf;
        ];
    ]

let choose ((a : A.id A.t), (others : _ Encoding.Listing.page))
    (ctx : Common.Context.t) =
  Layout.admin ~title:ctx.lang.albums.add_existing
    ~crumbs:
      [
        (ctx.lang.nav.albums, Path.link Path.admin_albums ());
        (D.Text.local ctx.lang.language a.title, Path.link Path.admin_album a.id);
      ]
    ctx
    [
      Card.view
        (match others.items with
        | [] -> [ p [ txt ctx.lang.photos.no_photos_yet ] ]
        | items ->
            [
              Forms.form ~csrf:ctx.csrf
                ~action:(Path.link Path.admin_album_chosen a.id)
                ~submit:[ txt ctx.lang.albums.add_chosen ]
                [ Part.Photo.pick ctx ~name:Wire.Photo.chosen items ];
              Part.Photo.pages
                (Path.link Path.admin_album_choose a.id)
                ctx others;
            ]);
    ]

let view focus (v : Core.Albums.edited) (ctx : Common.Context.t) =
  let a = v.album in
  Layout.admin
    ~title:(D.Text.local ctx.lang.language a.title)
    ~crumbs:[ (ctx.lang.nav.albums, Path.link Path.admin_albums ()) ]
    ~actions:
      [
        Forms.button_link
          (Path.link Path.admin_album_choose a.id)
          [ Icon.(view Plus); txt ctx.lang.albums.add_existing ];
        Delete.standalone ~label:ctx.lang.albums.delete_album
          (Delete.make ~id:"album" (Path.link Path.admin_album_delete a.id))
          ~csrf:ctx.csrf;
      ]
    ctx
    [
      Card.view
        [
          Editable.view ~id:"album" ~editing:(Panel.editing () focus)
            ~values:(Wire.Photo.Album.encode ctx.lang.language a)
            (Details.view (Record.Album.display ctx.lang a v.audience))
            (fun entry ->
              Editor.view ~words:ctx.lang.words ~csrf:ctx.csrf
                ~action:(Path.link Path.admin_album a.id)
                entry
                (Record.Album.inputs ctx.lang ~scope:"album" v.choices entry));
        ];
      Card.view
        [
          h2 [ txt (ctx.lang.albums.photos ~count:v.photos.total) ];
          Part.Photo.upload ctx (Path.link Path.admin_album_photos a.id);
          Part.Photo.grid ctx ~link:(Photos.photo (Album a.id)) v.photos.items;
          Part.Photo.pages (Path.link Path.admin_album a.id) ctx v.photos;
        ];
    ]
