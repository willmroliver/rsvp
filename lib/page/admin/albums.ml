open Tyxml.Html
open Platform.Ui
module D = Domain
module A = D.Photo.Album

let list (albums, choices) (ctx : Common.Context.t) =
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
        ~row:(fun ((a : A.id A.t), photos) ->
          [
            [
              Forms.link
                (Path.link Path.admin_album a.id)
                [ txt (D.Text.local ctx.lang.language a.title) ];
            ];
            [ txt (Record.Album.access ctx.lang a.access) ];
            [ txt (Record.Album.audience ctx.lang choices a) ];
            [ txt (ctx.lang.albums.photos ~count:(List.length photos)) ];
          ])
        albums;
    ]

let create choices state (ctx : Common.Context.t) =
  Layout.admin ~title:ctx.lang.albums.new_album ctx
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

let view focus (((a : A.id A.t), photos), choices) (ctx : Common.Context.t) =
  Layout.admin
    ~title:(D.Text.local ctx.lang.language a.title)
    ~actions:
      [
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
            (Details.view (Record.Album.display ctx.lang choices a))
            (fun entry ->
              Editor.view ~words:ctx.lang.words ~csrf:ctx.csrf
                ~action:(Path.link Path.admin_album a.id)
                entry
                (Record.Album.inputs ctx.lang ~scope:"album" choices entry));
        ];
      Card.view
        [
          h2 [ txt (ctx.lang.albums.photos ~count:(List.length photos)) ];
          Part.Photo.upload ctx (Path.link Path.admin_album_photos a.id);
          Part.Photo.grid ctx
            ~link:(fun (p : _ D.Photo.t) -> Path.link Path.admin_photo p.id)
            photos;
        ];
    ]
