open Tyxml.Html
open Platform.Ui
module D = Domain
module A = D.Photo.Album

let style = Css.albums

let photo_link (a : _ A.t) (p : _ D.Photo.t) =
  Part.Photo.within (Album a.id) (Path.link Path.photo_view p.id)

let card (ctx : Common.Context.t) ((a : A.id A.t), photos) =
  let link = Path.link Path.album_view a.id in
  Card.view
    [
      div
        ~a:[ Css.cls style ]
        ((match photos with
           | cover :: _ ->
               [
                 Forms.link
                   ~a:[ a_user_data "cover" "" ]
                   link
                   [
                     Part.Photo.image ~sizes:"(min-width: 48rem) 40rem, 100vw"
                       ctx cover;
                   ];
               ]
           | [] -> [])
        @ [
            h2
              [
                Forms.link link [ txt (D.Text.local ctx.lang.language a.title) ];
              ];
          ]
        @ Option.fold ~none:[]
            ~some:(fun d -> [ p [ txt (D.Text.local ctx.lang.language d) ] ])
            a.description
        @ [ small [ txt (ctx.lang.albums.photos ~count:(List.length photos)) ] ]
        );
    ]

let list albums (ctx : Common.Context.t) =
  Layout.page ~title:ctx.lang.nav.photos ctx
    (match albums with
    | [] -> [ Card.view [ p [ txt ctx.lang.albums.nothing_yet ] ] ]
    | albums -> List.map (card ctx) albums)

let view ((a : A.id A.t), (photos : _ Encoding.Listing.page))
    (ctx : Common.Context.t) =
  Layout.page
    ~title:(D.Text.local ctx.lang.language a.title)
    ~crumbs:[ (ctx.lang.nav.photos, Path.link Path.albums ()) ]
    ~intro:
      (Option.fold ~none:[]
         ~some:(fun d -> [ p [ txt (D.Text.local ctx.lang.language d) ] ])
         a.description)
    ctx
    (Option.fold ~none:[]
       ~some:(fun (a : _ A.t) ->
         [
           Card.view
             [
               Part.Photo.upload ~label:ctx.lang.albums.add_yours ctx
                 (Path.link Path.album_photos a.id);
             ];
         ])
       (A.sharing a)
    @ [
        Part.Photo.grid ctx ~link:(photo_link a) photos.items;
        Part.Photo.pages (Path.link Path.album_view a.id) ctx photos;
      ])
