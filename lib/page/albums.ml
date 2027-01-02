open Tyxml.Html
open Platform.Ui
module Album = Domain.Photo.Album

let style = Css.albums

let photo_link (a : _ Album.t) (p : _ Domain.Photo.t) =
  Part.Photo.with_selection (Album a.id) (Path.link Path.photo_view p.id)

let card (ctx : Common.Context.t)
    ((a : Album.(id t)), (photos : _ Encoding.Listing.page)) =
  let link = Path.link Path.album_view a.id in
  Card.view
    [
      div
        ~a:[ Css.cls style ]
        ((match photos.items with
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
                Forms.link link
                  [ txt (Domain.Text.local ctx.lang.language a.title) ];
              ];
          ]
        @ Option.fold ~none:[]
            ~some:(fun d ->
              [ p [ txt (Domain.Text.local ctx.lang.language d) ] ])
            a.description
        @ [ small [ txt (ctx.lang.albums.photos ~count:photos.total) ] ]);
    ]

let list albums (ctx : Common.Context.t) =
  Layout.page ~title:ctx.lang.nav.photos ctx
    (match albums with
    | [] -> [ Card.view [ p [ txt ctx.lang.albums.nothing_yet ] ] ]
    | albums -> List.map (card ctx) albums)

let view ((a : Album.(id t)), (photos : _ Encoding.Listing.page))
    (ctx : Common.Context.t) =
  Layout.page
    ~title:(Domain.Text.local ctx.lang.language a.title)
    ~crumbs:[ (ctx.lang.nav.photos, Path.link Path.albums ()) ]
    ~intro:
      (Option.fold ~none:[]
         ~some:(fun d -> [ p [ txt (Domain.Text.local ctx.lang.language d) ] ])
         a.description)
    ctx
    ((match a.access with
       | Sharing ->
           [
             Card.view
               [
                 Part.Photo.upload ~label:ctx.lang.albums.add_yours ctx
                   (Path.link Path.album_photos a.id);
               ];
           ]
       | Hidden | Viewing -> [])
    @ [
        Part.Photo.grid ctx ~link:(photo_link a) photos.items;
        Part.Photo.pages (Path.link Path.album_view a.id) ctx photos;
      ])
