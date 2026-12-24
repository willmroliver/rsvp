open Tyxml.Html
open Platform.Ui

let view focus (s : Domain.Photo.Album.(id t) option Core.Photos.view)
    (ctx : Common.Context.t) =
  let p = s.photo in
  let yours =
    Option.bind ctx.user (fun (u : _ Domain.User.t) ->
        Domain.Photo.uploaded_by u.id p)
  in
  Layout.page ~title:(Part.Photo.alt ctx p)
    ~crumbs:
      ((ctx.lang.nav.photos, Path.link Path.albums ())
      :: Option.fold ~none:[]
           ~some:(fun (a : _ Domain.Photo.Album.t) ->
             [
               ( Domain.Text.local ctx.lang.language a.title,
                 Path.link Path.album_view a.id );
             ])
           s.within)
    ctx
    ([
       Part.Photo.view ctx p;
       Part.Photo.steps ctx
         ~link:(fun p ->
           Option.fold
             ~none:(Path.link Path.photo_view p.id)
             ~some:(fun a -> Albums.photo_link a p)
             s.within)
         s.before s.after;
       Card.view
         [
           Details.view (Record.Photo.credit ctx.lang p s.uploader);
           Part.Photo.downloads ctx p;
         ];
     ]
    @ Option.fold ~none:[]
        ~some:(fun (p : _ Domain.Photo.t) ->
          [
            Card.view
              [
                Editable.view ~id:"photo" ~editing:(Panel.editing () focus)
                  ~values:(Wire.Photo.encode p)
                  (Details.view (Record.Photo.display ctx.lang p))
                  (fun entry ->
                    Editor.view ~words:ctx.lang.words ~csrf:ctx.csrf
                      ~action:(Path.link Path.photo_view p.id)
                      entry
                      (Record.Photo.inputs ctx.lang ~scope:"photo" entry));
                Delete.standalone ~label:ctx.lang.photos.delete_photo
                  (Delete.make ~id:"photo" (Path.link Path.photo_delete p.id))
                  ~csrf:ctx.csrf;
              ];
          ])
        yours)
