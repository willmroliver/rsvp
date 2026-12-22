open Tyxml.Html
open Platform.Ui
module D = Domain

let step (ctx : Common.Context.t) album icon label = function
  | Some (p : _ D.Photo.t) ->
      [
        Forms.button_link
          ~a:
            [
              a_class [ Forms.Class.quiet ];
              a_aria "label" [ label ];
              a_title label;
            ]
          (Option.fold
             ~none:(Path.link Path.photo_view p.id)
             ~some:(fun a -> Albums.photo_link a p)
             album)
          [ Icon.view icon ];
      ]
  | None -> []

let view focus (s : Core.Albums.shown) (ctx : Common.Context.t) =
  let p = s.photo in
  let yours =
    Option.bind ctx.user (fun (u : _ D.User.t) -> D.Photo.uploaded_by u.id p)
  in
  Layout.page ~title:(Part.Photo.alt ctx p) ctx
    ([
       Part.Photo.view ctx p;
       Stack.view ~dir:Row ~spread:true
         (step ctx s.album ChevronLeft ctx.lang.words.previous s.before
         @ Option.fold ~none:[]
             ~some:(fun (a : _ D.Photo.Album.t) ->
               [
                 Forms.link
                   (Path.link Path.album_view a.id)
                   [
                     txt
                       (ctx.lang.albums.in_album
                          ~title:(D.Text.local ctx.lang.language a.title));
                   ];
               ])
             s.album
         @ step ctx s.album ChevronRight ctx.lang.words.next s.after);
       Card.view
         [
           Details.view (Record.Photo.credit ctx.lang p s.uploader);
           Stack.view ~dir:Row (Part.Photo.downloads ctx p);
         ];
     ]
    @ Option.fold ~none:[]
        ~some:(fun (p : _ D.Photo.t) ->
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
