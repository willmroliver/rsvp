open Tyxml.Html
open Platform.Ui
module D = Domain

let accept = List.map Wire.Photo.kind D.Photo.formats @ [ ".heic"; ".heif" ]

let upload (ctx : Common.Context.t) action =
  Upload.view ~words:ctx.lang.words ~csrf:ctx.csrf ~action ~name:"photos"
    ~label:ctx.lang.photos.choose_photos ~accept

let list photos (ctx : Common.Context.t) =
  Layout.admin ~title:ctx.lang.nav.photos ctx
    [
      Card.view [ upload ctx (Path.link Path.admin_photos ()) ];
      (match photos with
      | [] -> p [ txt ctx.lang.photos.no_photos_yet ]
      | photos ->
          Part.Photo.grid ctx
            ~link:(fun (p : _ D.Photo.t) -> Path.link Path.admin_photo p.id)
            photos);
    ]

let view focus ((p : D.Photo.id D.Photo.t), uploader) (ctx : Common.Context.t) =
  Layout.admin ~title:(Part.Photo.alt ctx p)
    ~actions:
      (Part.Photo.downloads ctx p
      @ [
          Delete.standalone ~label:ctx.lang.photos.delete_photo
            (Delete.make ~id:"photo" (Path.link Path.admin_photo_delete p.id))
            ~csrf:ctx.csrf;
        ])
    ctx
    [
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
