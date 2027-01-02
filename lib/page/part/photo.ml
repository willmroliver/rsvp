open Tyxml.Html

let style = Css.photo
let file (p : _ Domain.Photo.t) = Path.link Path.original (Wire.Photo.file p)

let source ?format (ctx : Common.Context.t) size p =
  Platform.Cloudflare.Images.path ?format ctx.images (Domain.Photo.edge size)
    (file p)

let alt (ctx : Common.Context.t) (p : _ Domain.Photo.t) =
  Option.fold ~none:ctx.lang.photos.photo ~some:Domain.Text.to_string p.caption

let image ~sizes (ctx : Common.Context.t) (p : _ Domain.Photo.t) =
  img
    ~src:(Path.to_string (source ctx Md p))
    ~alt:(alt ctx p)
    ~a:
      [
        a_srcset
          (List.map
             (fun size ->
               `Url_width
                 ( Path.to_string (source ctx size p),
                   (Domain.Photo.fit size p.dims).width ))
             Domain.Photo.sizes);
        a_img_sizes [ sizes ];
        a_width p.dims.width;
        a_height p.dims.height;
        a_loading `Lazy;
        a_decoding `Async;
        Css.cls Css.photo_image;
      ]
    ()

let grid ctx ~link photos =
  ul
    ~a:[ Css.cls style ]
    (List.map
       (fun (p : _ Domain.Photo.t) ->
         li
           [
             a
               ~a:[ a_href (Path.to_string (link p)) ]
               [ image ~sizes:"(min-width: 48rem) 12rem, 33vw" ctx p ];
           ])
       photos)

let view ctx p =
  div ~a:[ Css.cls Css.photo_view ] [ image ~sizes:"min(100vw, 64rem)" ctx p ]

let downloads (ctx : Common.Context.t) (p : _ Domain.Photo.t) =
  Platform.Ui.Menu.view ~id:"downloads"
    [ Platform.Ui.Icon.(view Download); txt ctx.lang.words.download ]
    [
      Platform.Ui.Forms.button_link
        ~a:[ a_download (Some (Wire.Photo.name (Wire.Photo.file p))) ]
        (file p)
        [ txt ctx.lang.photos.download_original ];
      Platform.Ui.Forms.button_link
        ~a:[ a_download (Some ((p.digest :> string) ^ ".jpeg")) ]
        (source ~format:"jpeg" ctx Xl p)
        [ txt ctx.lang.photos.download_jpeg ];
    ]

let accept =
  List.map Wire.Photo.kind Domain.Photo.formats @ [ ".heic"; ".heif" ]

let upload ?label (ctx : Common.Context.t) action =
  Platform.Ui.Upload.view ~words:ctx.lang.words ~csrf:ctx.csrf ~action
    ~name:Wire.Photo.upload
    ~label:(Option.value ~default:ctx.lang.photos.choose_photos label)
    ~accept

let pick ?(kind = `Checkbox) ?(selected = []) (ctx : Common.Context.t) ~name
    photos =
  ul
    ~a:[ Css.cls style; a_user_data "pick" "" ]
    (List.map
       (fun (p : _ Domain.Photo.t) ->
         let value = Wire.Photo.id_codec.encode p.id in
         li
           [
             label
               [
                 input
                   ~a:
                     ([
                        a_input_type kind;
                        a_name name;
                        a_value value;
                        a_aria "label" [ alt ctx p ];
                      ]
                     @ if List.mem value selected then [ a_checked () ] else []
                     )
                   ();
                 image ~sizes:"(min-width: 48rem) 12rem, 33vw" ctx p;
               ];
           ])
       photos)

let step (ctx : Common.Context.t) ~link icon label = function
  | Some (p : _ Domain.Photo.t) ->
      [
        Platform.Ui.Forms.button_link
          ~classes:[ Platform.Ui.Forms.Class.quiet ]
          ~a:[ a_aria "label" [ label ]; a_title label ]
          (link p)
          [ Platform.Ui.Icon.view icon ];
      ]
  | None -> []

let steps (ctx : Common.Context.t) ~link before after =
  Platform.Ui.Stack.view ~dir:Row ~spread:true
    [
      div (step ctx ~link ChevronLeft ctx.lang.words.previous before);
      div (step ctx ~link ChevronRight ctx.lang.words.next after);
    ]

let limit = Encoding.Listing.Limit.clamp 60

let pages path ?keep (ctx : Common.Context.t) page =
  Platform.Ui.Pager.view ?keep ~words:ctx.lang.words path page

let with_selection selection path =
  Path.with_query (Wire.Photo.selection_query selection) path

let answered (ctx : Common.Context.t) ~label ~name kept =
  fieldset
    ~legend:(legend [ txt label ])
    ((match kept with
       | [] -> []
       | kept ->
           [
             p [ small [ txt ctx.lang.photos.keep_these ] ];
             pick ctx ~name
               ~selected:
                 (List.map
                    (fun (p : _ Domain.Photo.t) ->
                      Wire.Photo.id_codec.encode p.id)
                    kept)
               kept;
           ])
    @ [
        Platform.Ui.Upload.input ~words:ctx.lang.words ~name
          ~label:ctx.lang.photos.add_photos ~accept ();
      ])
