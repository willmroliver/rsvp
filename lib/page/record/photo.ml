open Platform.Ui

include Spec.Make (struct
  include Domain.Photo
  include Wire.Photo.Model

  type lang = Lang.t

  let words (l : Lang.t) = l.words

  let label : type a. Lang.t -> a field -> string =
   fun l -> function Caption -> l.photos.caption

  let widget : type a. Lang.t -> a field -> a Widget.t =
   fun _ -> function Caption -> Input { kind = Text; placeholder = "" }

  let show : type a. Lang.t -> a field -> a -> string =
   fun _ -> function Caption -> Spec.optional Domain.Text.to_string
end)

let taken (l : Lang.t) (d : Domain.Calendar.datetime) =
  Event.date l d.date ^ ", " ^ Event.time d.time

let credit (l : Lang.t) (p : _ Domain.Photo.t) uploader =
  ( l.photos.uploaded_by,
    Option.fold ~none:l.photos.unknown ~some:Domain.User.full_name uploader )
  :: Option.fold ~none:[]
       ~some:(fun d -> [ (l.photos.taken, taken l d) ])
       p.taken

let details (l : Lang.t) (p : _ Domain.Photo.t) uploader =
  credit l p uploader
  @ [
      ( l.photos.size,
        l.photos.dimensions ~width:p.dims.width ~height:p.dims.height );
      ( l.photos.format,
        String.uppercase_ascii (Wire.Photo.format_codec.encode p.format) );
    ]

let name (l : Lang.t) (p : _ Domain.Photo.t) =
  match (p.caption, p.taken) with
  | Some c, _ -> Domain.Text.to_string c
  | None, Some d -> taken l d
  | None, None -> l.photos.photo
