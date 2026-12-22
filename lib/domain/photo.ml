type id = Id of int
type draft = unit

let id_to_int (Id id) = id

type size = Xs | Sm | Md | Lg | Xl

let sizes = [ Xs; Sm; Md; Lg; Xl ]

let edge = function
  | Xs -> Some 480
  | Sm -> Some 1280
  | Md -> Some 2048
  | Lg -> Some 2880
  | Xl -> None

type format = Jpeg | Heic | Png | Webp | Avif

let formats = [ Jpeg; Heic; Png; Webp; Avif ]

type dims = { width : int; height : int }

let fit size dims =
  let long = max dims.width dims.height in
  match edge size with
  | Some e when e < long ->
      {
        width = max 1 (dims.width * e / long);
        height = max 1 (dims.height * e / long);
      }
  | Some _ | None -> dims

type 'id t = {
  id : 'id;
  digest : string;
  uploader : User.id option;
  format : format;
  dims : dims;
  taken : Calendar.datetime option;
  caption : Text.t option;
}

type _ field = Caption : Text.t option field
type any = Any : _ field -> any

let all = [ Any Caption ]
let get : type a. _ t -> a field -> a = fun p -> function Caption -> p.caption

let during (span : Calendar.span) p =
  Option.bind p.taken (fun taken ->
      match
        (Calendar.compare span.from taken, Calendar.compare taken span.until)
      with
      | (LT | Eq), (LT | Eq) -> Some p
      | _ -> None)
