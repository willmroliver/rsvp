open Petrol
open Petrol.Sqlite3
open Sql
open Table.Photo
module D = Domain
module W = Wire.Photo.Model
module Errors = Encoding.Error

type db = Caqti_lwt.connection

let select () =
  Query.select
    Expr.
      [
        id;
        digest;
        nullable uploader_id;
        format;
        width;
        height;
        nullable taken;
        nullable caption;
      ]
    ~from:table
  |> Query.order_by id ~direction:`ASC

let decode (key, (name, (uploader, (kind, (w, (h, (at, (text, ())))))))) =
  let open Encoding.Decode in
  let invalid field r =
    Result.map_error (fun e -> Errors.one field (Invalid e)) r
  in
  let+ format = invalid "format" (Wire.Photo.format_codec.decode kind)
  and+ taken =
    invalid "taken"
      ((Encoding.Field.optional Wire.Calendar.codec).decode (opt at))
  and+ caption = Wire.Photo.decode [ (W.name Caption, opt text) ] in
  ({
     id = D.Photo.Id key;
     digest = name;
     uploader = Option.map (fun u -> D.User.Id u) uploader;
     format;
     dims = { width = w; height = h };
     taken;
     caption;
   }
    : _ D.Photo.t)

let list ~db = select () |> collect db decode

let get ~db p =
  select () |> Query.where Expr.(id = i (D.Photo.id_to_int p)) |> find db decode

let of_digest ~db d =
  select ()
  |> Query.where Expr.(digest = s d)
  |> collect db decode
  |> Lwt_result.map (function p :: _ -> Some p | [] -> None)

let of_uploader ~db u =
  select ()
  |> Query.where Expr.(uploader_id = i (D.User.id_to_int u))
  |> collect db decode

let insert ~db (p : D.Photo.draft D.Photo.t) =
  Query.insert ~table
    ~values:
      [
        Expr.(digest := s p.digest);
        Option.fold ~none:(Expr.unset uploader_id)
          ~some:(fun u -> Expr.(uploader_id := i (D.User.id_to_int u)))
          p.uploader;
        Expr.(format := s (Wire.Photo.format_codec.encode p.format));
        Expr.(width := i p.dims.width);
        Expr.(height := i p.dims.height);
        maybe taken (Option.map Wire.Calendar.codec.encode p.taken);
        maybe caption (Option.map D.Text.to_string p.caption);
      ]
  |> Sql.insert db
  |> Lwt_result.map (fun n -> D.Photo.Id n)

let update ~db (p : D.Photo.id D.Photo.t) =
  Query.update ~table
    ~set:[ maybe caption (Option.map D.Text.to_string p.caption) ]
  |> Query.where Expr.(id = i (D.Photo.id_to_int p.id))
  |> exec db

let delete ~db p =
  Query.delete ~from:table
  |> Query.where Expr.(id = i (D.Photo.id_to_int p))
  |> exec db

let of_ids ~db ids =
  select ()
  |> Query.where (one_of id (List.map D.Photo.id_to_int ids))
  |> collect db decode
