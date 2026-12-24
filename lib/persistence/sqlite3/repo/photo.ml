open Petrol
open Petrol.Sqlite3
open Sql
open Table.Photo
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
  and+ digest =
    invalid "digest"
      (Option.to_result ~none:("not a digest: " ^ name)
         (Domain.Photo.digest name))
  and+ taken =
    invalid "taken"
      ((Encoding.Field.optional Wire.Calendar.codec).decode (opt at))
  and+ caption =
    Wire.Photo.decode [ (Wire.Photo.Model.name Caption, opt text) ]
  in
  ({
     id = Domain.Photo.Id.of_int key;
     digest;
     uploader = Option.map Domain.User.Id.of_int uploader;
     format;
     dims = { width = w; height = h };
     taken;
     caption;
   }
    : _ Domain.Photo.t)

let joined () =
  let key, key_ref = Expr.as_ id ~name:"photo_pk" in
  let name, name_ref = Expr.as_ digest ~name:"digest" in
  let by, by_ref = Expr.as_ (Expr.nullable uploader_id) ~name:"uploader_id" in
  let kind, kind_ref = Expr.as_ format ~name:"format" in
  let w, w_ref = Expr.as_ width ~name:"width" in
  let h, h_ref = Expr.as_ height ~name:"height" in
  let at, at_ref = Expr.as_ (Expr.nullable taken) ~name:"taken" in
  let text, text_ref =
    Expr.as_ (Expr.nullable caption) ~name:(Wire.Photo.Model.name Caption)
  in
  ( Query.select Expr.[ key; name; by; kind; w; h; at; text ] ~from:table,
    key_ref,
    Expr.[ key_ref; name_ref; by_ref; kind_ref; w_ref; h_ref; at_ref; text_ref ]
  )

let list ~db = select () |> collect db decode

let outside ~db album =
  select ()
  |> Query.where
       Expr.(
         not
           (in_ id
              (Query.select
                 [ Table.Album_photo.photo_id ]
                 ~from:Table.Album_photo.table
              |> Query.where
                   Expr.(
                     Table.Album_photo.album_id
                     = i (Domain.Photo.Album.Id.to_int album)))))
  |> collect db decode
  |> Lwt_result.map Domain.Photo.chronological

let get ~db p =
  select ()
  |> Query.where Expr.(id = i (Domain.Photo.Id.to_int p))
  |> find db decode

let of_digest ~db (d : Domain.Photo.digest) =
  select ()
  |> Query.where Expr.(digest = s (d :> string))
  |> collect db decode
  |> Lwt_result.map (function p :: _ -> Some p | [] -> None)

let of_uploaders ~db users =
  select ()
  |> Query.where (one_of uploader_id (List.map Domain.User.Id.to_int users))
  |> collect db decode

let during ~db span =
  Lwt_result.map (List.filter (Domain.Photo.during span)) (list ~db)

let unfiled ~db =
  select ()
  |> Query.where
       Expr.(
         not
           (in_ id
              (Query.select
                 [ Table.Album_photo.photo_id ]
                 ~from:Table.Album_photo.table)))
  |> collect db decode
  |> Lwt_result.map Domain.Photo.chronological

let uploads ~db =
  let* counts =
    Query.select Expr.[ uploader_id; count_star ] ~from:table
    |> Query.where (Expr.is_not_null uploader_id)
    |> Query.group_by Expr.[ uploader_id ]
    |> collect db (fun (u, (n, ())) -> Ok (Domain.User.Id.of_int u, n))
  in
  let+ households = Households.list ~db in
  List.filter_map
    (fun (h : Domain.Household.t) ->
      Option.map
        (fun counts -> (h, counts))
        (Proof.Lists.of_list
           (List.filter_map
              (fun (u : Domain.User.t) ->
                Option.map (fun n -> (u, n)) (List.assoc_opt u.id counts))
              (Proof.Lists.to_list h.users))))
    households

let insert ~db (p : Domain.Photo.(draft t)) =
  Query.insert ~table
    ~values:
      [
        Expr.(digest := s (p.digest :> string));
        Option.fold ~none:(Expr.unset uploader_id)
          ~some:(fun u -> Expr.(uploader_id := i (Domain.User.Id.to_int u)))
          p.uploader;
        Expr.(format := s (Wire.Photo.format_codec.encode p.format));
        Expr.(width := i p.dims.width);
        Expr.(height := i p.dims.height);
        maybe taken (Option.map Wire.Calendar.codec.encode p.taken);
        maybe caption (Option.map Domain.Text.to_string p.caption);
      ]
  |> Sql.insert db
  |> Lwt_result.map Domain.Photo.Id.of_int

let update ~db (p : Domain.Photo.(id t)) =
  Query.update ~table
    ~set:[ maybe caption (Option.map Domain.Text.to_string p.caption) ]
  |> Query.where Expr.(id = i (Domain.Photo.Id.to_int p.id))
  |> exec db

let delete ~db p =
  Query.delete ~from:table
  |> Query.where Expr.(id = i (Domain.Photo.Id.to_int p))
  |> exec db

let of_ids ~db ids =
  select ()
  |> Query.where (one_of id (List.map Domain.Photo.Id.to_int ids))
  |> collect db decode
