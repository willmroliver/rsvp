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

let taken_order = Expr.[ is_null taken; taken; id ]

let shown :
    ( Domain.User.t,
      Domain.Household.t,
      _ Domain.Event.t,
      _ Domain.Photo.Album.t,
      _ Domain.Form.t )
    Domain.Photo.within ->
    bool Expr.t = function
  | Everything -> Expr.true_
  | Uploaded_by u -> Expr.(uploader_id = i (Domain.User.Id.to_int u.id))
  | Household h ->
      one_of uploader_id
        (List.map
           (fun (u : Domain.User.t) -> Domain.User.Id.to_int u.id)
           (Proof.Lists.to_list h.users))
  | During e ->
      Expr.(
        taken >= s (Wire.Calendar.codec.encode e.schedule.from)
        && taken <= s (Wire.Calendar.codec.encode e.schedule.until))
  | Album a ->
      Expr.in_ id
        (Query.select
           [ Table.Album_photo.photo_id ]
           ~from:Table.Album_photo.table
        |> Query.where
             Expr.(
               Table.Album_photo.album_id
               = i (Domain.Photo.Album.Id.to_int a.id)))
  | Answered f ->
      Expr.in_ id
        (Query.select
           [ Table.Answer_photo.photo_id ]
           ~from:Table.Answer_photo.table
        |> Query.where
             (Expr.in_ Table.Answer_photo.question_id
                (Question.ids_of_form f.id)))

let within ~db subject =
  select ()
  |> Query.where (shown subject)
  |> Query.order_by_ taken_order
  |> collect db decode

let page ~db subject args =
  Sql.page db table ~where:(shown subject)
    (select () |> Query.order_by_ taken_order)
    decode args

let around ~db subject p =
  let nearest direction w =
    select ()
    |> Query.where Expr.(shown subject && w)
    |> Query.order_by_ ~direction taken_order
    |> Query.limit (Expr.i 1)
    |> collect db decode
    |> Lwt_result.map (function p :: _ -> Some p | [] -> None)
  in
  let* here = nearest `ASC Expr.(id = i (Domain.Photo.Id.to_int p)) in
  match here with
  | None -> Lwt_result.return None
  | Some (c : _ Domain.Photo.t) ->
      let k = Expr.i (Domain.Photo.Id.to_int c.id) in
      let before, after =
        match c.taken with
        | Some t ->
            let t = Expr.s (Wire.Calendar.codec.encode t) in
            Expr.
              ( is_not_null taken && (taken < t || (taken = t && id < k)),
                is_null taken || taken > t || (taken = t && id > k) )
        | None -> Expr.(is_not_null taken || id < k, is_null taken && id > k)
      in
      let* b = nearest `DESC before in
      let+ a = nearest `ASC after in
      Some (b, a)

let outside ~db a args =
  Sql.page db table
    ~where:
      (Expr.not
         (Expr.in_ id
            (Query.select
               [ Table.Album_photo.photo_id ]
               ~from:Table.Album_photo.table
            |> Query.where
                 Expr.(
                   Table.Album_photo.album_id
                   = i (Domain.Photo.Album.Id.to_int a)))))
    (select () |> Query.order_by_ taken_order)
    decode args

let get ~db p =
  select ()
  |> Query.where Expr.(id = i (Domain.Photo.Id.to_int p))
  |> find db decode

let of_digest ~db (d : Domain.Photo.digest) =
  select ()
  |> Query.where Expr.(digest = s (d :> string))
  |> collect db decode
  |> Lwt_result.map (function p :: _ -> Some p | [] -> None)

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
