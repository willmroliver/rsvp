open Petrol
open Petrol.Sqlite3
open Sql
module T = Table.Photo
module Errors = Encoding.Error

type db = Caqti_lwt.connection

let columns =
  Expr.
    [
      T.id;
      T.digest;
      nullable T.uploader_id;
      T.format;
      T.width;
      T.height;
      nullable T.taken;
      nullable T.caption;
    ]

let select () =
  Query.select columns ~from:T.table |> Query.order_by T.id ~direction:`ASC

let decode
    ( id,
      ( digest,
        (uploader_id, (format, (width, (height, (taken, (caption, ())))))) ) ) =
  let open Encoding.Decode in
  let invalid field r =
    Result.map_error (fun e -> Errors.one field (Invalid e)) r
  in
  let+ format = invalid "format" (Wire.Photo.format_codec.decode format)
  and+ digest =
    invalid "digest"
      (Option.to_result
         ~none:("not a digest: " ^ digest)
         (Domain.Photo.digest digest))
  and+ taken =
    invalid "taken"
      ((Encoding.Field.optional Wire.Calendar.codec).decode (opt taken))
  and+ caption =
    Wire.Photo.decode [ (Wire.Photo.Model.name Caption, opt caption) ]
  in
  ({
     id = Domain.Photo.Id.of_int id;
     digest;
     uploader = Option.map Domain.User.Id.of_int uploader_id;
     format;
     dims = { width; height };
     taken;
     caption;
   }
    : _ Domain.Photo.t)

let taken_order = Expr.[ is_null T.taken; T.taken; T.id ]

let in_album album =
  Expr.in_ T.id
    (Query.select [ Table.Album_photo.photo_id ] ~from:Table.Album_photo.table
    |> Query.where Expr.(Table.Album_photo.album_id = album))

let album a = Expr.i (Domain.Photo.Album.Id.to_int a)

let shown : Domain.Photo.filter -> bool Expr.t = function
  | Everything -> Expr.true_
  | Uploaded_by u -> Expr.(T.uploader_id = i (Domain.User.Id.to_int u))
  | Household h ->
      Expr.in_ T.uploader_id
        (Query.select [ Table.User.id ] ~from:Table.User.table
        |> Query.where
             Expr.(Table.User.household_id = i (Domain.Household.Id.to_int h)))
  | During e ->
      Expr.exists
        (Query.select [ Table.Event.id ] ~from:Table.Event.table
        |> Query.where
             Expr.(
               Table.Event.id = i (Domain.Event.Id.to_int e)
               && T.taken >= Table.Event.starts
               && T.taken <= Table.Event.ends))
  | Album a -> in_album (album a)
  | Answered f ->
      Expr.in_ T.id
        (Query.select
           [ Table.Answer_photo.photo_id ]
           ~from:Table.Answer_photo.table
        |> Query.where
             (Expr.in_ Table.Answer_photo.question_id (Question.ids_of_form f))
        )
  | Users u -> Expr.in_ T.id (Photo_user.showing u)

let all ~db filter =
  select ()
  |> Query.where (shown filter)
  |> Query.order_by_ taken_order
  |> collect db decode

let list ~db filter args =
  Sql.page db T.table ~where:(shown filter)
    (select () |> Query.order_by_ taken_order)
    decode args

let around ~db filter p =
  let nearest direction w =
    select ()
    |> Query.where Expr.(shown filter && w)
    |> Query.order_by_ ~direction taken_order
    |> Query.limit (Expr.i 1)
    |> collect db decode
    |> Lwt_result.map (function p :: _ -> Some p | [] -> None)
  in
  let* here = nearest `ASC Expr.(T.id = i (Domain.Photo.Id.to_int p)) in
  match here with
  | None -> Lwt_result.return None
  | Some (c : _ Domain.Photo.t) ->
      let k = Expr.i (Domain.Photo.Id.to_int c.id) in
      let before, after =
        match c.taken with
        | Some t ->
            let t = Expr.s (Wire.Calendar.codec.encode t) in
            Expr.
              ( is_not_null T.taken && (T.taken < t || (T.taken = t && T.id < k)),
                is_null T.taken || T.taken > t || (T.taken = t && T.id > k) )
        | None ->
            Expr.(is_not_null T.taken || T.id < k, is_null T.taken && T.id > k)
      in
      let* b = nearest `DESC before in
      let+ a = nearest `ASC after in
      Some (b, a)

let outside ~db a args =
  Sql.page db T.table
    ~where:(Expr.not (in_album (album a)))
    (select () |> Query.order_by_ taken_order)
    decode args

let get ~db p =
  select ()
  |> Query.where Expr.(T.id = i (Domain.Photo.Id.to_int p))
  |> find db decode

let of_digest ~db (d : Domain.Photo.digest) =
  select ()
  |> Query.where Expr.(T.digest = s (d :> string))
  |> collect db decode
  |> Lwt_result.map (function p :: _ -> Some p | [] -> None)

let filed =
  Expr.in_ T.id
    (Query.select [ Table.Album_photo.photo_id ] ~from:Table.Album_photo.table)

let unfiled ~db =
  select ()
  |> Query.where (Expr.not filed)
  |> Query.order_by_ taken_order
  |> collect db decode

let unfiled_of_ids ~db ids =
  select ()
  |> Query.where
       Expr.((not filed) && one_of T.id (List.map Domain.Photo.Id.to_int ids))
  |> collect db decode

let uploads ~db =
  let* counts =
    Query.select Expr.[ T.uploader_id; count_star ] ~from:T.table
    |> Query.where (Expr.is_not_null T.uploader_id)
    |> Query.group_by Expr.[ T.uploader_id ]
    |> collect db (fun (u, (n, ())) -> Ok (Domain.User.Id.of_int u, n))
  in
  let+ households = Households.of_users ~db (List.map fst counts) in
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
  Query.insert ~table:T.table
    ~values:
      [
        Expr.(T.digest := s (p.digest :> string));
        Option.fold ~none:(Expr.unset T.uploader_id)
          ~some:(fun u -> Expr.(T.uploader_id := i (Domain.User.Id.to_int u)))
          p.uploader;
        Expr.(T.format := s (Wire.Photo.format_codec.encode p.format));
        Expr.(T.width := i p.dims.width);
        Expr.(T.height := i p.dims.height);
        maybe T.taken (Option.map Wire.Calendar.codec.encode p.taken);
        maybe T.caption (Option.map Domain.Text.to_string p.caption);
      ]
  |> Sql.insert db
  |> Lwt_result.map Domain.Photo.Id.of_int

let update ~db (p : Domain.Photo.(id t)) =
  Query.update ~table:T.table
    ~set:[ maybe T.caption (Option.map Domain.Text.to_string p.caption) ]
  |> Query.where Expr.(T.id = i (Domain.Photo.Id.to_int p.id))
  |> exec db

let delete ~db p =
  Query.delete ~from:T.table
  |> Query.where Expr.(T.id = i (Domain.Photo.Id.to_int p))
  |> exec db

let of_ids ~db ids =
  select ()
  |> Query.where (one_of T.id (List.map Domain.Photo.Id.to_int ids))
  |> Query.order_by_ taken_order
  |> collect db decode
