open Petrol
open Petrol.Sqlite3
open Sql

type db = Caqti_lwt.connection

type link = {
  table : table_name;
  album : int Expr.t;
  other : int Expr.t;
  key : int -> Domain.Photo.Album.key;
  id : Domain.Photo.Album.key -> int option;
}

let links =
  [
    {
      table = Table.Album_user.table;
      album = Table.Album_user.album_id;
      other = Table.Album_user.user_id;
      key = (fun n -> Guest (Domain.User.Id.of_int n));
      id = (function Guest u -> Some (Domain.User.Id.to_int u) | _ -> None);
    };
    {
      table = Table.Album_household.table;
      album = Table.Album_household.album_id;
      other = Table.Album_household.household_id;
      key = (fun n -> Household (Domain.Household.Id.of_int n));
      id =
        (function
        | Household h -> Some (Domain.Household.Id.to_int h)
        | _ -> None);
    };
    {
      table = Table.Album_event.table;
      album = Table.Album_event.album_id;
      other = Table.Album_event.event_id;
      key = (fun n -> Invitees (Domain.Event.Id.of_int n));
      id =
        (function Invitees e -> Some (Domain.Event.Id.to_int e) | _ -> None);
    };
    {
      table = Table.Album_form.table;
      album = Table.Album_form.album_id;
      other = Table.Album_form.form_id;
      key = (fun n -> Asked (Domain.Form.Id.of_int n));
      id = (function Asked f -> Some (Domain.Form.Id.to_int f) | _ -> None);
    };
  ]

let keys ~db albums =
  Lwt_result.map List.concat
    (Port.all
       (fun l ->
         Query.select Expr.[ l.album; l.other ] ~from:l.table
         |> Query.where (one_of l.album albums)
         |> collect db (fun (a, (n, ())) ->
             Ok (Domain.Photo.Album.Id.of_int a, l.key n)))
       links)

let assemble ~db rows =
  let* texts = Texts.of_ids ~db (List.concat_map Album.texts rows) in
  let* keys =
    keys ~db
      (List.map (fun r -> Domain.Photo.Album.Id.to_int (Album.key r)) rows)
  in
  Lwt.return
    (corrupt (Encoding.Decode.all (List.map (Album.decode texts keys) rows)))

let list ~db = Lwt_result.bind (Album.list ~db) (assemble ~db)
let of_ids ~db ids = Lwt_result.bind (Album.of_ids ~db ids) (assemble ~db)

let reaches person =
  let linked l = Query.select Expr.[ l.album ] ~from:l.table in
  let any matches =
    List.fold_left (fun e l -> Expr.(e || matches l)) Expr.false_ links
  in
  Expr.(
    Table.Album.access
    <> s (Wire.Photo.Album.access_codec.encode Domain.Photo.Album.Hidden)
    && ((not (any (fun l -> in_ Table.Album.id (linked l))))
       || any (fun l ->
           in_ Table.Album.id
             (linked l
             |> Query.where (one_of l.other (List.filter_map l.id person))))))

let of_person ~db ?photo person =
  let held = Option.fold ~none:Expr.true_ ~some:Album.holding photo in
  Lwt_result.bind
    (Album.reaching ~db Expr.(reaches person && held))
    (assemble ~db)

let get ~db a =
  let* row = Album.get ~db a in
  let* albums = assemble ~db [ row ] in
  Lwt.return (Option.to_result ~none:Error.Not_found (List.nth_opt albums 0))

let audience ~db a (audience : Domain.Photo.Album.audience) =
  let keys = (Wire.User.group_codec Encoding.Codec.identity).encode audience in
  Port.each
    (fun l ->
      replace db l.table
        (l.album, Domain.Photo.Album.Id.to_int a)
        (l.other, List.filter_map l.id keys))
    links

let insert ~db (a : _ Domain.Photo.Album.t) =
  transaction db (fun () ->
      let* title = Texts.insert ~db a.title in
      let* description = Texts.save ~db None a.description in
      let* id = Album.insert ~db a (title, description) in
      let+ () = audience ~db id a.audience in
      id)

let update ~db (a : Domain.Photo.Album.(id t)) =
  transaction db (fun () ->
      let* title, (details, _) = Album.get ~db a.id in
      let title = Domain.Localised.Id.of_int title in
      let* () = Texts.update ~db { id = title; text = a.title } in
      let* description =
        Texts.save ~db
          (Option.map Domain.Localised.Id.of_int details)
          a.description
      in
      let* () = Album.update ~db a (title, description) in
      let* () = audience ~db a.id a.audience in
      Texts.delete_unused ~db)

let delete ~db a =
  transaction db (fun () ->
      let* () = Album.delete ~db a in
      Texts.delete_unused ~db)
