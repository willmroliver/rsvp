open Petrol
open Petrol.Sqlite3
open Sql

type db = Caqti_lwt.connection

type link = {
  table : table_name;
  album : int Expr.t;
  other : int Expr.t;
  group : int -> Domain.Photo.Album.group;
  id : Domain.Photo.Album.group -> int option;
}

let links =
  [
    {
      table = Table.Album_user.table;
      album = Table.Album_user.album_id;
      other = Table.Album_user.user_id;
      group = (fun n -> User (Domain.User.Id.of_int n));
      id = (function User u -> Some (Domain.User.Id.to_int u) | _ -> None);
    };
    {
      table = Table.Album_household.table;
      album = Table.Album_household.album_id;
      other = Table.Album_household.household_id;
      group = (fun n -> Household (Domain.Household.Id.of_int n));
      id =
        (function
        | Household h -> Some (Domain.Household.Id.to_int h)
        | _ -> None);
    };
    {
      table = Table.Album_event.table;
      album = Table.Album_event.album_id;
      other = Table.Album_event.event_id;
      group = (fun n -> Event (Domain.Event.Id.of_int n));
      id = (function Event e -> Some (Domain.Event.Id.to_int e) | _ -> None);
    };
    {
      table = Table.Album_form.table;
      album = Table.Album_form.album_id;
      other = Table.Album_form.form_id;
      group = (fun n -> Form (Domain.Form.Id.of_int n));
      id = (function Form f -> Some (Domain.Form.Id.to_int f) | _ -> None);
    };
  ]

let groups ~db albums =
  Lwt_result.map List.concat
    (Port.all
       (fun l ->
         Query.select Expr.[ l.album; l.other ] ~from:l.table
         |> Query.where (one_of l.album albums)
         |> collect db (fun (a, (n, ())) ->
             Ok (Domain.Photo.Album.Id.of_int a, l.group n)))
       links)

let assemble ~db rows =
  let* texts = Texts.of_ids ~db (List.concat_map Album.texts rows) in
  let* groups =
    groups ~db
      (List.map (fun r -> Domain.Photo.Album.Id.to_int (Album.key r)) rows)
  in
  Lwt.return
    (corrupt (Encoding.Decode.all (List.map (Album.decode texts groups) rows)))

let list ~db = Lwt_result.bind (Album.list ~db) (assemble ~db)

let of_person ~db ?photo person =
  let+ albums =
    match photo with
    | None -> list ~db
    | Some p -> Lwt_result.bind (Album.holding ~db p) (assemble ~db)
  in
  List.filter
    (fun a ->
      match Domain.Photo.Album.reach person a with
      | Hidden -> false
      | Viewing | Sharing -> true)
    albums

let get ~db a =
  let* row = Album.get ~db a in
  let* albums = assemble ~db [ row ] in
  Lwt.return (Option.to_result ~none:Error.Not_found (List.nth_opt albums 0))

let audience ~db a (audience : Domain.Photo.Album.audience) =
  let groups = Domain.Photo.Album.groups audience in
  Port.each
    (fun l ->
      replace db l.table
        (l.album, Domain.Photo.Album.Id.to_int a)
        (l.other, List.filter_map l.id groups))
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
