open Petrol
open Petrol.Sqlite3
open Sql
module D = Domain
module A = D.Photo.Album

type db = Caqti_lwt.connection

type link = {
  table : table_name;
  album : int Expr.t;
  other : int Expr.t;
  group : int -> A.group;
  id : A.group -> int option;
}

let links =
  [
    {
      table = Table.Album_user.table;
      album = Table.Album_user.album_id;
      other = Table.Album_user.user_id;
      group = (fun n -> User (D.User.Id n));
      id = (function User u -> Some (D.User.id_to_int u) | _ -> None);
    };
    {
      table = Table.Album_household.table;
      album = Table.Album_household.album_id;
      other = Table.Album_household.household_id;
      group = (fun n -> Household (D.Household.Id n));
      id =
        (function Household h -> Some (D.Household.id_to_int h) | _ -> None);
    };
    {
      table = Table.Album_event.table;
      album = Table.Album_event.album_id;
      other = Table.Album_event.event_id;
      group = (fun n -> Event (D.Event.Id n));
      id = (function Event e -> Some (D.Event.id_to_int e) | _ -> None);
    };
    {
      table = Table.Album_form.table;
      album = Table.Album_form.album_id;
      other = Table.Album_form.form_id;
      group = (fun n -> Form (D.Form.Id n));
      id = (function Form f -> Some (D.Form.id_to_int f) | _ -> None);
    };
  ]

let groups ~db albums =
  Lwt_result.map List.concat
    (Port.all
       (fun l ->
         Query.select Expr.[ l.album; l.other ] ~from:l.table
         |> Query.where (one_of l.album albums)
         |> collect db (fun (a, (n, ())) -> Ok (A.Id a, l.group n)))
       links)

let assemble ~db rows =
  let* texts = Texts.of_ids ~db (List.concat_map Album.texts rows) in
  let* groups =
    groups ~db (List.map (fun r -> A.id_to_int (Album.key r)) rows)
  in
  Lwt.return
    (corrupt (Encoding.Decode.all (List.map (Album.decode texts groups) rows)))

let list ~db = Lwt_result.bind (Album.list ~db) (assemble ~db)

let get ~db a =
  let* row = Album.get ~db a in
  let* albums = assemble ~db [ row ] in
  Lwt.return (Option.to_result ~none:Error.Not_found (List.nth_opt albums 0))

let audience ~db a (audience : A.audience) =
  let groups = A.groups audience in
  Port.each
    (fun l ->
      let* () =
        Query.delete ~from:l.table
        |> Query.where Expr.(l.album = i (A.id_to_int a))
        |> exec db
      in
      Port.each
        (fun n ->
          Query.insert ~table:l.table
            ~values:Expr.[ l.album := i (A.id_to_int a); l.other := i n ]
          |> exec db)
        (List.filter_map l.id groups))
    links

let insert ~db (a : _ A.t) =
  transaction db (fun () ->
      let* title = Texts.insert ~db a.title in
      let* description =
        Option.fold ~none:(Lwt_result.return None)
          ~some:(fun d -> Lwt_result.map Option.some (Texts.insert ~db d))
          a.description
      in
      let* id = Album.insert ~db a (title, description) in
      let+ () = audience ~db id a.audience in
      id)

let update ~db (a : A.id A.t) =
  transaction db (fun () ->
      let* title, (details, _) = Album.get ~db a.id in
      let title = D.Localised.Id title in
      let* () = Texts.update ~db { id = title; text = a.title } in
      let* description =
        match
          (Option.map (fun d -> D.Localised.Id d) details, a.description)
        with
        | Some d, Some text ->
            Lwt_result.map
              (fun () -> Some d)
              (Texts.update ~db { id = d; text })
        | None, Some text -> Lwt_result.map Option.some (Texts.insert ~db text)
        | _, None -> Lwt_result.return None
      in
      let* () = Album.update ~db a (title, description) in
      let* () = audience ~db a.id a.audience in
      Texts.delete_unused ~db)

let delete ~db a =
  transaction db (fun () ->
      let* () = Album.delete ~db a in
      Texts.delete_unused ~db)
