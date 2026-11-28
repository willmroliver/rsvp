open Petrol
open Petrol.Sqlite3
open Common
module D = Domain
module H = Wire.Household.Model
module L = Wire.Address.Model
module G = Wire.Guest.Model

let cascade table column =
  Schema.foreign_key ~table
    ~columns:Expr.[ column ]
    ~on_update:`CASCADE ~on_delete:`CASCADE ()

let table, Expr.[ id; name; seats; line_1; line_2; city; country; post_code ] =
  VersionedSchema.declare_table Version.schema ~name:"household"
    Schema.
      [
        field
          ~constraints:[ primary_key ~auto_increment:true () ]
          "id" ~ty:Type.int;
        field (H.name Name) ~ty:Type.text;
        field (H.name Seats) ~constraints:[ not_null () ] ~ty:Type.int;
        field (L.name Line1) ~ty:Type.text;
        field (L.name Line2) ~ty:Type.text;
        field (L.name City) ~ty:Type.text;
        field (L.name Country) ~ty:Type.text;
        field (L.name PostCode) ~ty:Type.text;
      ]

let ( guests,
      Expr.[ guest_id; household_id; first_name; last_name; email; mobile ] ) =
  VersionedSchema.declare_table Version.schema ~name:"guest"
    Schema.
      [
        field
          ~constraints:[ primary_key ~auto_increment:true () ]
          "id" ~ty:Type.int;
        field "household_id"
          ~constraints:[ not_null (); cascade table id ]
          ~ty:Type.int;
        field (G.name FirstName) ~constraints:[ not_null () ] ~ty:Type.text;
        field (G.name LastName) ~constraints:[ not_null () ] ~ty:Type.text;
        field (G.name Email) ~ty:Type.text;
        field (G.name Mobile) ~ty:Type.text;
      ]

let invitations, Expr.[ invited_household; invited_event ] =
  VersionedSchema.declare_table Version.schema ~name:"invitation"
    ~constraints:[ Schema.table_primary_key [ "household_id"; "event_id" ] ]
    Schema.
      [
        field "household_id"
          ~constraints:[ not_null (); cascade table id ]
          ~ty:Type.int;
        field "event_id"
          ~constraints:[ not_null (); cascade Event.table Event.id ]
          ~ty:Type.int;
      ]

let columns =
  [
    (H.name Name, Text name);
    (H.name Seats, Int seats);
    (L.name Line1, Text line_1);
    (L.name Line2, Text line_2);
    (L.name City, Text city);
    (L.name Country, Text country);
    (L.name PostCode, Text post_code);
  ]

let guest_columns =
  [
    (G.name FirstName, Text first_name);
    (G.name LastName, Text last_name);
    (G.name Email, Text email);
    (G.name Mobile, Text mobile);
  ]

let settings
    ( key,
      (name, (seats, (line_1, (line_2, (city, (country, (post_code, ()))))))) )
    =
  Wire.Household.decode
    [
      (H.name Name, opt name);
      (H.name Seats, string_of_int seats);
      (L.name Line1, opt line_1);
      (L.name Line2, opt line_2);
      (L.name City, opt city);
      (L.name Country, opt country);
      (L.name PostCode, opt post_code);
    ]
  |> Result.map (fun s -> (D.Household.Id key, s))

let select () =
  Query.select
    Expr.
      [
        id;
        nullable name;
        seats;
        nullable line_1;
        nullable line_2;
        nullable city;
        nullable country;
        nullable post_code;
      ]
    ~from:table

let select_guests () =
  Query.select
    Expr.[ guest_id; first_name; last_name; nullable email; nullable mobile ]
    ~from:guests

let guest (key, (first_name, (last_name, (email, (mobile, ()))))) =
  Wire.Guest.decode
    [
      (G.name FirstName, first_name);
      (G.name LastName, last_name);
      (G.name Email, opt email);
      (G.name Mobile, opt mobile);
    ]
  |> Result.map (fun (g : _ D.Guest.guest) -> { g with id = D.Guest.Id key })

let by_id h = Expr.(id = i (D.Household.id_to_int h))
let in_household h = Expr.(household_id = i (D.Household.id_to_int h))

let members h =
  Query.select Expr.[ guest_id ] ~from:guests |> Query.where (in_household h)

let invited h =
  Query.select Expr.[ invited_event ] ~from:invitations
  |> Query.where Expr.(invited_household = i (D.Household.id_to_int h))

let assemble ~db (h, settings) =
  let* members =
    select_guests () |> Query.where (in_household h) |> collect db guest
  in
  let* events = invited h |> collect db (fun (e, ()) -> Ok (D.Event.Id e)) in
  match D.Household.make h settings members events with
  | Some h -> Lwt_result.return h
  | None -> Lwt_result.fail (Error.Backend "household outside its seats")

let add ~db h guest =
  Query.insert ~table:guests
    ~values:
      (Expr.(household_id := i (D.Household.id_to_int h))
      :: assignments guest_columns (Wire.Guest.encode guest))
  |> Common.insert db
  |> Lwt_result.map (fun i -> D.Guest.Id i)

let invite ~db h events =
  let* () =
    Query.delete ~from:invitations
    |> Query.where Expr.(invited_household = i (D.Household.id_to_int h))
    |> exec db
  in
  each
    (fun e ->
      Query.insert ~table:invitations
        ~values:
          Expr.
            [
              invited_household := i (D.Household.id_to_int h);
              invited_event := i (D.Event.id_to_int e);
            ]
      |> exec db)
    events

module Repo = struct
  type db = Caqti_lwt.connection

  let get ~db h =
    select ()
    |> Query.where (by_id h)
    |> find db settings
    |> Fun.flip Lwt_result.bind (assemble ~db)

  let of_guest ~db g =
    let* h =
      Query.select Expr.[ household_id ] ~from:guests
      |> Query.where Expr.(guest_id = i (D.Guest.id_to_int g))
      |> find db (fun (h, ()) -> Ok (D.Household.Id h))
    in
    get ~db h

  let page ~db args =
    let* page = Common.page db table (select ()) settings args in
    let* items = map (assemble ~db) page.items in
    Lwt_result.return { page with items }

  let all ~db =
    Lwt_result.bind (select () |> collect db settings) (map (assemble ~db))

  let create ~db founder =
    transaction db (fun () ->
        let* key =
          Query.insert ~table
            ~values:
              (assignments columns (Wire.Household.encode D.Household.default))
          |> Common.insert db
        in
        let h = D.Household.Id key in
        let* _ = add ~db h founder in
        Lwt_result.return h)

  let join ~db (j : D.Household.joining) =
    transaction db (fun () ->
        let* h = get ~db j.household in
        match D.Household.join h j.guest with
        | Some _ -> add ~db j.household j.guest
        | None -> Lwt_result.fail (Error.Conflict "no seats left"))

  let update ~db (h : D.Household.t) =
    transaction db (fun () ->
        let* current = get ~db h.id in
        match D.Household.update current h.settings with
        | Some _ ->
            Query.update ~table
              ~set:(assignments columns (Wire.Household.encode h.settings))
            |> Query.where (by_id h.id)
            |> exec db
        | None -> Lwt_result.fail (Error.Conflict "fewer seats than guests"))

  let delete ~db h =
    Query.delete ~from:table |> Query.where (by_id h) |> exec db
end
