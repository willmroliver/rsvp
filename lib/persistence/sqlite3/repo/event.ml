open Petrol
open Petrol.Sqlite3
open Sql
open Table.Event
module D = Domain
module W = Wire.Event.Model
module L = Wire.Address.Model

type db = Caqti_lwt.connection

let select () =
  Query.select
    Expr.
      [
        id;
        title;
        starts;
        ends;
        venue;
        line_1;
        nullable line_2;
        nullable city;
        nullable country;
        post_code;
        nullable description;
      ]
    ~from:table

let decode
    ( key,
      ( heading,
        ( from,
          ( until,
            (place, (first, (second, (town, (nation, (code, (details, ())))))))
          ) ) ) ) =
  Wire.Event.decode
    [
      (W.name Title, heading);
      (W.name Schedule, from);
      (W.name Schedule, until);
      (W.name Venue, place);
      (L.name Line1, first);
      (L.name Line2, opt second);
      (L.name City, opt town);
      (L.name Country, opt nation);
      (L.name PostCode, code);
      (W.name Description, opt details);
    ]
  |> Result.map (fun (e : _ D.Event.t) -> { e with id = D.Event.Id key })

let values (e : _ D.Event.t) =
  let text = Option.map D.Text.to_string in
  [
    Expr.(title := s (D.Text.to_string e.title));
    Expr.(starts := s (Wire.Calendar.codec.encode e.schedule.from));
    Expr.(ends := s (Wire.Calendar.codec.encode e.schedule.until));
    Expr.(venue := s (D.Text.to_string e.venue));
    maybe line_1 (text e.address.line_1);
    maybe line_2 (text e.address.line_2);
    maybe city (text e.address.city);
    maybe country (text e.address.country);
    maybe post_code (text e.address.post_code);
    maybe description (text e.description);
  ]

let chronological =
  List.sort (fun (a : _ D.Event.t) (b : _ D.Event.t) ->
      match D.Calendar.compare a.schedule.from b.schedule.from with
      | LT -> -1
      | Eq -> 0
      | GT -> 1)

let by_id e = Expr.(id = i (D.Event.id_to_int e))
let get ~db e = select () |> Query.where (by_id e) |> find db decode
let list ~db = select () |> collect db decode |> Lwt_result.map chronological

let insert ~db e =
  Query.insert ~table ~values:(values e)
  |> Sql.insert db
  |> Lwt_result.map (fun i -> D.Event.Id i)

let update ~db (e : D.Event.id D.Event.t) =
  Query.update ~table ~set:(values e) |> Query.where (by_id e.id) |> exec db

let delete ~db e = Query.delete ~from:table |> Query.where (by_id e) |> exec db
