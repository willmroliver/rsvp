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
        title;
        nullable description;
        id;
        starts;
        ends;
        venue;
        line_1;
        nullable line_2;
        nullable city;
        nullable country;
        post_code;
      ]
    ~from:table

let texts (heading, (details, _)) =
  List.map (fun t -> D.Localised.Id t) (heading :: Option.to_list details)

let decode texts
    ( heading,
      ( details,
        ( key,
          ( from,
            (until, (place, (first, (second, (town, (nation, (code, ()))))))) )
        ) ) ) =
  let fields =
    [
      (W.name Schedule, from);
      (W.name Schedule, until);
      (W.name Venue, place);
      (L.name Line1, first);
      (L.name Line2, opt second);
      (L.name City, opt town);
      (L.name Country, opt nation);
      (L.name PostCode, code);
    ]
  in
  let open Platform.Encoding.Decode in
  let+ title = Texts.find texts heading
  and+ description =
    Option.fold ~none:(Ok None)
      ~some:(fun d -> Result.map Option.some (Texts.find texts d))
      details
  and+ schedule = W.field fields Schedule
  and+ venue = W.field fields Venue
  and+ address = Wire.Address.parse_complete fields in
  ({
     id = D.Event.Id key;
     title;
     schedule;
     venue;
     address;
     description;
     forms = [];
   }
    : _ D.Event.t)

let values (e : _ D.Event.t) (heading, details) =
  let text = Option.map D.Text.to_string in
  [
    Expr.(title := i (D.Localised.id_to_int heading));
    Option.fold ~none:(Expr.unset description)
      ~some:(fun d -> Expr.(description := i (D.Localised.id_to_int d)))
      details;
    Expr.(starts := s (Wire.Calendar.codec.encode e.schedule.from));
    Expr.(ends := s (Wire.Calendar.codec.encode e.schedule.until));
    Expr.(venue := s (D.Text.to_string e.venue));
    maybe line_1 (text e.address.line_1);
    maybe line_2 (text e.address.line_2);
    maybe city (text e.address.city);
    maybe country (text e.address.country);
    maybe post_code (text e.address.post_code);
  ]

let by_id e = Expr.(id = i (D.Event.id_to_int e))
let get ~db e = select () |> Query.where (by_id e) |> find db Result.ok
let list ~db = select () |> collect db Result.ok

let insert ~db e texts =
  Query.insert ~table ~values:(values e texts)
  |> Sql.insert db
  |> Lwt_result.map (fun i -> D.Event.Id i)

let update ~db (e : D.Event.id D.Event.t) texts =
  Query.update ~table ~set:(values e texts)
  |> Query.where (by_id e.id)
  |> exec db

let delete ~db e = Query.delete ~from:table |> Query.where (by_id e) |> exec db
