open Petrol
open Petrol.Sqlite3
open Sql
open Table.Event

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
  List.map Domain.Localised.Id.of_int (heading :: Option.to_list details)

let decode texts
    ( heading,
      ( details,
        ( key,
          ( from,
            (until, (place, (first, (second, (town, (nation, (code, ()))))))) )
        ) ) ) =
  let fields =
    [
      (Wire.Event.Model.name Schedule, from);
      (Wire.Event.Model.name Schedule, until);
      (Wire.Event.Model.name Venue, place);
      (Wire.Address.Model.name Line1, first);
      (Wire.Address.Model.name Line2, opt second);
      (Wire.Address.Model.name City, opt town);
      (Wire.Address.Model.name Country, opt nation);
      (Wire.Address.Model.name PostCode, code);
    ]
  in
  let open Encoding.Decode in
  let+ title = Texts.decode texts heading
  and+ description =
    Option.fold ~none:(Ok None)
      ~some:(fun d -> Result.map Option.some (Texts.decode texts d))
      details
  and+ schedule = Wire.Event.Model.field fields Schedule
  and+ venue = Wire.Event.Model.field fields Venue
  and+ address = Wire.Address.parse_complete fields in
  ({
     id = Domain.Event.Id.of_int key;
     title;
     schedule;
     venue;
     address;
     description;
     forms = [];
   }
    : _ Domain.Event.t)

let values (e : _ Domain.Event.t) (heading, details) =
  let text = Option.map Domain.Text.to_string in
  [
    Expr.(title := i (Domain.Localised.Id.to_int heading));
    Option.fold ~none:(Expr.unset description)
      ~some:(fun d -> Expr.(description := i (Domain.Localised.Id.to_int d)))
      details;
    Expr.(starts := s (Wire.Calendar.codec.encode e.schedule.from));
    Expr.(ends := s (Wire.Calendar.codec.encode e.schedule.until));
    Expr.(venue := s (Domain.Text.to_string e.venue));
    Expr.(line_1 := s (Domain.Text.to_string e.address.line_1));
    maybe line_2 (text e.address.line_2);
    maybe city (text e.address.city);
    maybe country (text e.address.country);
    Expr.(post_code := s (Domain.Text.to_string e.address.post_code));
  ]

let by_id e = Expr.(id = i (Domain.Event.Id.to_int e))
let get ~db e = select () |> Query.where (by_id e) |> find db Result.ok

let list ~db =
  select () |> Query.order_by_ Expr.[ starts; id ] |> collect db Result.ok

let of_ids ~db ids =
  select ()
  |> Query.where (one_of id (List.map Domain.Event.Id.to_int ids))
  |> collect db Result.ok

let insert ~db e texts =
  Query.insert ~table ~values:(values e texts)
  |> Sql.insert db
  |> Lwt_result.map Domain.Event.Id.of_int

let update ~db (e : Domain.Event.(id t)) texts =
  Query.update ~table ~set:(values e texts)
  |> Query.where (by_id e.id)
  |> exec db

let delete ~db e = Query.delete ~from:table |> Query.where (by_id e) |> exec db
