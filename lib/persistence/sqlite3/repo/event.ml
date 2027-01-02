open Petrol
open Petrol.Sqlite3
open Sql
module T = Table.Event

let select () =
  Query.select
    Expr.
      [
        T.title;
        nullable T.description;
        T.id;
        T.starts;
        T.ends;
        T.venue;
        T.line_1;
        nullable T.line_2;
        nullable T.city;
        nullable T.country;
        T.post_code;
      ]
    ~from:T.table

let texts (title, (description, _)) =
  List.map Domain.Localised.Id.of_int (title :: Option.to_list description)

let decode texts
    ( title,
      ( description,
        ( id,
          ( starts,
            ( ends,
              (venue, (line_1, (line_2, (city, (country, (post_code, ())))))) )
          ) ) ) ) =
  let fields =
    [
      (Wire.Event.Model.name Schedule, starts);
      (Wire.Event.Model.name Schedule, ends);
      (Wire.Event.Model.name Venue, venue);
      (Wire.Address.Model.name Line1, line_1);
      (Wire.Address.Model.name Line2, opt line_2);
      (Wire.Address.Model.name City, opt city);
      (Wire.Address.Model.name Country, opt country);
      (Wire.Address.Model.name PostCode, post_code);
    ]
  in
  let open Encoding.Decode in
  let+ title = Texts.decode texts title
  and+ description =
    Option.fold ~none:(Ok None)
      ~some:(fun d -> Result.map Option.some (Texts.decode texts d))
      description
  and+ schedule = Wire.Event.Model.field fields Schedule
  and+ venue = Wire.Event.Model.field fields Venue
  and+ address = Wire.Address.parse_complete fields in
  ({
     id = Domain.Event.Id.of_int id;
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
    Expr.(T.title := i (Domain.Localised.Id.to_int heading));
    Option.fold ~none:(Expr.unset T.description)
      ~some:(fun d -> Expr.(T.description := i (Domain.Localised.Id.to_int d)))
      details;
    Expr.(T.starts := s (Wire.Calendar.codec.encode e.schedule.from));
    Expr.(T.ends := s (Wire.Calendar.codec.encode e.schedule.until));
    Expr.(T.venue := s (Domain.Text.to_string e.venue));
    Expr.(T.line_1 := s (Domain.Text.to_string e.address.line_1));
    maybe T.line_2 (text e.address.line_2);
    maybe T.city (text e.address.city);
    maybe T.country (text e.address.country);
    Expr.(T.post_code := s (Domain.Text.to_string e.address.post_code));
  ]

let by_id e = Expr.(T.id = i (Domain.Event.Id.to_int e))
let get ~db e = select () |> Query.where (by_id e) |> find db Result.ok

let list ~db =
  select () |> Query.order_by_ Expr.[ T.starts; T.id ] |> collect db Result.ok

let of_ids ~db ids =
  select ()
  |> Query.where (one_of T.id (List.map Domain.Event.Id.to_int ids))
  |> collect db Result.ok

let insert ~db e texts =
  Query.insert ~table:T.table ~values:(values e texts)
  |> Sql.insert db
  |> Lwt_result.map Domain.Event.Id.of_int

let update ~db (e : Domain.Event.(id t)) texts =
  Query.update ~table:T.table ~set:(values e texts)
  |> Query.where (by_id e.id)
  |> exec db

let delete ~db e =
  Query.delete ~from:T.table |> Query.where (by_id e) |> exec db
