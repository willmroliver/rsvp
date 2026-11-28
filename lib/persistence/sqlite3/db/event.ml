open Domain.Event
open Petrol
open Petrol.Sqlite3
open Common
module W = Wire.Event.Model
module L = Wire.Address.Model

let ( table,
      Expr.
        [
          id;
          title;
          starts;
          ends;
          venue;
          line_1;
          line_2;
          city;
          country;
          post_code;
          description;
        ] ) =
  VersionedSchema.declare_table Version.schema ~name:"event"
    Schema.
      [
        field
          ~constraints:[ primary_key ~auto_increment:true () ]
          "id" ~ty:Type.int;
        field (W.name Title) ~constraints:[ not_null () ] ~ty:Type.text;
        field "starts" ~constraints:[ not_null () ] ~ty:Type.text;
        field "ends" ~constraints:[ not_null () ] ~ty:Type.text;
        field (W.name Venue) ~constraints:[ not_null () ] ~ty:Type.text;
        field (L.name Line1) ~constraints:[ not_null () ] ~ty:Type.text;
        field (L.name Line2) ~ty:Type.text;
        field (L.name City) ~ty:Type.text;
        field (L.name Country) ~ty:Type.text;
        field (L.name PostCode) ~constraints:[ not_null () ] ~ty:Type.text;
        field (W.name Description) ~ty:Type.text;
      ]

let columns =
  [
    (W.name Title, Text title);
    (W.name Schedule, Nth (0, starts));
    (W.name Schedule, Nth (1, ends));
    (W.name Venue, Text venue);
    (L.name Line1, Text line_1);
    (L.name Line2, Text line_2);
    (L.name City, Text city);
    (L.name Country, Text country);
    (L.name PostCode, Text post_code);
    (W.name Description, Text description);
  ]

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
      ( title,
        ( starts,
          ( ends,
            ( venue,
              ( line_1,
                (line_2, (city, (country, (post_code, (description, ()))))) ) )
          ) ) ) ) =
  Wire.Event.decode
    [
      (W.name Title, title);
      (W.name Schedule, starts);
      (W.name Schedule, ends);
      (W.name Venue, venue);
      (L.name Line1, line_1);
      (L.name Line2, opt line_2);
      (L.name City, opt city);
      (L.name Country, opt country);
      (L.name PostCode, post_code);
      (W.name Description, opt description);
    ]
  |> Result.map (fun e -> { e with id = Id key })

let chronological =
  List.sort (fun (a : _ event) (b : _ event) ->
      match Domain.Calendar.compare a.schedule.from b.schedule.from with
      | LT -> -1
      | Eq -> 0
      | GT -> 1)

module Repo = struct
  include Crud (struct
    type key = id
    type 'k t = 'k event

    let table = table
    let id = id
    let columns = columns
    let reader = Reader (select, decode)
    let encode = Wire.Event.encode
    let key i = Id i
    let key_to_int = id_to_int
    let key_of r = r.id
  end)

  let all ~db = all ~db |> Lwt_result.map chronological
end
