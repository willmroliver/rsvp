open Domain.Rsvp
open Petrol
open Petrol.Sqlite3
open Common

let ( table,
      Expr.
        [
          user_id;
          status;
          arriving_from;
          returning_to;
          transport;
          diet;
          allergens;
          notes;
          plus_one;
        ] ) =
  VersionedSchema.declare_table Version.schema ~name:"rsvp"
    Schema.
      [
        field
          ~constraints:
            [
              primary_key ~on_conflict:`REPLACE ();
              foreign_key ~table:User.table ~columns:[ User.id ]
                ~on_update:`CASCADE ~on_delete:`CASCADE ();
            ]
          "user_id" ~ty:Type.int;
        field "status" ~constraints:[ not_null () ] ~ty:Type.text;
        field "arriving_from" ~ty:Type.text;
        field "returning_to" ~ty:Type.text;
        field "transport" ~constraints:[ not_null () ] ~ty:Type.text;
        field "diet" ~constraints:[ not_null () ] ~ty:Type.text;
        field "allergens" ~ty:Type.text;
        field "notes" ~ty:Type.text;
        field "plus_one" ~ty:Type.text;
      ]

let columns =
  [
    ("status", Text status);
    ("arriving_from", Text arriving_from);
    ("returning_to", Text returning_to);
    ("transport", Text transport);
    ("diet", Text diet);
    ("allergens", Text allergens);
    ("notes", Text notes);
    ("plus_one", Text plus_one);
  ]

let rsvp_columns =
  Expr.
    [
      status;
      nullable arriving_from;
      nullable returning_to;
      transport;
      diet;
      nullable allergens;
      nullable notes;
      nullable plus_one;
    ]

let decode_rsvp key
    ( status,
      ( arriving_from,
        (returning_to, (transport, (diet, (allergens, (notes, (plus_one, ()))))))
      ) ) =
  Wire.Strings.Rsvp.decode
    ([
       ("status", status);
       ("arriving_from", opt arriving_from);
       ("returning_to", opt returning_to);
       ("transport", transport);
       ("diet", diet);
       ("notes", opt notes);
       ("plus_one", opt plus_one);
     ]
    @ expand "allergens" allergens)
  |> Result.map (fun r -> { r with user_id = Domain.User.Id key })

let by_user id = Expr.(user_id = i @@ Domain.User.id_to_int id)

module Repo = struct
  type db = Caqti_lwt.connection

  let upsert ~(db : db) (rsvp : Domain.User.id rsvp) =
    Query.insert ~table
      ~values:
        (Expr.(user_id := i @@ Domain.User.id_to_int rsvp.user_id)
        :: assignments columns (Wire.Strings.Rsvp.Model.encode rsvp))
    |> exec db

  let get ~(db : db) id =
    Query.select Expr.(user_id :: rsvp_columns) ~from:table
    |> Query.where (by_user id)
    |> find db (fun (key, row) -> decode_rsvp key row)

  let list ~(db : db) args =
    let user_pk, user_pk_ref = Expr.as_ ~name:"user_pk" User.id in
    let fname, fname_ref = Expr.as_ ~name:"first_name" User.first_name in
    let lname, lname_ref = Expr.as_ ~name:"last_name" User.last_name in
    let select =
      Query.select
        Expr.(user_id :: fname_ref :: lname_ref :: rsvp_columns)
        ~from:table
      |> Query.join
           (Query.select ~from:User.table Expr.[ user_pk; fname; lname ])
           ~on:Expr.(user_id = user_pk_ref)
    in
    page db table select
      (fun (key, (first, (last, row))) ->
        decode_rsvp key row |> Result.map (fun r -> (first ^ " " ^ last, r)))
      args

  let delete ~(db : db) id =
    Query.delete ~from:table |> Query.where (by_user id) |> exec db
end
