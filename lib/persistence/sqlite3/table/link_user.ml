open Petrol
open Petrol.Sqlite3
open Sql
module D = Domain

let table, Expr.[ link_id; user_id ] =
  VersionedSchema.declare_table Version.schema ~name:"auth_link_user"
    Schema.
      [
        field "link_id"
          ~constraints:[ not_null (); cascade Link.table Link.id ]
          ~ty:Type.int;
        field "user_id"
          ~constraints:[ not_null (); unique (); cascade User.table User.id ]
          ~ty:Type.int;
      ]

let of_link l = Expr.(link_id = i (D.Auth.id_to_int l))

let users ~db l =
  Query.select Expr.[ user_id ] ~from:table
  |> Query.where (of_link l)
  |> collect db (fun (u, ()) -> Ok (D.User.Id u))

let replace ~db l users =
  let* () = Query.delete ~from:table |> Query.where (of_link l) |> exec db in
  each
    (fun u ->
      Query.insert ~table
        ~values:
          Expr.
            [
              link_id := i (D.Auth.id_to_int l);
              user_id := i (D.User.id_to_int u);
            ]
      |> exec db)
    users
