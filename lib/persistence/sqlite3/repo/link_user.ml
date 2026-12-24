open Petrol
open Petrol.Sqlite3
open Sql
open Table.Link_user
module D = Domain

type db = Caqti_lwt.connection

let of_links links = one_of link_id (List.map D.Auth.id_to_int links)

let users ~db links =
  let users, key, user = User.joined () in
  Query.select Expr.(link_id :: user) ~from:table
  |> Query.join users ~on:Expr.(user_id = key)
  |> Query.where (of_links links)
  |> collect db (fun (l, row) ->
      Result.map (fun u -> (D.Auth.Id l, u)) (User.decode row))

let of_users ~db users =
  Query.select Expr.[ link_id ] ~from:table
  |> Query.where (one_of user_id (List.map D.User.id_to_int users))
  |> collect db (fun (l, ()) -> Ok (D.Auth.Id l))

let replace ~db l users =
  let* () =
    Query.delete ~from:table |> Query.where (of_links [ l ]) |> exec db
  in
  Port.each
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
