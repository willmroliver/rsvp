open Petrol
open Petrol.Sqlite3
open Sql
module T = Table.Link_user

let of_links ~db links =
  let users, key, user = User.joined () in
  Query.select Expr.(T.link_id :: user) ~from:T.table
  |> Query.join users ~on:Expr.(T.user_id = key)
  |> Query.where (one_of T.link_id (List.map Domain.Auth.Id.to_int links))
  |> collect db (fun (l, row) ->
      Result.map (fun u -> (Domain.Auth.Id.of_int l, u)) (User.decode row))

let of_users ~db users =
  Query.select Expr.[ T.link_id ] ~from:T.table
  |> Query.where (one_of T.user_id (List.map Domain.User.Id.to_int users))
  |> collect db (fun (l, ()) -> Ok (Domain.Auth.Id.of_int l))

let unlinked ~db =
  Query.select Expr.[ Table.User.id ] ~from:Table.User.table
  |> Query.where
       Expr.(
         not (in_ Table.User.id (Query.select Expr.[ T.user_id ] ~from:T.table)))
  |> collect db (fun (u, ()) -> Ok (Domain.User.Id.of_int u))

let replace ~db l users =
  Sql.replace db T.table
    (T.link_id, Domain.Auth.Id.to_int l)
    (T.user_id, List.map Domain.User.Id.to_int users)
