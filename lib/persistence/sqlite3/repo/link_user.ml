open Petrol
open Petrol.Sqlite3
open Sql
open Table.Link_user

let of_links links = one_of link_id (List.map Domain.Auth.Id.to_int links)

let users ~db links =
  let users, key, user = User.joined () in
  Query.select Expr.(link_id :: user) ~from:table
  |> Query.join users ~on:Expr.(user_id = key)
  |> Query.where (of_links links)
  |> collect db (fun (l, row) ->
      Result.map (fun u -> (Domain.Auth.Id.of_int l, u)) (User.decode row))

let of_users ~db users =
  Query.select Expr.[ link_id ] ~from:table
  |> Query.where (one_of user_id (List.map Domain.User.Id.to_int users))
  |> collect db (fun (l, ()) -> Ok (Domain.Auth.Id.of_int l))

let unlinked ~db =
  Query.select Expr.[ Table.User.id ] ~from:Table.User.table
  |> Query.where
       Expr.(
         not (in_ Table.User.id (Query.select Expr.[ user_id ] ~from:table)))
  |> collect db (fun (u, ()) -> Ok (Domain.User.Id.of_int u))

let replace ~db l users =
  Sql.replace db table
    (link_id, Domain.Auth.Id.to_int l)
    (user_id, List.map Domain.User.Id.to_int users)
