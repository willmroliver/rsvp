open Petrol
open Petrol.Sqlite3
open Sql
module T = Table.Photo_user

type db = Caqti_lwt.connection

let photo p = Expr.(T.photo_id = i (Domain.Photo.Id.to_int p))

let showing u =
  Query.select Expr.[ T.photo_id ] ~from:T.table
  |> Query.where Expr.(T.user_id = i (Domain.User.Id.to_int u))

let tagged p =
  Expr.in_ Table.User.id
    (Query.select Expr.[ T.user_id ] ~from:T.table |> Query.where (photo p))

let matching term =
  List.fold_left
    (fun e word ->
      let pat = Expr.s ("%" ^ word ^ "%") in
      Expr.(
        e && (like Table.User.first_name ~pat || like Table.User.last_name ~pat)))
    Expr.true_
    (List.filter (( <> ) "")
       (String.split_on_char ' ' (Domain.Text.to_string term)))

let list ~db p term args =
  let where = Option.fold ~none:Expr.true_ ~some:matching term in
  Sql.page db Table.User.table ~where
    (Query.select Expr.(tagged p :: User.columns) ~from:Table.User.table
    |> Query.order_by_
         Expr.
           [
             not (tagged p);
             Table.User.first_name;
             Table.User.last_name;
             Table.User.id;
           ])
    (fun (holds, row) ->
      Result.map
        (fun u : Domain.Photo.user ->
          match holds with true -> Tagged u | false -> Untagged u)
        (User.decode row))
    args

let insert ~db p users =
  transaction db (fun () ->
      Port.each
        (fun u ->
          Query.insert ~table:T.table
            ~values:
              Expr.
                [
                  T.photo_id := i (Domain.Photo.Id.to_int p);
                  T.user_id := i (Domain.User.Id.to_int u);
                ]
          |> Query.on_err `IGNORE |> exec db)
        users)

let delete ~db p users =
  Query.delete ~from:T.table
  |> Query.where
       Expr.(photo p && one_of T.user_id (List.map Domain.User.Id.to_int users))
  |> exec db
