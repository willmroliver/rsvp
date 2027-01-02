open Petrol
open Petrol.Sqlite3
open Sql
open Table.User_tag

type db = Caqti_lwt.connection

let users ids = one_of user_id (List.map Domain.User.Id.to_int ids)

let of_users ~db ids =
  Query.select Expr.[ user_id; tag_id ] ~from:table
  |> Query.where (users ids)
  |> collect db (fun (u, (t, ())) ->
      Ok (Domain.User.Id.of_int u, Domain.Tag.Id.of_int t))

let add ~db u t =
  Query.insert ~table
    ~values:
      Expr.
        [
          user_id := i (Domain.User.Id.to_int u);
          tag_id := i (Domain.Tag.Id.to_int t);
        ]
  |> Query.on_err `IGNORE |> exec db

let remove ~db ids chosen =
  Query.delete ~from:table |> Query.where Expr.(users ids && chosen) |> exec db

let replace ~db held =
  transaction db (fun () ->
      Port.each
        (fun (u, tags) ->
          let* () = remove ~db [ u ] Expr.true_ in
          Port.each (add ~db u) tags)
        held)

let insert ~db ids t =
  transaction db (fun () -> Port.each (fun u -> add ~db u t) ids)

let delete ~db ids t = remove ~db ids Expr.(tag_id = i (Domain.Tag.Id.to_int t))
