open Petrol
open Petrol.Sqlite3
open Sql
module T = Table.User_tag

type db = Caqti_lwt.connection

let users ids = one_of T.user_id (List.map Domain.User.Id.to_int ids)

let of_users ~db ids =
  let tags, key, label, tag = Tag.joined () in
  let+ rows =
    Query.select Expr.(T.user_id :: tag) ~from:T.table
    |> Query.join tags ~on:Expr.(T.tag_id = key)
    |> Query.where (users ids)
    |> Query.order_by_ Expr.[ label; key ]
    |> collect db (fun (u, row) ->
        Result.map (fun t -> (t, Domain.User.Id.of_int u)) (Tag.decode row))
  in
  List.map
    (fun (g : _ Proof.Lists.non_empty) -> (fst g.head, Proof.Lists.map snd g))
    (Proof.Lists.group (fun ((t : _ Domain.Tag.t), _) -> t.id) rows)

let add ~db u t =
  Query.insert ~table:T.table
    ~values:
      Expr.
        [
          T.user_id := i (Domain.User.Id.to_int u);
          T.tag_id := i (Domain.Tag.Id.to_int t);
        ]
  |> Query.on_err `IGNORE |> exec db

let remove ~db ids chosen =
  Query.delete ~from:T.table
  |> Query.where Expr.(users ids && chosen)
  |> exec db

let replace ~db user_tags =
  transaction db (fun () ->
      Port.each
        (fun (u, tags) ->
          let* () = remove ~db [ u ] Expr.true_ in
          Port.each (add ~db u) tags)
        user_tags)

let insert ~db ids t =
  transaction db (fun () -> Port.each (fun u -> add ~db u t) ids)

let delete ~db ids t =
  remove ~db ids Expr.(T.tag_id = i (Domain.Tag.Id.to_int t))
