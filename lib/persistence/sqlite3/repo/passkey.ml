open Petrol
open Petrol.Sqlite3
open Sql
module T = Table.Passkey

type db = Caqti_lwt.connection

let select () =
  Query.select
    Expr.[ T.id; T.user_id; T.credential_id; T.public_key; T.counter ]
    ~from:T.table

let decode (id, (user_id, (credential_id, (public_key, (counter, ()))))) =
  Ok
    ({
       id = Domain.Passkey.Id.of_int id;
       user = Domain.User.Id.of_int user_id;
       credential = credential_id;
       key = public_key;
       counter;
     }
      : _ Domain.Passkey.t)

let of_user ~db u =
  select ()
  |> Query.where Expr.(T.user_id = i (Domain.User.Id.to_int u))
  |> collect db decode

let get ~db u p =
  select ()
  |> Query.where
       Expr.(
         T.user_id = i (Domain.User.Id.to_int u)
         && T.id = i (Domain.Passkey.Id.to_int p))
  |> find db decode

let insert ~db (p : Domain.Passkey.(draft t)) =
  Query.insert ~table:T.table
    ~values:
      Expr.
        [
          T.user_id := i (Domain.User.Id.to_int p.user);
          T.credential_id := b p.credential;
          T.public_key := b p.key;
          T.counter := i p.counter;
        ]
  |> Sql.insert db
  |> Lwt_result.map Domain.Passkey.Id.of_int

let update ~db (p : Domain.Passkey.(id t)) =
  Query.update ~table:T.table ~set:Expr.[ T.counter := i p.counter ]
  |> Query.where Expr.(T.id = i (Domain.Passkey.Id.to_int p.id))
  |> exec db

let delete ~db u =
  Query.delete ~from:T.table
  |> Query.where Expr.(T.user_id = i (Domain.User.Id.to_int u))
  |> exec db
