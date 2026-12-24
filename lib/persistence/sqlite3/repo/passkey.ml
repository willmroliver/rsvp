open Petrol
open Petrol.Sqlite3
open Sql
open Table.Passkey

type db = Caqti_lwt.connection

let select () =
  Query.select
    Expr.[ id; user_id; credential_id; public_key; counter ]
    ~from:table

let decode (p, (u, (credential, (key, (counter, ()))))) =
  Ok
    ({
       id = Domain.Passkey.Id.of_int p;
       user = Domain.User.Id.of_int u;
       credential;
       key;
       counter;
     }
      : _ Domain.Passkey.t)

let of_user ~db u =
  select ()
  |> Query.where Expr.(user_id = i (Domain.User.Id.to_int u))
  |> collect db decode

let get ~db u p =
  select ()
  |> Query.where
       Expr.(
         user_id = i (Domain.User.Id.to_int u)
         && id = i (Domain.Passkey.Id.to_int p))
  |> find db decode

let insert ~db (p : Domain.Passkey.(draft t)) =
  Query.insert ~table
    ~values:
      Expr.
        [
          user_id := i (Domain.User.Id.to_int p.user);
          credential_id := b p.credential;
          public_key := b p.key;
          counter := i p.counter;
        ]
  |> Sql.insert db
  |> Lwt_result.map Domain.Passkey.Id.of_int

let update ~db (p : Domain.Passkey.(id t)) =
  Query.update ~table ~set:Expr.[ counter := i p.counter ]
  |> Query.where Expr.(id = i (Domain.Passkey.Id.to_int p.id))
  |> exec db

let delete ~db u =
  Query.delete ~from:table
  |> Query.where Expr.(user_id = i (Domain.User.Id.to_int u))
  |> exec db
