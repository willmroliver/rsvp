open Petrol
open Petrol.Sqlite3
open Sql
open Table.Passkey
module D = Domain

type db = Caqti_lwt.connection

let select () =
  Query.select
    Expr.[ id; user_id; credential_id; public_key; counter ]
    ~from:table

let decode (p, (u, (credential, (key, (counter, ()))))) =
  Ok
    ({ id = D.Passkey.Id p; user = D.User.Id u; credential; key; counter }
      : _ D.Passkey.t)

let of_user ~db u =
  select ()
  |> Query.where Expr.(user_id = i (D.User.id_to_int u))
  |> collect db decode

let get ~db u p =
  select ()
  |> Query.where
       Expr.(user_id = i (D.User.id_to_int u) && id = i (D.Passkey.id_to_int p))
  |> find db decode

let insert ~db (p : D.Passkey.draft D.Passkey.t) =
  Query.insert ~table
    ~values:
      Expr.
        [
          user_id := i (D.User.id_to_int p.user);
          credential_id := b p.credential;
          public_key := b p.key;
          counter := i p.counter;
        ]
  |> Sql.insert db
  |> Lwt_result.map (fun i -> D.Passkey.Id i)

let update ~db (p : D.Passkey.id D.Passkey.t) =
  Query.update ~table ~set:Expr.[ counter := i p.counter ]
  |> Query.where Expr.(id = i (D.Passkey.id_to_int p.id))
  |> exec db

let delete ~db u =
  Query.delete ~from:table
  |> Query.where Expr.(user_id = i (D.User.id_to_int u))
  |> exec db
