open Petrol
open Petrol.Sqlite3
open Sql
module T = Table.Code

type db = Caqti_lwt.connection

let decode (id, (user_id, (digest, (expires, (tries, ()))))) =
  Ok
    ({
       id = Domain.Code.Id.of_int id;
       user = Domain.User.Id.of_int user_id;
       digest;
       expires;
       tries;
     }
      : _ Domain.Code.t)

let of_users ~db users =
  Query.select
    Expr.[ T.id; T.user_id; T.digest; T.expires; T.tries ]
    ~from:T.table
  |> Query.where (one_of T.user_id (List.map Domain.User.Id.to_int users))
  |> collect db decode

let live ~db ~now users =
  Lwt_result.map (List.filter (Domain.Code.live ~now)) (of_users ~db users)

let recent ~db ~now u =
  Lwt_result.map (List.filter (Domain.Code.recent ~now)) (of_users ~db [ u ])

let insert ~db (c : Domain.Code.(draft t)) =
  Query.insert ~table:T.table
    ~values:
      Expr.
        [
          T.user_id := i (Domain.User.Id.to_int c.user);
          T.digest := s c.digest;
          T.expires := i c.expires;
          T.tries := i c.tries;
        ]
  |> Sql.insert db
  |> Lwt_result.map Domain.Code.Id.of_int

let update ~db (c : Domain.Code.(id t)) =
  Query.update ~table:T.table ~set:Expr.[ T.tries := i c.tries ]
  |> Query.where Expr.(T.id = i (Domain.Code.Id.to_int c.id))
  |> exec db

let delete ~db u =
  Query.delete ~from:T.table
  |> Query.where Expr.(T.user_id = i (Domain.User.Id.to_int u))
  |> exec db
