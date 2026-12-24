open Petrol
open Petrol.Sqlite3
open Sql
open Table.Code

type db = Caqti_lwt.connection

let decode (c, (u, (d, (e, (t, ()))))) =
  Ok
    ({
       id = Domain.Code.Id.of_int c;
       user = Domain.User.Id.of_int u;
       digest = d;
       expires = e;
       tries = t;
     }
      : _ Domain.Code.t)

let of_users ~db users =
  Query.select Expr.[ id; user_id; digest; expires; tries ] ~from:table
  |> Query.where (one_of user_id (List.map Domain.User.Id.to_int users))
  |> collect db decode

let live ~db ~now users =
  Lwt_result.map (List.filter (Domain.Code.live ~now)) (of_users ~db users)

let recent ~db ~now u =
  Lwt_result.map (List.filter (Domain.Code.recent ~now)) (of_users ~db [ u ])

let insert ~db (c : Domain.Code.(draft t)) =
  Query.insert ~table
    ~values:
      Expr.
        [
          user_id := i (Domain.User.Id.to_int c.user);
          digest := s c.digest;
          expires := i c.expires;
          tries := i c.tries;
        ]
  |> Sql.insert db
  |> Lwt_result.map Domain.Code.Id.of_int

let update ~db (c : Domain.Code.(id t)) =
  Query.update ~table ~set:Expr.[ tries := i c.tries ]
  |> Query.where Expr.(id = i (Domain.Code.Id.to_int c.id))
  |> exec db

let delete ~db u =
  Query.delete ~from:table
  |> Query.where Expr.(user_id = i (Domain.User.Id.to_int u))
  |> exec db
