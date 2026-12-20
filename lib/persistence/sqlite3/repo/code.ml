open Petrol
open Petrol.Sqlite3
open Sql
open Table.Code
module D = Domain

type db = Caqti_lwt.connection

let decode (c, (u, (d, (e, (t, ()))))) =
  Ok
    ({
       id = D.Code.Id c;
       user = D.User.Id u;
       digest = d;
       expires = e;
       tries = t;
     }
      : _ D.Code.t)

let of_users ~db users =
  Query.select Expr.[ id; user_id; digest; expires; tries ] ~from:table
  |> Query.where (one_of user_id (List.map D.User.id_to_int users))
  |> collect db decode

let insert ~db (c : D.Code.draft D.Code.t) =
  Query.insert ~table
    ~values:
      Expr.
        [
          user_id := i (D.User.id_to_int c.user);
          digest := s c.digest;
          expires := i c.expires;
          tries := i c.tries;
        ]
  |> Sql.insert db
  |> Lwt_result.map (fun n -> D.Code.Id n)

let update ~db (c : D.Code.id D.Code.t) =
  Query.update ~table ~set:Expr.[ tries := i c.tries ]
  |> Query.where Expr.(id = i (D.Code.id_to_int c.id))
  |> exec db

let delete ~db u =
  Query.delete ~from:table
  |> Query.where Expr.(user_id = i (D.User.id_to_int u))
  |> exec db
