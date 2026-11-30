open Petrol
open Petrol.Sqlite3
open Sql
open Table.User
module D = Domain
module W = Wire.User.Model

type db = Caqti_lwt.connection

let select () =
  Query.select
    Expr.
      [
        id;
        admin;
        first_name;
        last_name;
        nullable email;
        nullable mobile;
        language;
      ]
    ~from:table

let decode (key, (is_admin, (first, (last, (mail, (phone, (tag, ()))))))) =
  Wire.User.decode
    [
      (W.name FirstName, first);
      (W.name LastName, last);
      (W.name Email, opt mail);
      (W.name Mobile, opt phone);
      (W.name Language, tag);
    ]
  |> Result.map (fun (u : _ D.User.t) ->
      { u with id = D.User.Id key; admin = is_admin })

let values (u : _ D.User.t) =
  [
    Expr.(first_name := s (D.Text.to_string u.first_name));
    Expr.(last_name := s (D.Text.to_string u.last_name));
    maybe email (Option.map Wire.Contact.email_codec.encode u.email);
    maybe mobile (Option.map Wire.Contact.mobile_codec.encode u.mobile);
    Expr.(language := s (Wire.Localised.language.encode u.language));
  ]

let joined () =
  let key, key_ref = Expr.as_ id ~name:"user_pk" in
  let flag, flag_ref = Expr.as_ admin ~name:"admin" in
  let first, first_ref = Expr.as_ first_name ~name:"first_name" in
  let last, last_ref = Expr.as_ last_name ~name:"last_name" in
  let mail, mail_ref = Expr.as_ (Expr.nullable email) ~name:"email" in
  let phone, phone_ref = Expr.as_ (Expr.nullable mobile) ~name:"mobile" in
  let tag, tag_ref = Expr.as_ language ~name:(W.name Language) in
  ( Query.select Expr.[ key; flag; first; last; mail; phone; tag ] ~from:table,
    key_ref,
    Expr.
      [ key_ref; flag_ref; first_ref; last_ref; mail_ref; phone_ref; tag_ref ]
  )

let by_id u = Expr.(id = i (D.User.id_to_int u))
let get ~db u = select () |> Query.where (by_id u) |> find db decode
let list ~db = select () |> collect db decode

let of_email ~db e =
  select ()
  |> Query.where Expr.(lower email = s (Wire.Contact.email_codec.encode e))
  |> collect db decode

let within ~db ids =
  select () |> Query.where Expr.(in_ id ids) |> collect db decode

let of_households ~db ids =
  Query.select
    Expr.
      [
        household_id;
        id;
        admin;
        first_name;
        last_name;
        nullable email;
        nullable mobile;
        language;
      ]
    ~from:table
  |> Query.where (one_of household_id (List.map D.Household.id_to_int ids))
  |> collect db (fun (h, row) ->
      Result.map (fun u -> (D.Household.Id h, u)) (decode row))

let household ~db u =
  Query.select Expr.[ household_id ] ~from:table
  |> Query.where (by_id u)
  |> find db (fun (h, ()) -> Ok (D.Household.Id h))

let insert ~db h user =
  Query.insert ~table
    ~values:
      (Expr.(household_id := i (D.Household.id_to_int h))
      :: Expr.(admin := false_)
      :: values user)
  |> Sql.insert db
  |> Lwt_result.map (fun i -> D.User.Id i)

let update ~db (u : D.User.id D.User.t) =
  Query.update ~table ~set:(values u) |> Query.where (by_id u.id) |> exec db

let promote ~db u =
  Query.update ~table ~set:Expr.[ admin := true_ ]
  |> Query.where (by_id u)
  |> exec db

let demote ~db u =
  Query.update ~table ~set:Expr.[ admin := false_ ]
  |> Query.where (by_id u)
  |> exec db

let delete ~db u = Query.delete ~from:table |> Query.where (by_id u) |> exec db
