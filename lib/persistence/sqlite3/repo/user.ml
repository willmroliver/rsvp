open Petrol
open Petrol.Sqlite3
open Sql
module T = Table.User
module Errors = Encoding.Error

type db = Caqti_lwt.connection

let columns =
  Expr.
    [
      T.id;
      T.admin;
      T.first_name;
      nullable T.last_name;
      nullable T.email;
      nullable T.mobile;
      T.language;
      T.sign_in;
    ]

let select () = Query.select columns ~from:T.table

let decode
    ( id,
      ( admin,
        (first_name, (last_name, (email, (mobile, (language, (sign_in, ()))))))
      ) ) =
  let open Encoding.Decode in
  let+ profile =
    Wire.User.decode
      [
        (Wire.User.Model.name FirstName, first_name);
        (Wire.User.Model.name LastName, opt last_name);
        (Wire.User.Model.name Email, opt email);
        (Wire.User.Model.name Mobile, opt mobile);
        (Wire.User.Model.name Language, language);
      ]
  and+ sign_in =
    Result.map_error
      (fun e -> Errors.one "sign_in" (Invalid e))
      (Wire.User.sign_in_codec.decode sign_in)
  in
  ({
     id = Domain.User.Id.of_int id;
     profile;
     role = (match admin with true -> Admin | false -> Guest);
     sign_in;
   }
    : Domain.User.t)

let values (p : Domain.User.profile) =
  [
    Expr.(T.first_name := s (Domain.Text.to_string p.first_name));
    maybe T.last_name (Option.map Domain.Text.to_string p.last_name);
    maybe T.email (Option.map Wire.Contact.email_codec.encode p.email);
    maybe T.mobile (Option.map Wire.Contact.mobile_codec.encode p.mobile);
    Expr.(T.language := s (Wire.Localised.language_codec.encode p.language));
  ]

let joined () =
  let key, key_ref = Expr.as_ T.id ~name:"user_pk" in
  let flag, flag_ref = Expr.as_ T.admin ~name:"admin" in
  let first, first_ref = Expr.as_ T.first_name ~name:"first_name" in
  let last, last_ref = Expr.as_ (Expr.nullable T.last_name) ~name:"last_name" in
  let mail, mail_ref = Expr.as_ (Expr.nullable T.email) ~name:"email" in
  let phone, phone_ref = Expr.as_ (Expr.nullable T.mobile) ~name:"mobile" in
  let tag, tag_ref =
    Expr.as_ T.language ~name:(Wire.User.Model.name Language)
  in
  let way, way_ref = Expr.as_ T.sign_in ~name:"sign_in" in
  ( Query.select
      Expr.[ key; flag; first; last; mail; phone; tag; way ]
      ~from:T.table,
    key_ref,
    Expr.
      [
        key_ref;
        flag_ref;
        first_ref;
        last_ref;
        mail_ref;
        phone_ref;
        tag_ref;
        way_ref;
      ] )

let by_id u = Expr.(T.id = i (Domain.User.Id.to_int u))
let get ~db u = select () |> Query.where (by_id u) |> find db decode
let list ~db = select () |> collect db decode
let admins ~db = select () |> Query.where T.admin |> collect db decode

let of_email ~db e =
  select ()
  |> Query.where Expr.(lower T.email = s (Wire.Contact.email_codec.encode e))
  |> collect db decode

let of_ids ~db ids =
  select ()
  |> Query.where (one_of T.id (List.map Domain.User.Id.to_int ids))
  |> collect db decode

let of_households ~db ids =
  Query.select Expr.(T.household_id :: columns) ~from:T.table
  |> Query.where
       (one_of T.household_id (List.map Domain.Household.Id.to_int ids))
  |> collect db (fun (h, row) ->
      Result.map (fun u -> (Domain.Household.Id.of_int h, u)) (decode row))

let household ~db u =
  Query.select Expr.[ T.household_id ] ~from:T.table
  |> Query.where (by_id u)
  |> find db (fun (h, ()) -> Ok (Domain.Household.Id.of_int h))

let insert ~db h profile =
  Query.insert ~table:T.table
    ~values:
      (Expr.(T.household_id := i (Domain.Household.Id.to_int h))
      :: Expr.(T.admin := false_)
      :: Expr.(T.sign_in := s (Wire.User.sign_in_codec.encode Link))
      :: values profile)
  |> Sql.insert db
  |> Lwt_result.map Domain.User.Id.of_int

let update ~db u profile =
  Query.update ~table:T.table ~set:(values profile)
  |> Query.where (by_id u)
  |> exec db

let update_sign_in ~db u way =
  Query.update ~table:T.table
    ~set:Expr.[ T.sign_in := s (Wire.User.sign_in_codec.encode way) ]
  |> Query.where (by_id u)
  |> exec db

let promote ~db u =
  Query.update ~table:T.table ~set:Expr.[ T.admin := true_ ]
  |> Query.where (by_id u)
  |> exec db

let demote ~db u =
  Query.update ~table:T.table ~set:Expr.[ T.admin := false_ ]
  |> Query.where (by_id u)
  |> exec db

let delete ~db u =
  Query.delete ~from:T.table |> Query.where (by_id u) |> exec db
