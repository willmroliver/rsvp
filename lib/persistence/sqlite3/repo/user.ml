open Petrol
open Petrol.Sqlite3
open Sql
open Table.User
module Errors = Encoding.Error

type db = Caqti_lwt.connection

let columns =
  Expr.
    [
      id;
      admin;
      first_name;
      nullable last_name;
      nullable email;
      nullable mobile;
      language;
      sign_in;
    ]

let select () = Query.select columns ~from:table

let decode (key, (is_admin, (first, (last, (mail, (phone, (tag, (way, ()))))))))
    =
  let open Encoding.Decode in
  let+ profile =
    Wire.User.decode
      [
        (Wire.User.Model.name FirstName, first);
        (Wire.User.Model.name LastName, opt last);
        (Wire.User.Model.name Email, opt mail);
        (Wire.User.Model.name Mobile, opt phone);
        (Wire.User.Model.name Language, tag);
      ]
  and+ sign_in =
    Result.map_error
      (fun e -> Errors.one "sign_in" (Invalid e))
      (Wire.User.sign_in_codec.decode way)
  in
  ({
     id = Domain.User.Id.of_int key;
     profile;
     role = (match is_admin with true -> Admin | false -> Guest);
     sign_in;
   }
    : Domain.User.t)

let values (p : Domain.User.profile) =
  [
    Expr.(first_name := s (Domain.Text.to_string p.first_name));
    maybe last_name (Option.map Domain.Text.to_string p.last_name);
    maybe email (Option.map Wire.Contact.email_codec.encode p.email);
    maybe mobile (Option.map Wire.Contact.mobile_codec.encode p.mobile);
    Expr.(language := s (Wire.Localised.language.encode p.language));
  ]

let joined () =
  let key, key_ref = Expr.as_ id ~name:"user_pk" in
  let flag, flag_ref = Expr.as_ admin ~name:"admin" in
  let first, first_ref = Expr.as_ first_name ~name:"first_name" in
  let last, last_ref = Expr.as_ (Expr.nullable last_name) ~name:"last_name" in
  let mail, mail_ref = Expr.as_ (Expr.nullable email) ~name:"email" in
  let phone, phone_ref = Expr.as_ (Expr.nullable mobile) ~name:"mobile" in
  let tag, tag_ref = Expr.as_ language ~name:(Wire.User.Model.name Language) in
  let way, way_ref = Expr.as_ sign_in ~name:"sign_in" in
  ( Query.select
      Expr.[ key; flag; first; last; mail; phone; tag; way ]
      ~from:table,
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

let by_id u = Expr.(id = i (Domain.User.Id.to_int u))
let get ~db u = select () |> Query.where (by_id u) |> find db decode
let list ~db = select () |> collect db decode
let admins ~db = select () |> Query.where admin |> collect db decode

let of_email ~db e =
  select ()
  |> Query.where Expr.(lower email = s (Wire.Contact.email_codec.encode e))
  |> collect db decode

let within ~db ids =
  select () |> Query.where Expr.(in_ id ids) |> collect db decode

let of_ids ~db ids =
  select ()
  |> Query.where (one_of id (List.map Domain.User.Id.to_int ids))
  |> collect db decode

let of_households ~db ids =
  Query.select Expr.(household_id :: columns) ~from:table
  |> Query.where (one_of household_id (List.map Domain.Household.Id.to_int ids))
  |> collect db (fun (h, row) ->
      Result.map (fun u -> (Domain.Household.Id.of_int h, u)) (decode row))

let household ~db u =
  Query.select Expr.[ household_id ] ~from:table
  |> Query.where (by_id u)
  |> find db (fun (h, ()) -> Ok (Domain.Household.Id.of_int h))

let insert ~db h profile =
  Query.insert ~table
    ~values:
      (Expr.(household_id := i (Domain.Household.Id.to_int h))
      :: Expr.(admin := false_)
      :: Expr.(sign_in := s (Wire.User.sign_in_codec.encode Link))
      :: values profile)
  |> Sql.insert db
  |> Lwt_result.map Domain.User.Id.of_int

let update ~db u profile =
  Query.update ~table ~set:(values profile) |> Query.where (by_id u) |> exec db

let update_sign_in ~db u way =
  Query.update ~table
    ~set:Expr.[ sign_in := s (Wire.User.sign_in_codec.encode way) ]
  |> Query.where (by_id u)
  |> exec db

let promote ~db u =
  Query.update ~table ~set:Expr.[ admin := true_ ]
  |> Query.where (by_id u)
  |> exec db

let demote ~db u =
  Query.update ~table ~set:Expr.[ admin := false_ ]
  |> Query.where (by_id u)
  |> exec db

let delete ~db u = Query.delete ~from:table |> Query.where (by_id u) |> exec db
