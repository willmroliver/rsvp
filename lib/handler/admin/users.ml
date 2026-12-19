open Persistence.Sqlite3
open Common
module Service = Core.Admin.Users.Make (Context) (Stores)

let user config id state ctx =
  let open Lwt_result.Syntax in
  let* h = Households.Service.of_user ctx id in
  let+ v = Households.Service.get ctx h in
  Households.view config (Open (User id, state)) v

let create config =
  In.param Path.admin_household_users @@ fun id ->
  In.form
  @@ pipe
       ~invalid:
         (Invalid.load
            (fun ctx -> Households.Service.get ctx id)
            (fun v s -> Households.view config (Open (Joining, s)) v))
       Wire.User.decode
       (fun ctx user -> Service.create ctx id user)
  @@ Out.to_path
       ~notice:(fun l -> l.notice.household_joined)
       (Path.link Path.admin_household id)

let update config =
  In.param Path.admin_user @@ fun id ->
  In.form @@ In.load Service.questions
  @@ fun questions ->
  pipe
    ~invalid:(fun fields errors ctx ->
      user config id (Entry.invalid fields errors) ctx)
    (Wire.Form.Answer.profile id questions)
    (fun ctx user -> Service.update ctx id user)
  @@ Out.to_route ~notice:(fun l -> l.notice.saved) Path.admin_household

let promote =
  In.param Path.admin_user_promote @@ fun id ->
  In.form
  @@ pipe (fun _ -> Ok id) Service.promote
  @@ Out.to_route ~notice:(fun l -> l.notice.promoted) Path.admin_household

let demote =
  In.session @@ fun s ->
  In.param Path.admin_user_demote @@ fun id ->
  In.form
  @@ pipe (fun _ -> Ok id) (fun ctx id -> Service.demote ctx ~by:s.user.id id)
  @@ Out.to_route ~notice:(fun l -> l.notice.demoted) Path.admin_household

let delete =
  In.param Path.admin_user_delete @@ fun id ->
  In.form
  @@ pipe (fun _ -> Ok id) Service.delete
  @@ Out.redirect
       ~notice:(fun l -> l.notice.guest_removed)
       (function
         | Some h -> Path.link Path.admin_household h
         | None -> Path.link Path.admin_households ())
