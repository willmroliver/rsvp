open Persistence.Sqlite3
open Common
module Service = Core.Admin.Users.Make (Context) (Stores)

let user config access id state ctx =
  let open Lwt_result.Syntax in
  let* h = Households.Service.of_user ctx ~access id in
  let+ v = Households.Service.get ctx ~access h in
  Households.view config (Open (User id, state)) v

let create config =
  In.admin @@ fun access ->
  In.param Path.admin_household_users @@ fun id ->
  In.form
  @@ pipe
       ~invalid:
         (Invalid.load
            (fun ctx -> Households.Service.get ctx ~access id)
            (fun v s -> Households.view config (Open (Joining, s)) v))
       Wire.User.decode
       (fun ctx user -> Service.create ctx ~access id user)
  @@ Out.to_path
       ~notice:(fun l -> l.notice.household_joined)
       (Path.link Path.admin_household id)

let update config =
  In.admin @@ fun access ->
  In.param Path.admin_user @@ fun id ->
  In.form
  @@ In.load (Service.questions ~access)
  @@ fun questions ->
  pipe
    ~invalid:(fun fields errors ctx ->
      user config access id (Entry.invalid fields errors) ctx)
    (Wire.Form.Answer.profile id questions)
    (fun ctx user -> Service.update ctx ~access id user)
  @@ Out.to_route ~notice:(fun l -> l.notice.saved) Path.admin_household

let promote =
  In.admin @@ fun access ->
  In.param Path.admin_user_promote @@ fun id ->
  In.form
  @@ pipe (fun _ -> Ok id) (Service.promote ~access)
  @@ Out.to_route ~notice:(fun l -> l.notice.promoted) Path.admin_household

let demote =
  In.admin @@ fun access ->
  In.param Path.admin_user_demote @@ fun id ->
  In.form
  @@ pipe (fun _ -> Ok id) (fun ctx id -> Service.demote ctx ~access id)
  @@ Out.to_route ~notice:(fun l -> l.notice.demoted) Path.admin_household

let delete =
  In.admin @@ fun access ->
  In.param Path.admin_user_delete @@ fun id ->
  In.form
  @@ pipe (fun _ -> Ok id) (Service.delete ~access)
  @@ Out.redirect
       ~notice:(fun l -> l.notice.guest_removed)
       (function
         | Some h -> Path.link Path.admin_household h
         | None -> Path.link Path.admin_households ())
