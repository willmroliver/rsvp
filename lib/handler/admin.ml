open Persistence.Sqlite3
open Common

let listing = Wire.Strings.Common.Listing.decode

module Users = struct
  module Service = Core.Admin.Users (Context) (Db.User.Repo)
  module Model = Page.Model.User
  module Page = Page.Admin.Users

  let list = In.query @@ pipe listing Service.list @@ Out.html Page.list
  let new_ = Out.static (Page.create Record.blank)

  let create =
    In.form
    @@ pipe ~invalid:(Invalid.page Page.create) Wire.Strings.User.decode
         Service.create
    @@ Out.redirect Path.admin_user

  let show =
    In.param Path.admin_user @@ pipe Result.ok Service.get
    @@ Out.html (fun user -> Page.edit user (Model.filled user))

  let update =
    In.param Path.admin_user @@ fun id ->
    In.form
    @@ pipe
         ~invalid:(Invalid.load (fun ctx -> Service.get ctx id) Page.edit)
         Wire.Strings.User.decode
         (fun ctx user -> Service.update ctx id user)
    @@ Out.redirect_to (Path.link Path.admin_user id)

  let delete =
    In.param Path.admin_user_delete @@ fun id ->
    In.form
    @@ pipe (fun _ -> Ok id) Service.delete
    @@ Out.redirect_to (Path.link Path.admin_users ())
end

module Rsvps = struct
  module Service = Core.Admin.Rsvps (Context) (Db.Rsvp.Repo)

  let list =
    In.query @@ pipe listing Service.list @@ Out.html Page.Admin.Rsvps.list
end
