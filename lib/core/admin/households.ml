open Port
open Domain
module Lists = Proof.Lists
open Lwt_result.Syntax

type view = {
  profile : Profile.view;
  events : Event.(id t) list;
  invited : Event.id list;
  links : Auth.(id link) list;
}

type row = {
  household : Household.t;
  invitations : (Event.(id t) * Event.user list) list;
}

type listing = {
  events : Event.(id t) list;
  households : row Encoding.Listing.page;
}

let invited (event_users : Event.user list) =
  List.sort_uniq compare
    (List.map (fun (r : Event.user) -> r.event.id) event_users)

module Make
    (Context : Context)
    (S : sig
      module Households : Stores.Households with type db = Context.db
      module Event_users : Stores.Event_users with type db = Context.db
      module Events : Stores.Events with type db = Context.db
      module Forms : Stores.Forms with type db = Context.db
      module Answers : Stores.Answers with type db = Context.db
      module Links : Stores.Links with type db = Context.db
    end) =
struct
  open Context

  let list ctx ~by:(_ : User.admin) args =
    let db = ctx.db in
    let* page = S.Households.page ~db args in
    let* events = S.Events.list ~db in
    let+ event_users =
      S.Event_users.of_users ~db (List.map User.id (Household.users page.items))
    in
    let row h =
      let own =
        List.map snd
          (Household.within [ h ]
             (fun (r : Event.user) -> r.user.id)
             event_users)
      in
      {
        household = h;
        invitations =
          List.map
            (fun (e : _ Event.t) ->
              (e, List.filter (fun (r : Event.user) -> r.event.id = e.id) own))
            events;
      }
    in
    { events; households = { page with items = List.map row page.items } }

  let create ctx ~by:(_ : User.admin) user = S.Households.create ~db:ctx.db user

  let of_user ctx ~by:(_ : User.admin) u =
    let* h = S.Households.of_user ~db:ctx.db u in
    Lwt_result.return h.id

  let get ctx ~by:(_ : User.admin) id =
    let db = ctx.db in
    let* household = S.Households.get ~db id in
    let users = Lists.to_list household.users in
    let ids = List.map User.id users in
    let* questions = Lwt_result.map Form.questions (S.Forms.profile ~db) in
    let* answers = S.Answers.of_users ~db questions ids in
    let* events = S.Events.list ~db in
    let* event_users = S.Event_users.of_users ~db ids in
    let* links = S.Links.of_household ~db id in
    Lwt_result.return
      {
        profile = Profile.view household questions users answers;
        events;
        invited = invited event_users;
        links;
      }

  let update ctx ~by:(_ : User.admin) id settings =
    let* h = S.Households.get ~db:ctx.db id in
    S.Households.update ~db:ctx.db (Household.update h settings)

  let delete ctx ~by:(_ : User.admin) id = S.Households.delete ~db:ctx.db id
end
