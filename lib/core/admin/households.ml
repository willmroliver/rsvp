open Port
open Domain
module Lists = Proof.Lists
open Lwt_result.Syntax

type view = {
  profile : Profile.view;
  events : Event.(id t) list;
  invited : Event.id list;
  links : Auth.(id link) list;
  tags : Tag.(id t) list;
  held : (User.t * Tag.id list) list;
}

type row = {
  household : Household.t;
  tagged : (Tag.(id t) * User.t User.group) list;
  invitations : (Event.(id t) * Event.user list) list;
}

type listing = {
  selection : Household.selection;
  tags : Tag.(id t) list;
  events : Event.(id t) list;
  households : row Encoding.Listing.page;
}

let holders (held : (User.id * Tag.id) list) (t : _ Tag.t) =
  List.filter_map (fun (u, id) -> if id = t.id then Some u else None) held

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
      module Tags : Stores.Tags with type db = Context.db
      module User_tags : Stores.User_tags with type db = Context.db
    end) =
struct
  open Context

  let list ctx ~by:(_ : User.admin) selection args =
    let db = ctx.db in
    let* tags = S.Tags.list ~db in
    let* events = S.Events.list ~db in
    let event e = List.find_opt (fun (x : _ Event.t) -> x.id = e) events in
    let selection =
      Option.value ~default:Household.Everyone
        (match (selection : Household.selection) with
        | Everyone -> Some Household.Everyone
        | Tagged t ->
            Option.map
              (fun (x : _ Tag.t) -> Household.Tagged x.id)
              (List.find_opt (fun (x : _ Tag.t) -> x.id = t) tags)
        | Invited e ->
            Option.map (fun (x : _ Event.t) -> Household.Invited x.id) (event e)
        | Uninvited e ->
            Option.map
              (fun (x : _ Event.t) -> Household.Uninvited x.id)
              (event e))
    in
    let* page = S.Households.page ~db selection args in
    let ids = List.map User.id (Household.users page.items) in
    let* held = S.User_tags.of_users ~db ids in
    let+ event_users = S.Event_users.of_users ~db ids in
    let row h =
      let own =
        List.map snd
          (Household.within [ h ]
             (fun (r : Event.user) -> r.user.id)
             event_users)
      in
      {
        household = h;
        tagged =
          List.filter_map
            (fun t ->
              Option.map (fun g -> (t, g)) (Household.among h (holders held t)))
            tags;
        invitations =
          List.map
            (fun (e : _ Event.t) ->
              (e, List.filter (fun (r : Event.user) -> r.event.id = e.id) own))
            events;
      }
    in
    {
      selection;
      tags;
      events;
      households = { page with items = List.map row page.items };
    }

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
    let* tags = S.Tags.list ~db in
    let+ held = S.User_tags.of_users ~db ids in
    {
      profile = Profile.view household questions users answers;
      events;
      invited = invited event_users;
      links;
      tags;
      held =
        List.map
          (fun (u : User.t) ->
            ( u,
              List.filter_map
                (fun (x, t) -> if x = u.id then Some t else None)
                held ))
          users;
    }

  let update ctx ~by:(_ : User.admin) id settings =
    let* h = S.Households.get ~db:ctx.db id in
    S.Households.update ~db:ctx.db (Household.update h settings)

  let delete ctx ~by:(_ : User.admin) id = S.Households.delete ~db:ctx.db id
end
