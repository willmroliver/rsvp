open Tyxml.Html
open Html
open Component
module Model = Model.Rsvp

let list page ctx =
  Layout.page ~wide:true ~title:"Responses" ctx
    [
      Table.view
        ~headers:("Guest" :: Model.headers Domain.Rsvp.all)
        ~row:(fun (name, (rsvp : _ Domain.Rsvp.rsvp)) ->
          [
            Stack.view ~dir:Row ~gap:Small
              [
                txt name;
                Forms.link
                  (Path.link Path.admin_user rsvp.user_id)
                  [ Icon.(view EyeOutline) ];
              ];
          ]
          :: Model.cells Domain.Rsvp.all rsvp)
        page.Core.Common.Listing.items;
      Common.Pager.view (Path.link Path.admin_rsvps ()) page;
    ]
