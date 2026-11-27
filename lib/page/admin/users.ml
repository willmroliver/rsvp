open Tyxml.Html
open Html
open Component
open Domain.User
module Model = Model.User

let columns = [ Any FirstName; Any LastName; Any Email; Any Mobile ]

let actions (ctx : Common.Context.t) user =
  Stack.view ~dir:Row ~gap:Small
    [
      Forms.link (Path.link Path.admin_user user.id) [ Icon.(view EyeOutline) ];
      Forms.button_form ~csrf:ctx.csrf
        ~action:(Path.link Path.admin_user_delete user.id)
        ~a:[ a_class [ "danger" ]; a_aria "label" [ "Delete" ] ]
        [ Icon.(view TrashCanOutline) ];
    ]

let list page ctx =
  Layout.page ~title:"Guests" ctx
    [
      Stack.view ~dir:Row ~end_:true
        [
          Forms.link
            (Path.link Path.admin_user_new ())
            [ Icon.(view Plus); txt "Add guest" ];
        ];
      Table.view ~pin_last:true
        ~headers:(Model.headers columns @ [ "" ])
        ~row:(fun user -> Model.cells columns user @ [ [ actions ctx user ] ])
        page.Core.Common.Listing.items;
      Common.Pager.view (Path.link Path.admin_users ()) page;
    ]

let form (ctx : Common.Context.t) action state =
  Forms.form ~csrf:ctx.csrf ~action
    ~submit:[ txt "Save" ]
    [ Stack.view (Model.form state) ]

let edit user state ctx =
  Layout.page ~title:(full_name user) ctx
    [
      Card.view ~glass:true
        [
          Editable.view
            ~editing:(Common.Record.has_errors state)
            (Model.details ~fields:columns user)
            (form ctx (Path.link Path.admin_user user.id) state);
        ];
    ]

let create state ctx =
  Layout.page ~title:"Add guest" ctx
    [ Card.view ~glass:true [ form ctx (Path.link Path.admin_users ()) state ] ]
