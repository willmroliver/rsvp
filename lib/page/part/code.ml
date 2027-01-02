open Tyxml.Html
open Platform.Ui

let inputs (l : Lang.t) email entry =
  [
    p [ small [ txt l.sign_in.check_spam ] ];
    Forms.hidden (Wire.Auth.address, Domain.Contact.email_to_string email);
    Widget.render ~words:l.words ~name:Wire.Auth.code ~label:l.sign_in.code
      ~encode:(fun s -> [ s ])
      (Input { kind = Code; placeholder = "" })
      entry;
  ]

let minutes = string_of_int (Domain.Code.lifetime / 60)
