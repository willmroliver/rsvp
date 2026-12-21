open Tyxml.Html
open Platform.Ui
module D = Domain

let inputs (l : Lang.t) email entry =
  [
    Forms.hidden (Wire.Auth.address, D.Contact.email_to_string email);
    Widget.render ~words:l.words ~name:Wire.Auth.code ~label:l.sign_in.code
      ~encode:(fun s -> [ s ])
      (Input { kind = Code; placeholder = "" })
      entry;
  ]

let minutes = string_of_int (D.Code.lifetime / 60)
