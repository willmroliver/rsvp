open Tyxml.Html
open Platform.Ui

let inputs (l : Lang.t) email entry =
  [
    p [ small [ txt l.sign_in.check_spam ] ];
    Forms.hidden (Wire.Auth.email, Domain.Contact.email_to_string email);
    Widget.render ~words:l.words ~name:Wire.Auth.otp ~label:l.sign_in.code
      ~encode:(fun s -> [ s ])
      (Input { kind = Otp; placeholder = "" })
      entry;
  ]

let minutes = string_of_int (Domain.Otp.lifetime / 60)
