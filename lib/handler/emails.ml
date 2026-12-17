open Common

let show (config : Config.t) =
  In.session @@ fun s ->
  In.unit
  @@ pipe Result.ok (fun ctx () -> Responses.rsvp config s ctx)
  @@ fun rsvp req ->
  let l = lang req in
  let%lwt res =
    Out.html Page.Admin.Emails.view
      (Option.fold ~none:[]
         ~some:(fun email ->
           [
             ( l.emails.sign_in,
               Page.Mail.sign_in l ~origin:config.origin
                 ~url:(sign_in config s.link.id) s.link s.user email );
             (l.emails.rsvp, rsvp l email);
           ])
         s.user.email)
      req
  in
  let name, value =
    security [ ("style-src", [ "'self'"; "'unsafe-inline'" ]) ]
  in
  Dream.set_header res name value;
  Lwt.return res
