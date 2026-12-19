open Common

let show (config : Config.t) =
  In.session @@ fun s ->
  In.unit
  @@ pipe Result.ok (fun ctx () ->
      let open Lwt_result.Syntax in
      let* hooked = Mails.hooked ctx in
      let+ recipient =
        match s.user.email with
        | None -> Lwt_result.return None
        | Some email ->
            Lwt_result.map Option.some
              (Mails.recipient ctx (s.user, email, s.link))
      in
      (hooked, recipient))
  @@ fun (hooked, recipient) req ->
  let l = lang req in
  let%lwt res =
    Out.html Page.Admin.Emails.view
      (Option.fold ~none:[]
         ~some:(fun r ->
           List.map
             (fun (hook, letter) -> (hook, compose config l letter r))
             hooked)
         recipient)
      req
  in
  let name, value =
    security [ ("style-src", [ "'self'"; "'unsafe-inline'" ]) ]
  in
  Dream.set_header res name value;
  Lwt.return res
