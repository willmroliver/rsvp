open Common
module Service = Core.Welcome.Make (Context) (Persistence.Sqlite3.Stores)

let load (s : session) ctx = Service.get ctx s.link s.user

let start (s : session) (v : Core.Welcome.view) =
  Domain.Welcome.start s.user v.event_users

let prefill (v : Core.Welcome.view) =
  Entry.of_values
    (Wire.Form.Answer.encode v.answers @ Wire.Address.encode_optional v.address)

let skipped = "contact"

let address (s : session) =
  Entry.of_values
    (Option.fold ~none:[]
       ~some:(fun e ->
         [ (Wire.Auth.address, Wire.Contact.email_codec.encode e) ])
       s.user.email)

let journey (s : session) arrival =
  In.unit
  @@ pipe Result.ok (fun ctx () -> load s ctx)
  @@ fun v ->
  match start s v with
  | Some t -> Out.html (Page.Welcome.view v Live arrival t) (prefill v)
  | None -> Out.to_route Path.responses ()

let get =
  In.session @@ fun s ->
  In.unit
  @@ pipe Result.ok (fun ctx () -> load s ctx)
  @@ fun v req ->
  let arrival : Page.Welcome.arrival =
    match s.link.users with
    | { tail = []; _ } -> Opened
    | { tail = _ :: _; _ } -> Moved Next
  in
  match (start s v, s.user.sign_in, Dream.session_field req skipped) with
  | None, _, _ -> Out.to_route Path.responses () req
  | Some _, Link, None ->
      Out.html (Page.Welcome.contact Asking arrival) (address s) req
  | Some t, _, _ ->
      Out.html (Page.Welcome.view v Live arrival t) (prefill v) req

let skip (s : session) req =
  let%lwt () = Dream.set_session_field req skipped "skipped" in
  journey s (Moved Next) req

let ask (config : Config.t) (s : session) fields req =
  let shown ?notice c arrival entry =
    Out.html (Page.Welcome.contact ?notice c arrival) entry req
  in
  match
    Platform.Encoding.Field.one Wire.Contact.email_codec fields
      Wire.Auth.address
  with
  | Error errors -> shown Asking Stayed (Entry.invalid fields errors)
  | Ok e -> (
      match%lwt
        sql req (fun ctx ->
            Auth.Codes.create_for ctx ~now:(Auth.now ())
              ~fresh:(Auth.fresh config e) s.user)
      with
      | Error err -> respond req (Failed err)
      | Ok None ->
          shown
            ~notice:(fun l -> l.notice.codes_capped)
            Asking Stayed (Entry.of_values fields)
      | Ok (Some sent) ->
          Auth.mail config req e [ sent ];
          shown (Checking e) (Moved Next) (Entry.of_values fields))

let confirm (config : Config.t) (s : session) e fields req =
  let shown ?notice entry =
    Out.html (Page.Welcome.contact ?notice (Checking e) Stayed) entry req
  in
  match
    Platform.Encoding.Field.one Wire.Auth.code_codec fields Wire.Auth.code
  with
  | Error errors -> shown (Entry.invalid fields errors)
  | Ok code -> (
      match%lwt
        sql req (fun ctx ->
            Auth.Codes.confirm ctx ~now:(Auth.now ())
              ~matches:(fun (c : _ Domain.Code.t) ->
                Platform.Auth.Signed.equal c.digest
                  (Auth.digest config e c.user code))
              s.user e)
      with
      | Ok user ->
          Auth.prove config { s with user } Email
            (journey { s with user } (Moved Next))
            req
      | Error Core_error.Not_found ->
          shown ~notice:(fun l -> l.notice.code_wrong) (Entry.of_values fields)
      | Error err -> respond req (Failed err))

let contact (config : Config.t) =
  In.session @@ fun s ->
  In.form @@ fun fields req ->
  match
    ( Wire.Welcome.contact fields,
      Platform.Encoding.Field.one Wire.Welcome.action_codec fields
        Wire.Welcome.action_name )
  with
  | Ok _, Ok Skip -> skip s req
  | Ok (Checking _), Ok Back ->
      Out.html
        (Page.Welcome.contact Asking (Moved Back))
        (Entry.of_values fields) req
  | Ok Asking, Ok Next -> ask config s fields req
  | Ok (Checking e), Ok Next -> confirm config s e fields req
  | Ok _, Ok (Back | Change _ | Send) | Error _, _ | _, Error _ ->
      Out.to_route Path.welcome () req

let onward (s : session) =
  match s.link.users with
  | { tail = []; _ } -> (Path.home, fun (l : Lang.t) -> l.site.thanks)
  | { tail = _ :: _; _ } -> (Path.choose, fun l -> l.notice.thanks_others)

let calendar ?passkey mode ~onward ?notice (config : Config.t) (s : session)
    event_users =
  match Platform.Proof.Lists.of_list (Domain.Event.calendar event_users) with
  | Some events ->
      Out.html
        (Page.Welcome.calendar ?passkey mode ~onward
           (Common.calendar config s.user.id))
        events
  | None -> Out.to_route ?notice onward ()

let out (config : Config.t) (s : session) (v : Core.Welcome.view) fields =
  function
  | Either.Left (action, t) ->
      Out.html
        (Page.Welcome.view v Live (Moved action) t)
        (Entry.of_values fields)
  | Right (Core.Responses.Sent, t) ->
      let onward, notice = onward s in
      Responses.confirm config s ~notice
        (match
           Domain.Event.calendar
             (Platform.Proof.Lists.to_list (Domain.Welcome.event_users t))
         with
        | [] -> onward
        | _ :: _ -> Path.welcome_calendar)
  | Right (Outdated, _) ->
      Out.to_route
        ~notice:(fun l -> l.notice.welcome_outdated)
        Path.responses ()

let post (config : Config.t) =
  In.session @@ fun s ->
  In.form
  @@ In.load (load s)
  @@ fun v fields ->
  match start s v with
  | None -> Out.to_route Path.responses ()
  | Some first ->
      pipe
        ~invalid:
          (Invalid.page (fun entry ->
               Page.Welcome.view v Live Stayed
                 (Wire.Welcome.at v.profile entry.values first)
                 entry))
        (fun fields -> Wire.Welcome.move v.profile fields first)
        (fun ctx -> function
          | Wire.Welcome.Send, t ->
              Service.update ctx s.link t
              |> Lwt_result.map (fun sent -> Either.Right (sent, t))
          | ((Next | Back | Change _ | Skip) as action), t ->
              Lwt_result.return (Either.Left (action, t)))
        (out config s v fields) fields

let get_calendar (config : Config.t) =
  In.session @@ fun s ->
  In.unit
  @@ pipe Result.ok (fun ctx () -> Responses.Service.of_user ctx s.user.id)
  @@ fun rows req ->
  match (config.passkeys, s.user.sign_in) with
  | Some webauthn, (Link | Email) ->
      let%lwt challenge, rp = Challenge.issue webauthn req in
      calendar ~passkey:(s.user, challenge, rp) Live
        ~onward:(fst (onward s))
        config s rows req
  | None, _ | Some _, Passkey ->
      calendar Live ~onward:(fst (onward s)) config s rows req
