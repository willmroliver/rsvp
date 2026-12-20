open Common
module Service = Core.Welcome.Make (Context) (Persistence.Sqlite3.Stores)

let load (s : session) ctx = Service.get ctx s.link s.user

let start (s : session) (v : Core.Welcome.view) =
  Domain.Welcome.start s.user v.event_users

let prefill (v : Core.Welcome.view) =
  Entry.of_values
    (Wire.Form.Answer.encode v.answers @ Wire.Address.encode_optional v.address)

let get =
  In.session @@ fun s ->
  In.unit
  @@ pipe Result.ok (fun ctx () -> load s ctx)
  @@ fun v ->
  match start s v with
  | Some t ->
      Out.html
        (Page.Welcome.view v Live
           (match s.link.users with
           | { tail = []; _ } -> Opened
           | { tail = _ :: _; _ } -> Moved Next)
           t)
        (prefill v)
  | None -> Out.to_route Path.responses ()

let onward (s : session) =
  match s.link.users with
  | { tail = []; _ } -> (Path.home, fun (l : Lang.t) -> l.site.thanks)
  | { tail = _ :: _; _ } -> (Path.choose, fun l -> l.notice.thanks_others)

let calendar mode ~onward ?notice (config : Config.t) (s : session) event_users
    =
  match Platform.Proof.Lists.of_list (Domain.Event.calendar event_users) with
  | Some events ->
      Out.html
        (Page.Welcome.calendar mode ~onward (Common.calendar config s.user.id))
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
          | ((Next | Back | Change _) as action), t ->
              Lwt_result.return (Either.Left (action, t)))
        (out config s v fields) fields

let get_calendar (config : Config.t) =
  In.session @@ fun s ->
  In.unit
  @@ pipe Result.ok (fun ctx () -> Responses.Service.of_user ctx s.user.id)
  @@ calendar Live ~onward:(fst (onward s)) config s
