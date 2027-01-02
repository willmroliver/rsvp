open Common

let blank (v : Core.Welcome.view) =
  {
    v with
    event_users =
      List.map
        (fun (r : Domain.Event.user) -> { r with response = None })
        v.event_users;
    answers = [];
    address = None;
  }

let chosen (s : session) fields =
  Option.bind
    (Result.to_option (Wire.Auth.chosen fields))
    (Domain.Auth.user s.link)

let journey (s : session) user continue =
  In.unit
  @@ pipe Result.ok (fun ctx () -> Welcome.Service.get ctx s.link user)
  @@ fun v ->
  let v = blank v in
  match Domain.Welcome.start user v.event_users with
  | Some first -> continue v first
  | None ->
      Out.to_route
        ~notice:(fun l -> l.preview.not_invited_yet)
        Path.admin_households ()

let show =
  In.session @@ fun s ->
  match s.link.users with
  | { tail = []; _ } ->
      journey s s.user (fun v first ->
          Out.html
            (Page.Welcome.view v Preview Opened first)
            (Entry.of_values
               [ (Wire.Auth.user, Wire.User.id_codec.encode s.user.id) ]))
  | { tail = _ :: _; _ } as users ->
      Out.html
        (Page.Choose.view Preview Opened)
        (Proof.Lists.map (fun u -> (u, [])) users)

let person =
  In.session @@ fun s ->
  In.form @@ fun fields ->
  match chosen s fields with
  | Some user ->
      journey s user (fun v first ->
          Out.html
            (Page.Welcome.view v Preview (Moved `Next) first)
            (Entry.of_values fields))
  | None -> Out.to_route Path.admin_preview ()

let update (config : Config.t) =
  In.session @@ fun s ->
  In.form @@ fun fields ->
  match chosen s fields with
  | Some user ->
      journey s user (fun v first ->
          match Wire.Welcome.move v.questions fields first with
          | Ok (`Send, t) ->
              Welcome.calendar Preview ~onward:Path.admin_households
                ~notice:(fun l -> l.preview.end_of_preview)
                config s
                (Proof.Lists.to_list (Domain.Welcome.event_users t))
          | Ok (((`Next | `Back | `Change _) as action), t) ->
              Out.html
                (Page.Welcome.view v Preview
                   (Moved (action :> Wire.Welcome.action))
                   t)
                (Entry.of_values fields)
          | Error errors ->
              Out.html
                (Page.Welcome.view v Preview Stayed
                   (Wire.Welcome.at v.questions fields first))
                (Entry.invalid fields errors))
  | None -> Out.to_route Path.admin_preview ()
