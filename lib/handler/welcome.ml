open Common
module Stores = Persistence.Sqlite3.Stores
module Service = Core.Welcome.Make (Context) (Stores)
module W = Wire

let load (s : session) ctx = Service.get ctx s.link s.user

let start (s : session) (v : Core.Welcome.view) =
  Domain.Welcome.start s.user v.event_users

let prefill (v : Core.Welcome.view) =
  Entry.of_values
    (W.Form.Answer.encode v.answers @ W.Address.encode_optional v.address)

let get =
  In.session @@ fun s ->
  In.unit
  @@ pipe Result.ok (fun ctx () -> load s ctx)
  @@ fun v ->
  match start s v with
  | Some t -> Out.html (Page.Welcome.view v t) (prefill v)
  | None -> Out.to_route Path.responses ()

let out (s : session) (v : Core.Welcome.view) fields = function
  | Either.Left t -> Out.html (Page.Welcome.view v t) (Entry.of_values fields)
  | Right Core.Responses.Sent -> (
      match s.link.users with
      | { tail = []; _ } ->
          Out.to_route ~notice:Page.Common.Site.thanks Path.home ()
      | _ ->
          Out.to_route
            ~notice:
              (Page.Common.Site.thanks
             ^ " If someone else on your invitation hasn't replied yet, you \
                can reply for them too.")
            Path.choose ())
  | Right Outdated ->
      Out.to_route
        ~notice:
          "Someone replied for you while you were going through this, so \
           nothing was saved. Here's what they sent; change anything you need \
           to."
        Path.responses ()

let post =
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
               Page.Welcome.view v
                 (W.Welcome.at v.profile entry.values first)
                 entry))
        (fun fields -> W.Welcome.move v.profile fields first)
        (fun ctx -> function
          | W.Welcome.Send, t ->
              Service.update ctx s.link t |> Lwt_result.map Either.right
          | (Next | Back | Change _), t -> Lwt_result.return (Either.Left t))
        (out s v fields) fields
