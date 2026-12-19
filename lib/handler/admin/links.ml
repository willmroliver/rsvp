open Persistence.Sqlite3
open Common
module Service = Core.Admin.Links.Make (Context) (Stores)

let create config =
  In.param Path.admin_household_links @@ fun id ->
  In.form
  @@ pipe
       ~invalid:
         (Invalid.load
            (fun ctx -> Households.Service.get ctx id)
            (fun v s -> Households.view config (Open (New_link, s)) v))
       Wire.Auth.decode
       (fun ctx users -> Service.create ctx id users)
  @@ Out.to_path
       ~notice:(fun l -> l.notice.link_created)
       (Path.link Path.admin_household id)

let update config =
  In.param Path.admin_link @@ fun id ->
  In.form
  @@ In.load (fun ctx -> Service.get ctx id)
  @@ fun link ->
  pipe
    ~invalid:
      (Invalid.load
         (fun ctx -> Households.Service.get ctx link.household)
         (fun v s -> Households.view config (Open (Link id, s)) v))
    Wire.Auth.decode
    (fun ctx users -> Service.update ctx id users)
  @@ Out.to_route ~notice:(fun l -> l.notice.saved) Path.admin_household

let email config =
  In.param Path.admin_household_links_email @@ fun id ->
  In.form
  @@ pipe
       (fun _ -> Ok id)
       (fun ctx id ->
         let open Lwt_result.Syntax in
         let* v = Households.Service.get ctx id in
         let addressed, unaddressed =
           List.partition_map
             (fun ((u : _ Domain.User.t), l) ->
               match u.email with
               | Some e -> Either.Left (u, e, l)
               | None -> Either.Right u)
             (List.concat_map
                (fun (l : link) ->
                  List.map
                    (fun u -> (u, l))
                    (Platform.Proof.Lists.to_list l.users))
                v.links)
         in
         let* letter = Mails.of_hook ctx Invited in
         let+ recipients = Mails.recipients ctx addressed in
         (v, letter, recipients, unaddressed))
  @@ fun (v, letter, recipients, unaddressed) req ->
  let%lwt results = Lwt_list.map_s (send config letter) recipients in
  let sent, failed =
    List.partition_map
      (function Ok () -> Either.Left () | Error u -> Either.Right u)
      results
  in
  let skipped say users =
    Option.map
      (fun users (l : Lang.t) ->
        say l ~names:(Page.Record.Household.names users))
      (Platform.Proof.Lists.of_list users)
  in
  List.iter (Out.notice req)
    [
      Some (fun l -> l.notice.links_emailed ~count:(List.length sent));
      skipped (fun l -> l.notice.no_address) unaddressed;
      skipped
        (fun l -> l.notice.no_link)
        (Domain.Auth.unlinked v.profile.household v.links);
      skipped (fun l -> l.notice.not_emailed) failed;
    ];
  Out.to_path (Path.link Path.admin_household id) () req

let delete =
  In.param Path.admin_link_delete @@ fun id ->
  In.form
  @@ pipe (fun _ -> Ok id) Service.delete
  @@ Out.to_route ~notice:(fun l -> l.notice.link_deleted) Path.admin_household
