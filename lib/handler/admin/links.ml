open Persistence.Sqlite3
open Common
module Service = Core.Admin.Links.Make (Context) (Stores)
module Mails = Core.Mails.Make (Context) (Stores)

let create config =
  In.admin @@ fun access ->
  In.param Path.admin_household_links @@ fun id ->
  In.form
  @@ pipe
       ~invalid:
         (Invalid.load
            (fun ctx -> Households.Service.get ctx ~access id)
            (fun v s -> Households.view config (Open (New_link, s)) v))
       Wire.Auth.decode
       (fun ctx users -> Service.create ctx ~access id users)
  @@ Out.to_path
       ~notice:(fun l -> l.notice.link_created)
       (Path.link Path.admin_household id)

let update config =
  In.admin @@ fun access ->
  In.param Path.admin_link @@ fun id ->
  In.form
  @@ In.load (fun ctx -> Service.get ctx ~access id)
  @@ fun link ->
  pipe
    ~invalid:
      (Invalid.load
         (fun ctx -> Households.Service.get ctx ~access link.household)
         (fun v s -> Households.view config (Open (Link id, s)) v))
    Wire.Auth.decode
    (fun ctx users -> Service.update ctx ~access id users)
  @@ Out.to_route ~notice:(fun l -> l.notice.saved) Path.admin_household

let email config =
  In.admin @@ fun access ->
  In.param Path.admin_household_links_email @@ fun id ->
  In.form
  @@ pipe
       (fun _ -> Ok id)
       (fun ctx id ->
         let open Lwt_result.Syntax in
         let* v = Households.Service.get ctx ~access id in
         let addressed, unaddressed =
           List.partition_map
             (fun ((u : Domain.User.t), l) ->
               match u.profile.email with
               | Some e -> Either.Left (u, e, l)
               | None -> Either.Right u)
             (List.concat_map
                (fun (l : link) ->
                  List.map (fun u -> (u, l)) (Proof.Lists.to_list l.users))
                v.links)
         in
         let* letter = Mails.of_hook ctx Invited in
         let+ recipients = Mails.recipients ctx addressed in
         (v, letter, recipients, unaddressed))
  @@ fun (v, letter, recipients, unaddressed) req ->
  let%lwt fetched = Mail.fetch_photos config letter in
  let%lwt results =
    Lwt_list.map_s (Mail.send config req ~fetched letter) recipients
  in
  let sent, failed =
    List.partition_map
      (function Ok () -> Either.Left () | Error u -> Either.Right u)
      results
  in
  List.iter (Out.notice req)
    [
      Some (fun l -> l.notice.links_emailed ~count:(List.length sent));
      Out.skipped (fun l -> l.notice.no_address) unaddressed;
      Out.skipped
        (fun l -> l.notice.no_link)
        (Domain.Auth.unlinked v.profile.household v.links);
      Out.skipped (fun l -> l.notice.not_emailed) failed;
    ];
  Out.to_path (Path.link Path.admin_household id) () req

let delete =
  In.admin @@ fun access ->
  In.param Path.admin_link_delete @@ fun id ->
  In.form
  @@ pipe (fun _ -> Ok id) (Service.delete ~access)
  @@ Out.to_route ~notice:(fun l -> l.notice.link_deleted) Path.admin_household
