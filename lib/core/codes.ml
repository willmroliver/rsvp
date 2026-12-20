open Platform.Service
open Port
open Domain
open Lwt_result.Syntax

module Make
    (Context : Context)
    (S : sig
      module Links : Stores.Links with type db = Context.db
      module Users : Stores.Users with type db = Context.db
      module Codes : Stores.Codes with type db = Context.db
    end) =
struct
  open Context

  let found ctx email =
    let* people = S.Links.of_email ~db:ctx.db email in
    let+ codes =
      S.Codes.of_users ~db:ctx.db
        (List.map (fun ((u : _ User.t), _) -> u.id) people)
    in
    (people, codes)

  let create ctx ~now ~fresh email =
    let* people, codes = found ctx email in
    let+ sent =
      all
        (fun ((u : _ User.t), _) ->
          let code, digest = fresh u.id in
          match Code.make ~now ~user:u.id ~digest codes with
          | Some c ->
              Lwt_result.map
                (fun _ -> Some (u, code))
                (S.Codes.insert ~db:ctx.db c)
          | None -> Lwt_result.return None)
        people
    in
    List.filter_map Fun.id sent

  let verify ctx ~now ~matches email =
    let* people, codes = found ctx email in
    let live = List.filter_map (Code.live ~now) codes in
    match
      Option.bind (List.find_opt matches live) (fun (c : _ Code.t) ->
          List.find_opt (fun ((u : _ User.t), _) -> u.id = c.user) people)
    with
    | Some (((u : _ User.t), _) as person) ->
        let* () = S.Codes.delete ~db:ctx.db u.id in
        let+ () =
          match u.sign_in with
          | Link -> S.Users.update_sign_in ~db:ctx.db u.id Email
          | Email | Passkey -> Lwt_result.return ()
        in
        person
    | None ->
        let* () =
          Lwt_result.map ignore
            (all (fun c -> S.Codes.update ~db:ctx.db (Code.tried c)) live)
        in
        Lwt_result.fail Error.Not_found
end
