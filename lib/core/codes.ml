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

  let issue ctx ~now ~fresh codes (u : _ User.t) =
    let code, digest = fresh u.id in
    match Code.make ~now ~user:u.id ~digest codes with
    | Some c ->
        Lwt_result.map (fun _ -> Some (u, code)) (S.Codes.insert ~db:ctx.db c)
    | None -> Lwt_result.return None

  let check ctx ~now ~matches codes =
    let live = List.filter_map (Code.live ~now) codes in
    match List.find_opt matches live with
    | Some (c : _ Code.t) ->
        let+ () = S.Codes.delete ~db:ctx.db c.user in
        Some c
    | None ->
        let+ () =
          each (fun c -> S.Codes.update ~db:ctx.db (Code.tried c)) live
        in
        None

  let found ctx email =
    let* people = S.Links.of_email ~db:ctx.db email in
    let+ codes =
      S.Codes.of_users ~db:ctx.db
        (List.map (fun ((u : _ User.t), _) -> u.id) people)
    in
    (people, codes)

  let create ctx ~now ~fresh email =
    let* people, codes = found ctx email in
    let+ sent = all (fun (u, _) -> issue ctx ~now ~fresh codes u) people in
    List.filter_map Fun.id sent

  let create_for ctx ~now ~fresh (u : _ User.t) =
    let* codes = S.Codes.of_users ~db:ctx.db [ u.id ] in
    issue ctx ~now ~fresh codes u

  let verify ctx ~now ~matches email =
    let* people, codes = found ctx email in
    let* checked = check ctx ~now ~matches codes in
    match checked with
    | None -> Lwt_result.return None
    | Some c -> (
        match
          List.find_opt (fun ((u : _ User.t), _) -> u.id = c.user) people
        with
        | Some (((u : _ User.t), _) as person) ->
            let+ () =
              match u.sign_in with
              | Link -> S.Users.update_sign_in ~db:ctx.db u.id Email
              | Email | Passkey -> Lwt_result.return ()
            in
            Some person
        | None -> Lwt_result.fail Error.Not_found)

  let confirm ctx ~now ~matches (u : _ User.t) email =
    let* codes = S.Codes.of_users ~db:ctx.db [ u.id ] in
    let* checked = check ctx ~now ~matches codes in
    match checked with
    | None -> Lwt_result.return None
    | Some _ ->
        let confirmed = { u with email = Some email; sign_in = Email } in
        let* () = S.Users.update ~db:ctx.db confirmed in
        let+ () = S.Users.update_sign_in ~db:ctx.db u.id Email in
        Some confirmed
end
