open Port
open Domain
open Lwt_result.Syntax

module Make
    (Context : Context)
    (S : sig
      module Links : Stores.Links with type db = Context.db
      module Users : Stores.Users with type db = Context.db
      module Otps : Stores.Otps with type db = Context.db
    end) =
struct
  open Context

  let create_for ctx ~now ~fresh (u : User.t) =
    let* recent = S.Otps.recent ~db:ctx.db ~now u.id in
    let otp, digest = fresh u.id in
    match Otp.make ~now ~user:u.id ~digest recent with
    | Some c ->
        Lwt_result.map (fun _ -> Some (u, otp)) (S.Otps.insert ~db:ctx.db c)
    | None -> Lwt_result.return None

  let check ctx ~matches live =
    match List.find_opt matches live with
    | Some (c : _ Otp.t) ->
        let+ () = S.Otps.delete ~db:ctx.db c.user in
        Some c
    | None ->
        let+ () = each (fun c -> S.Otps.update ~db:ctx.db (Otp.tried c)) live in
        None

  let create ctx ~now ~fresh email =
    let* people = S.Links.of_email ~db:ctx.db email in
    let+ sent = all (fun (u, _) -> create_for ctx ~now ~fresh u) people in
    List.filter_map Fun.id sent

  let verify ctx ~now ~matches email =
    let* people = S.Links.of_email ~db:ctx.db email in
    let* live =
      S.Otps.live ~db:ctx.db ~now
        (List.map (fun ((u : User.t), _) -> u.id) people)
    in
    let* checked = check ctx ~matches live in
    match checked with
    | None -> Lwt_result.return None
    | Some c -> (
        match List.find_opt (fun ((u : User.t), _) -> u.id = c.user) people with
        | Some (((u : User.t), _) as person) ->
            let+ () =
              match u.sign_in with
              | Link -> S.Users.update_sign_in ~db:ctx.db u.id Email
              | Email | Passkey -> Lwt_result.return ()
            in
            Some person
        | None -> Lwt_result.fail Error.Not_found)

  let confirm ctx ~now ~matches (u : User.t) email =
    let* live = S.Otps.live ~db:ctx.db ~now [ u.id ] in
    let* checked = check ctx ~matches live in
    match checked with
    | None -> Lwt_result.return None
    | Some _ ->
        let profile = { u.profile with email = Some email } in
        let* () = S.Users.update ~db:ctx.db u.id profile in
        let+ () = S.Users.update_sign_in ~db:ctx.db u.id Email in
        Some { u with profile; sign_in = Email }
end
