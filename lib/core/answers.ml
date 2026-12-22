open Port
open Domain
open Lwt_result.Syntax

type person = User.id User.t * Form.Answer.t list

type view = {
  form : Form.id Form.t;
  yours : person option;
  others : person list;
  locked : person list;
  photos : Photo.id Photo.t list;
}

module Make
    (Context : Context)
    (S : sig
      module Event_users : Stores.Event_users with type db = Context.db
      module Forms : Stores.Forms with type db = Context.db
      module Answers : Stores.Answers with type db = Context.db
      module Photos : Stores.Photos with type db = Context.db
      module Households : Stores.Households with type db = Context.db
      module Events : Stores.Events with type db = Context.db
      module Albums : Stores.Albums with type db = Context.db
      module Album_photos : Stores.Album_photos with type db = Context.db
      module Files : Files
    end) =
struct
  open Context
  module Photos = Photos.Make (Context) (S)

  let asked ctx (link : _ Auth.link) id =
    let* (form : _ Form.t) = S.Forms.get ~db:ctx.db id in
    let+ event_users =
      match form.place with
      | Event e -> S.Event_users.of_event ~db:ctx.db e
      | Builtin _ | Alone -> Lwt_result.return []
    in
    ( form,
      Event.asked form event_users
        (fun (u : _ User.t) -> u.id)
        (Proof.Lists.to_list link.users) )

  let split ~by people =
    List.partition_map
      (fun (u : _ User.t) ->
        match User.editable ~by u with [] -> Either.Right u | _ :: _ -> Left u)
      people

  let get ctx link ~by id =
    let* form, people = asked ctx link id in
    match people with
    | [] -> Lwt_result.fail Error.Not_found
    | _ :: _ ->
        let* answers =
          S.Answers.of_users ~db:ctx.db form.questions
            (List.map (fun (u : _ User.t) -> u.id) people)
        in
        let paired =
          List.map (fun (u : _ User.t) -> (u, Form.Answer.of_user u.id answers))
        in
        let* photos =
          S.Photos.of_ids ~db:ctx.db
            (List.concat_map Form.Answer.photos answers)
        in
        let answerable, locked = split ~by people in
        let yours, others =
          List.partition_map
            (fun (u : _ User.t) ->
              match u.id with id when id = by -> Either.Left u | _ -> Right u)
            answerable
        in
        Lwt_result.return
          {
            form;
            yours = List.nth_opt (paired yours) 0;
            others = paired others;
            locked = paired locked;
            photos;
          }

  let kept previous added (Form.Answer.Answer a) =
    match a.kind with
    | Photos ->
        let before =
          Option.fold ~none:[] ~some:Form.Answer.photos
            (Form.Answer.find a.user a.question previous)
        in
        Form.Answer.Answer
          {
            a with
            value =
              List.filter (fun p -> List.mem p before) a.value
              @ List.filter_map
                  (fun (u, q, p) ->
                    if u = a.user && q = a.question then Some p else None)
                  added;
          }
    | One _ | Many _ | Free -> Form.Answer.Answer a

  let unused ctx photos =
    let+ placed =
      all
        (fun p ->
          let+ albums = S.Album_photos.of_photo ~db:ctx.db p in
          (p, albums))
        photos
    in
    List.filter_map
      (fun (p, albums) -> match albums with [] -> Some p | _ :: _ -> None)
      placed

  let update ctx link ~by ~bucket ~file id answers uploads =
    let* form, people = asked ctx link id in
    let answerable, _ = split ~by people in
    let mine = List.map (fun (u : _ User.t) -> u.id) answerable in
    let theirs user v =
      match List.find_opt (( = ) user) mine with
      | Some _ -> Either.Left v
      | None -> Right v
    in
    match
      ( mine,
        List.partition_map (fun a -> theirs (Form.Answer.user a) a) answers,
        List.partition_map (fun (((u, _), _) as v) -> theirs u v) uploads )
    with
    | _ :: _, (answers, []), (uploads, []) ->
        let* previous = S.Answers.of_users ~db:ctx.db form.questions mine in
        let* added =
          all
            (fun ((u, q), upload) ->
              let+ ids = Photos.create ctx ~bucket ~file [ upload ] in
              List.map (fun p -> (u, q, p)) ids)
            uploads
        in
        let answers = List.map (kept previous (List.concat added)) answers in
        let after = List.concat_map Form.Answer.photos answers in
        let* () = S.Answers.save ~db:ctx.db mine id answers in
        let* removed =
          unused ctx
            (List.filter
               (fun p -> not (List.mem p after))
               (List.concat_map Form.Answer.photos previous))
        in
        all (fun p -> Photos.delete ctx ~bucket ~file p) removed
    | [], _, _ | _, (_, _ :: _), _ | _, _, (_, _ :: _) ->
        Lwt_result.fail (Error.Conflict "only they can answer for themselves")
end
