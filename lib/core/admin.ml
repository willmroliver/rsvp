open Platform.Service
open Port
open Domain

let ( let* ) = Lwt_result.bind

type profile = {
  household : Household.t;
  questions : Question.id Question.question list;
  answers : Answer.t list;
}

let conflict m = Lwt_result.fail (Error.Conflict m)

type household = {
  profile : profile;
  events : Event.id Event.event list;
  links : Auth.id Auth.link list;
}

module Households
    (Context : Context)
    (S : sig
      module Households : Stores.Households with type db = Context.db
      module Invitations : Stores.Invitations with type db = Context.db
      module Events : Stores.Events with type db = Context.db
      module Forms : Stores.Forms with type db = Context.db
      module Responses : Stores.Responses with type db = Context.db
      module Links : Stores.Links with type db = Context.db
    end) =
struct
  module H = S.Households
  module I = S.Invitations
  module E = S.Events
  module F = S.Forms
  module R = S.Responses
  module L = S.Links
  open Context
  module P = Stores.Profile_questions (F) (R)

  let list ctx args = H.page ~db:ctx.db args
  let create ctx user = H.create ~db:ctx.db user

  let of_user ctx g =
    let* h = H.of_user ~db:ctx.db g in
    Lwt_result.return h.id

  let get ctx id =
    let* household = H.get ~db:ctx.db id in
    let* questions = P.questions ~db:ctx.db in
    let* answers = P.answers ~db:ctx.db questions id in
    let* events = E.all ~db:ctx.db in
    let* links = L.of_household ~db:ctx.db id in
    Lwt_result.return
      { profile = { household; questions; answers }; events; links }

  let update ctx id settings =
    let* h = H.get ~db:ctx.db id in
    match Household.update h settings with
    | Some h -> H.update ~db:ctx.db h
    | None -> conflict "fewer seats than guests"

  let join ctx id user =
    let* h = H.get ~db:ctx.db id in
    match Household.join h user with
    | Some j -> H.join ~db:ctx.db j
    | None -> conflict "every seat is taken"

  let invite ctx id events = I.set ~db:ctx.db id events

  let link ctx id users =
    let* h = H.get ~db:ctx.db id in
    let* links = L.of_household ~db:ctx.db id in
    match Auth.make h ~links users with
    | Some l -> L.insert ~db:ctx.db l
    | None -> conflict "a link needs people from this household without one"

  let relink ctx id users =
    let* l = L.get ~db:ctx.db id in
    let* h = H.get ~db:ctx.db l.household in
    let* links = L.of_household ~db:ctx.db l.household in
    match Auth.rescope h ~links l users with
    | Some l' ->
        let* () = L.update ~db:ctx.db l' in
        Lwt_result.return l.household
    | None -> conflict "a link needs people from this household without one"

  let household_of_link ctx id =
    let* l = L.get ~db:ctx.db id in
    Lwt_result.return l.household

  let unlink ctx id =
    let* l = L.get ~db:ctx.db id in
    let* () = L.delete ~db:ctx.db id in
    Lwt_result.return l.household

  let delete ctx id = H.delete ~db:ctx.db id
end

module Users
    (Context : Context)
    (S : sig
      module Households : Stores.Households with type db = Context.db
      module Users : Stores.Users with type db = Context.db
      module Forms : Stores.Forms with type db = Context.db
      module Responses : Stores.Responses with type db = Context.db
    end) =
struct
  module H = S.Households
  module G = S.Users
  module F = S.Forms
  module R = S.Responses
  open Context
  module P = Stores.Profile_questions (F) (R)

  let questions ctx = P.questions ~db:ctx.db

  let update ctx id ((user : User.draft User.user), answers) =
    let* h = H.of_user ~db:ctx.db id in
    let* () = G.update ~db:ctx.db { user with id } in
    let* () = R.save_profile ~db:ctx.db id answers in
    Lwt_result.return h.id

  let remove ctx id =
    let* h = H.of_user ~db:ctx.db id in
    match Household.remove h id with
    | Some Emptied ->
        let* () = H.delete ~db:ctx.db h.id in
        Lwt_result.return None
    | Some (Remains _) ->
        let* () = G.delete ~db:ctx.db id in
        Lwt_result.return (Some h.id)
    | None -> Lwt_result.fail Error.Not_found
end

module Events
    (Context : Context)
    (S : sig
      module Events : Stores.Events with type db = Context.db
      module Forms : Stores.Forms with type db = Context.db
    end) =
struct
  module E = S.Events
  module F = S.Forms
  open Context

  let list ctx () = E.all ~db:ctx.db
  let create ctx event = E.insert ~db:ctx.db event

  let get ctx id =
    let* event = E.get ~db:ctx.db id in
    let* forms = F.of_event ~db:ctx.db id in
    Lwt_result.return (event, forms)

  let update ctx id (event : Event.draft Event.event) =
    E.update ~db:ctx.db { event with id }

  let delete ctx id = E.delete ~db:ctx.db id
  let add_form ctx form = F.insert ~db:ctx.db form
end

type form = {
  form : Form.id Form.form;
  event : Event.id Event.event option;
  answers : Answer.t list;
}

type forms = {
  forms : Form.id Form.form list;
  events : Event.id Event.event list;
}

type revision =
  | Saved of Form.id
  | Lossy of {
      form : Form.id;
      question : Question.id Question.question;
      lost : (User.id User.user * Text.t list) list;
    }

module Forms
    (Context : Context)
    (S : sig
      module Households : Stores.Households with type db = Context.db
      module Events : Stores.Events with type db = Context.db
      module Forms : Stores.Forms with type db = Context.db
      module Questions : Stores.Questions with type db = Context.db
      module Responses : Stores.Responses with type db = Context.db
    end) =
struct
  module H = S.Households
  module E = S.Events
  module F = S.Forms
  module Q = S.Questions
  module R = S.Responses
  open Context

  let builtin =
    Lwt_result.fail (Error.Conflict "built-in questions are defined in code")

  let list ctx () =
    let* forms = F.all ~db:ctx.db in
    let* events = E.all ~db:ctx.db in
    Lwt_result.return { forms; events }

  let get ctx id =
    let* form = F.get ~db:ctx.db id in
    let* event =
      match form.owner with
      | Event e -> Lwt_result.map Option.some (E.get ~db:ctx.db e)
      | Profile -> Lwt_result.return None
    in
    let* _, answers = R.all ~db:ctx.db form.questions in
    Lwt_result.return { form; event; answers }

  let editable ctx id =
    let* form = F.get ~db:ctx.db id in
    if Form.custom form then Lwt_result.return form else builtin

  let rename ctx id title =
    let* _ = editable ctx id in
    F.rename ~db:ctx.db id title

  let delete ctx id =
    let* form = editable ctx id in
    let* () = F.delete ~db:ctx.db id in
    Lwt_result.return form.owner

  let ask ctx form question = Q.insert ~db:ctx.db form question
  let form_of ctx id = Q.form ~db:ctx.db id

  let question ctx id =
    let* q = Q.get ~db:ctx.db id in
    if Question.custom q then Lwt_result.return q else builtin

  let revise ctx id
      ((Question.Question d : Question.draft Question.question), confirmed) =
    let* old = question ctx id in
    let revised = Question.revise old d.prompt d.kind in
    let* answers = R.of_question ~db:ctx.db old in
    let* form = Q.form ~db:ctx.db id in
    match Answer.revise answers revised ~confirmed with
    | Lossy lost ->
        let* households = H.all ~db:ctx.db in
        Lwt_result.return
          (Lossy
             {
               form;
               question = revised;
               lost =
                 List.filter_map
                   (fun (Answer.Answer a) ->
                     Household.find households a.user
                     |> Option.map (fun u ->
                         (u, Question.values a.kind a.value)))
                   lost;
             })
    | Save dropping ->
        let* () = R.revise ~db:ctx.db revised ~dropping in
        Lwt_result.return (Saved form)

  let move ctx id direction =
    let* f = Q.form ~db:ctx.db id in
    let* form = F.get ~db:ctx.db f in
    let* () = Q.reorder ~db:ctx.db (Form.move id direction form).questions in
    Lwt_result.return f

  let unask ctx id =
    let* _ = question ctx id in
    let* form = Q.form ~db:ctx.db id in
    let* () = Q.delete ~db:ctx.db id in
    Lwt_result.return form
end

type overview = {
  events : Event.id Event.event list;
  forms : Form.id Form.form list;
  households : Household.t list;
  responses : Rsvp.response list;
  answers : Answer.t list;
}

type answers = {
  overview : overview;
  event : Event.id Event.event option;
  form : Form.id Form.form option;
  forms : Form.id Form.form list;
  audience : Attendance.attendee list;
}

module Responses
    (Context : Context)
    (S : sig
      module Households : Stores.Households with type db = Context.db
      module Events : Stores.Events with type db = Context.db
      module Forms : Stores.Forms with type db = Context.db
      module Responses : Stores.Responses with type db = Context.db
    end) =
struct
  module H = S.Households
  module E = S.Events
  module F = S.Forms
  module R = S.Responses
  open Context

  let overview ctx () =
    let* events = E.all ~db:ctx.db in
    let* forms = F.all ~db:ctx.db in
    let questions = Form.questions forms in
    let* households = H.all ~db:ctx.db in
    let* responses, answers = R.all ~db:ctx.db questions in
    Lwt_result.return { events; forms; households; responses; answers }

  let answers ctx scope =
    let* s = overview ctx () in
    let event e =
      List.find_opt (fun (x : _ Event.event) -> x.id = e) s.events
      |> Option.fold
           ~none:(Lwt_result.fail Error.Not_found)
           ~some:Lwt_result.return
    in
    let scoped event form forms owner =
      {
        overview = s;
        event;
        form;
        forms;
        audience = Attendance.asked s.households s.responses owner;
      }
    in
    match (scope : Form.Scope.t) with
    | Event e ->
        let* ev = event e in
        Lwt_result.return
          (scoped (Some ev) None
             (Form.owned Profile s.forms @ Form.owned (Event e) s.forms)
             (Event e))
    | Form f -> (
        match
          List.find_opt (fun (form : _ Form.form) -> form.id = f) s.forms
        with
        | None -> Lwt_result.fail Error.Not_found
        | Some q ->
            let* ev =
              match q.owner with
              | Event e -> Lwt_result.map Option.some (event e)
              | Profile -> Lwt_result.return None
            in
            Lwt_result.return (scoped ev (Some q) [ q ] q.owner))
end
