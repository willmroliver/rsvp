open Common
open Domain

module type Households = sig
  type db

  val page : db:db -> Listing.args -> Household.t Listing.page io
  val all : db:db -> Household.t list io
  val get : db:db -> Household.id -> Household.t io
  val of_guest : db:db -> Guest.id -> Household.t io
  val create : db:db -> Guest.draft Guest.guest -> Household.id io
  val join : db:db -> Household.joining -> Guest.id io
  val update : db:db -> Household.t -> unit io
  val delete : db:db -> Household.id -> unit io
end

module type Guests = sig
  type db

  val update : db:db -> Guest.id Guest.guest -> unit io
  val delete : db:db -> Guest.id -> unit io
end

module type Events = sig
  type db

  val all : db:db -> Event.id Event.event list io
  val get : db:db -> Event.id -> Event.id Event.event io
  val insert : db:db -> Event.draft Event.event -> Event.id io
  val update : db:db -> Event.id Event.event -> unit io
  val delete : db:db -> Event.id -> unit io
end

module type Invitations = sig
  type db

  val set : db:db -> Household.id -> Event.id list -> unit io
end

module type Forms = sig
  type db

  val get : db:db -> Form.id -> Form.id Form.form io
  val of_event : db:db -> Event.id -> Form.id Form.form list io
  val all : db:db -> Form.id Form.form list io
  val insert : db:db -> Form.draft Form.form -> Form.id io
  val rename : db:db -> Form.id -> Text.t -> unit io
  val delete : db:db -> Form.id -> unit io
end

module type Questions = sig
  type db

  val insert :
    db:db -> Form.id -> Question.draft Question.question -> Question.id io

  val get : db:db -> Question.id -> Question.id Question.question io
  val form : db:db -> Question.id -> Form.id io
  val reorder : db:db -> Question.id Question.question list -> unit io
  val delete : db:db -> Question.id -> unit io
end

module type Responses = sig
  type db

  val all :
    db:db ->
    Question.id Question.question list ->
    (Rsvp.response list * Answer.t list) io

  val of_question : db:db -> Question.id Question.question -> Answer.t list io

  val revise :
    db:db -> Question.id Question.question -> dropping:Answer.t list -> unit io
end

module type Profiles = sig
  type db

  val questions : db:db -> Question.id Question.question list io

  val answers :
    db:db ->
    Question.id Question.question list ->
    Household.id ->
    Answer.t list io

  val save : db:db -> Guest.id -> Answer.t list -> unit io
end

let ( let* ) = Lwt_result.bind

type profile = {
  household : Household.t;
  questions : Question.id Question.question list;
  answers : Answer.t list;
}

let conflict m = Lwt_result.fail (Error.Conflict m)

type household = { profile : profile; events : Event.id Event.event list }

module Households
    (Context : Context)
    (H : Households with type db = Context.db)
    (I : Invitations with type db = Context.db)
    (E : Events with type db = Context.db)
    (P : Profiles with type db = Context.db) =
struct
  open Context

  let list ctx args = H.page ~db:ctx.db args
  let create ctx guest = H.create ~db:ctx.db guest

  let of_guest ctx g =
    let* h = H.of_guest ~db:ctx.db g in
    Lwt_result.return h.id

  let get ctx id =
    let* household = H.get ~db:ctx.db id in
    let* questions = P.questions ~db:ctx.db in
    let* answers = P.answers ~db:ctx.db questions id in
    let* events = E.all ~db:ctx.db in
    Lwt_result.return { profile = { household; questions; answers }; events }

  let update ctx id settings =
    let* h = H.get ~db:ctx.db id in
    match Household.update h settings with
    | Some h -> H.update ~db:ctx.db h
    | None -> conflict "fewer seats than guests"

  let join ctx id guest =
    let* h = H.get ~db:ctx.db id in
    match Household.join h guest with
    | Some j -> H.join ~db:ctx.db j
    | None -> conflict "every seat is taken"

  let invite ctx id events = I.set ~db:ctx.db id events
  let delete ctx id = H.delete ~db:ctx.db id
end

module Guests
    (Context : Context)
    (H : Households with type db = Context.db)
    (G : Guests with type db = Context.db)
    (P : Profiles with type db = Context.db) =
struct
  open Context

  let questions ctx = P.questions ~db:ctx.db

  let update ctx id ((guest : Guest.draft Guest.guest), answers) =
    let* h = H.of_guest ~db:ctx.db id in
    let* () = G.update ~db:ctx.db { guest with id } in
    let* () = P.save ~db:ctx.db id answers in
    Lwt_result.return h.id

  let remove ctx id =
    let* h = H.of_guest ~db:ctx.db id in
    if Household.solo h then
      let* () = H.delete ~db:ctx.db h.id in
      Lwt_result.return None
    else
      let* () = G.delete ~db:ctx.db id in
      Lwt_result.return (Some h.id)
end

module Events
    (Context : Context)
    (E : Events with type db = Context.db)
    (F : Forms with type db = Context.db) =
struct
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
      lost : (Guest.id Guest.guest * Text.t list) list;
    }

let guest households id =
  List.find_map
    (fun (h : Household.t) ->
      List.find_opt
        (fun (g : _ Guest.guest) -> g.id = id)
        (Proof.Lists.to_list h.guests))
    households

module Forms
    (Context : Context)
    (H : Households with type db = Context.db)
    (E : Events with type db = Context.db)
    (F : Forms with type db = Context.db)
    (Q : Questions with type db = Context.db)
    (R : Responses with type db = Context.db) =
struct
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
    match form.builtin with Some _ -> builtin | None -> Lwt_result.return form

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
    match Question.builtin q with
    | Some _ -> builtin
    | None -> Lwt_result.return q

  let revise ctx id
      ((Question.Question d : Question.draft Question.question), confirmed) =
    let* old = question ctx id in
    let revised = Question.revise old d.prompt d.kind in
    let* answers = R.of_question ~db:ctx.db old in
    let* form = Q.form ~db:ctx.db id in
    match Answer.migrate answers revised with
    | _, lost when lost <> [] && not confirmed ->
        let* households = H.all ~db:ctx.db in
        Lwt_result.return
          (Lossy
             {
               form;
               question = revised;
               lost =
                 List.filter_map
                   (fun (Answer.Answer a) ->
                     guest households a.guest
                     |> Option.map (fun g ->
                         (g, Question.values a.kind a.value)))
                   lost;
             })
    | _, lost ->
        let* () = R.revise ~db:ctx.db revised ~dropping:lost in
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

type attendee = {
  household : Household.t;
  guest : Guest.id Guest.guest;
  status : Rsvp.status option;
}

let attendees (s : overview) (e : Event.id) =
  List.filter (fun (h : Household.t) -> List.mem e h.invited) s.households
  |> List.concat_map (fun (h : Household.t) ->
      List.map
        (fun (g : _ Guest.guest) ->
          {
            household = h;
            guest = g;
            status =
              List.find_map
                (fun (r : Rsvp.response) ->
                  if r.guest = g.id && r.event = e then Some r.status else None)
                s.responses;
          })
        (Proof.Lists.to_list h.guests))

let everyone (s : overview) =
  List.concat_map
    (fun (h : Household.t) ->
      List.map
        (fun guest -> { household = h; guest; status = None })
        (Proof.Lists.to_list h.guests))
    s.households

let coming s e =
  List.filter (fun a -> a.status = Some Rsvp.Coming) (attendees s e)

type answers = {
  overview : overview;
  event : Event.id Event.event option;
  form : Form.id Form.form option;
  forms : Form.id Form.form list;
  audience : attendee list;
}

module Responses
    (Context : Context)
    (H : Households with type db = Context.db)
    (E : Events with type db = Context.db)
    (F : Forms with type db = Context.db)
    (R : Responses with type db = Context.db) =
struct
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
    match (scope : Form.Scope.t) with
    | Event e ->
        let* ev = event e in
        Lwt_result.return
          {
            overview = s;
            event = Some ev;
            form = None;
            forms = Form.owned Profile s.forms @ Form.owned (Event e) s.forms;
            audience = coming s e;
          }
    | Form f -> (
        match
          List.find_opt (fun (form : _ Form.form) -> form.id = f) s.forms
        with
        | None -> Lwt_result.fail Error.Not_found
        | Some q -> (
            let scoped event audience =
              { overview = s; event; form = Some q; forms = [ q ]; audience }
            in
            match q.owner with
            | Event e ->
                let* ev = event e in
                Lwt_result.return (scoped (Some ev) (coming s e))
            | Profile -> Lwt_result.return (scoped None (everyone s))))
end
