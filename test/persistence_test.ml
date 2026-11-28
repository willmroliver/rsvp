open Harness
open Rsvp
open Persistence.Sqlite3
module G = QCheck2.Gen
module D = Domain
module Error = Platform.Service.Error

let ( let* ) = Lwt_result.bind

module Profile_questions =
  Core.Stores.Profile_questions (Repo.Forms) (Repo.Responses)

let with_db f =
  Lwt_main.run
  @@
  let* db =
    Migrate.connect "sqlite3::memory:"
    |> Lwt_result.map_error (fun e -> Error.Backend e)
  in
  let module C = (val db : Caqti_lwt.CONNECTION) in
  Lwt.finalize (fun () -> f db) C.disconnect

let holds = function
  | Ok b -> b
  | Error e -> QCheck2.Test.fail_report (Error.to_string e)

let outcome = function Ok o -> o | Error e -> Fail (Error.to_string e)
let one = G.generate1
let count = 30
let found db g = Repo.Households.create ~db g

let expect_error matches = function
  | Ok _ -> Fail "expected an error"
  | Error e -> if matches e then Pass else Fail (Error.to_string e)

let lift = function
  | Some v -> Lwt_result.return v
  | None -> Lwt_result.fail (Error.Conflict "invariant")

let data (g : _ D.User.user) = { g with id = () }
let event db = Repo.Events.insert ~db (one Gen.event)
let text s = Option.get (D.Text.parse s)
let options l = Option.get (Platform.Proof.Lists.of_list (List.map text l))

let form db e =
  Repo.Forms.insert ~db
    {
      id = ();
      owner = Event e;
      builtin = None;
      title = text "Dinner";
      questions = [];
    }

let decoded = function
  | Ok v -> Lwt_result.return v
  | Error es ->
      Lwt_result.fail
        (Error.Backend (Platform.Encoding.Error.errors_to_string es))

let answer g (D.Question.Question q as question) values =
  decoded
    (Wire.Rsvp.answer
       (List.map (fun v -> (Wire.Rsvp.answer_name g q.id, v)) values)
       g question)

let builtin db name kind =
  let* f = Migrate.Builtin.form (Migrate.context db) in
  let* () =
    Migrate.Builtin.question (Migrate.context db) f
      (D.Question.make ~builtin:name (text "Main") kind)
  in
  let* q = Repo.Questions.builtin ~db f name in
  lift q

let suite =
  suite "Persistence.Sqlite3"
    [
      property ~count "a founded household holds its founder" ~print:Show.user
        Gen.user (fun g ->
          holds
          @@ with_db (fun db ->
              let* p = found db g in
              let* h = Repo.Households.get ~db p in
              Lwt_result.return
                (List.map data (Platform.Proof.Lists.to_list h.users) = [ g ]
                && D.Household.Seats.to_int h.settings.seats = 1)));
      property ~count "household settings and address round-trip"
        ~print:Show.settings Gen.settings (fun s ->
          holds
          @@ with_db (fun db ->
              let* id = found db (one Gen.user) in
              let* h = Repo.Households.get ~db id in
              let* h = lift (D.Household.update h s) in
              let* () = Repo.Households.update ~db h in
              let* got = Repo.Households.get ~db id in
              Lwt_result.return (got.settings = s)));
      case "joining fills seats until none are free" (fun () ->
          outcome
          @@ with_db (fun db ->
              let* id = found db (one Gen.user) in
              let* h = Repo.Households.get ~db id in
              let* h =
                lift
                  (D.Household.update h { h.settings with seats = Gen.seats 3 })
              in
              let* () = Repo.Households.update ~db h in
              let join () =
                let* h = Repo.Households.get ~db id in
                let* j = lift (D.Household.join h (one Gen.user)) in
                Repo.Households.join ~db j
              in
              let* _ = join () in
              let* _ = join () in
              let* h = Repo.Households.get ~db id in
              Lwt_result.return
                (Check.all
                   [
                     Check.equal ~pp:string_of_int ~expected:3
                       (D.Household.size h);
                     Check.holds "every seat is taken" (D.Household.full h);
                   ])));
      property ~count "guest update round-trips"
        ~print:Show.(pair user user)
        G.(pair Gen.user Gen.user)
        (fun (a, b) ->
          holds
          @@ with_db (fun db ->
              let* p = found db a in
              let* h = Repo.Households.get ~db p in
              let g : _ D.User.user =
                Platform.Proof.Lists.to_list h.users |> List.hd
              in
              let* () = Repo.Users.update ~db { b with id = g.id } in
              let* got = Repo.Users.get ~db g.id in
              Lwt_result.return (data got = b)));
      property ~count "event round-trips" ~print:Show.event Gen.event (fun e ->
          holds
          @@ with_db (fun db ->
              let* id = Repo.Events.insert ~db e in
              let* got = Repo.Events.get ~db id in
              Lwt_result.return (got = { e with id })));
      property ~count "questions round-trip" ~print:Show.question
        Gen.draft_question (fun (D.Question.Question q) ->
          holds
          @@ with_db (fun db ->
              let* event = event db in
              let* f = form db event in
              let question = D.Question.make q.prompt q.kind in
              let* id = Repo.Questions.insert ~db f question in
              let* got = Repo.Forms.get ~db f in
              Lwt_result.return
                (got.questions = [ D.Question.with_id id question ])));
      case "invitations round-trip" (fun () ->
          outcome
          @@ with_db (fun db ->
              let* p = found db (one Gen.user) in
              let* a = event db in
              let* b = event db in
              let* () = Repo.Invitations.set ~db p [ b; a ] in
              let* invited = Repo.Households.get ~db p in
              let* () = Repo.Invitations.set ~db p [] in
              let* none = Repo.Households.get ~db p in
              Lwt_result.return
                (Check.all
                   [
                     Check.equal
                       ~expected:(List.sort compare [ a; b ])
                       invited.invited;
                     Check.equal ~expected:[] none.invited;
                   ])));
      case "a submission is read back, and replaced on resubmission" (fun () ->
          outcome
          @@ with_db (fun db ->
              let* p = found db (one Gen.user) in
              let* e = event db in
              let* () = Repo.Invitations.set ~db p [ e ] in
              let* f = form db e in
              let* _ =
                Repo.Questions.insert ~db f
                  (D.Question.make
                     (Option.get (D.Text.parse "Coach?"))
                     (One
                        (Option.get
                           (Platform.Proof.Lists.of_list
                              (List.filter_map D.Text.parse [ "Yes"; "No" ])))))
              in
              let* h = Repo.Households.get ~db p in
              let* forms = Repo.Forms.of_household ~db p in
              let qs = D.Form.questions forms in
              let g : _ D.User.user =
                Platform.Proof.Lists.to_list h.users |> List.hd
              in
              let submit fields =
                let* sub =
                  Lwt.return
                    (Wire.Rsvp.decode h forms fields
                    |> Result.map_error (fun es ->
                        Error.Backend
                          (Platform.Encoding.Error.errors_to_string es)))
                in
                Repo.Responses.submit ~db sub
              in
              let q = D.Question.id (List.hd qs) in
              let* () =
                submit
                  [
                    (Wire.Rsvp.status_name g.id e, "coming");
                    (Wire.Rsvp.answer_name g.id q, "Yes");
                  ]
              in
              let* () =
                submit [ (Wire.Rsvp.status_name g.id e, "not_coming") ]
              in
              let* rs, xs = Repo.Responses.of_household ~db qs p in
              Lwt_result.return
                (Check.all
                   [
                     Check.equal ~pp:string_of_int ~expected:1 (List.length rs);
                     Check.holds "not replaced"
                       (List.for_all
                          (fun (r : D.Rsvp.response) -> r.status = NotComing)
                          rs);
                     Check.equal ~pp:string_of_int ~expected:0 (List.length xs);
                   ])));
      case "a missing row is Not_found" (fun () ->
          with_db (fun db -> Repo.Households.get ~db (D.Household.Id 42))
          |> expect_error (( = ) Error.Not_found));
      case "pages report the total, not the page size" (fun () ->
          outcome
          @@ with_db (fun db ->
              let* _ = found db (one Gen.user) in
              let* _ = found db (one Gen.user) in
              let* _ = found db (one Gen.user) in
              let* _ = found db (one Gen.user) in
              let lim = Option.get @@ Platform.Service.Listing.Limit.of_int 3 in
              let* page =
                Repo.Households.page ~db
                  { Platform.Service.Listing.default with lim }
              in
              Lwt_result.return
                (Check.all
                   [
                     Check.equal ~pp:string_of_int ~expected:4 page.total;
                     Check.equal ~pp:string_of_int ~expected:3
                       (List.length page.items);
                   ])));
      case "an invitation needs an existing event" (fun () ->
          with_db (fun db ->
              let* p = found db (one Gen.user) in
              Repo.Invitations.set ~db p [ D.Event.Id 99 ])
          |> expect_error (function Error.Conflict _ -> true | _ -> false));
      case "deleting a household deletes its guests" (fun () ->
          outcome
          @@ with_db (fun db ->
              let* p = found db (one Gen.user) in
              let* () = Repo.Households.delete ~db p in
              let* users = Repo.Users.all ~db in
              Lwt_result.return
                (Check.equal ~pp:string_of_int ~expected:0 (List.length users))));
      case "profile questions are stored once, however often we connect"
        (fun () ->
          outcome
          @@ with_db (fun db ->
              let* qs = Profile_questions.questions ~db in
              let* () = Migrate.Builtin.ensure (Migrate.context db) in
              let* again = Profile_questions.questions ~db in
              Lwt_result.return
                (Check.all
                   [
                     Check.equal ~pp:string_of_int ~expected:3 (List.length qs);
                     Check.equal ~pp:string_of_int ~expected:3
                       (List.length again);
                   ])));
      case "profile answers survive an rsvp" (fun () ->
          outcome
          @@ with_db (fun db ->
              let* p = found db (one Gen.user) in
              let* e = event db in
              let* () = Repo.Invitations.set ~db p [ e ] in
              let* h = Repo.Households.get ~db p in
              let g : _ D.User.user =
                Platform.Proof.Lists.to_list h.users |> List.hd
              in
              let* profile = Profile_questions.questions ~db in
              let diet = List.hd profile in
              let fields =
                [ (Wire.Rsvp.answer_name g.id (D.Question.id diet), "Vegan") ]
              in
              let* answers =
                Lwt.return
                  (Wire.Rsvp.answer fields g.id diet
                  |> Result.map (fun a -> [ a ])
                  |> Result.map_error (fun es ->
                      Error.Backend
                        (Platform.Encoding.Error.errors_to_string es)))
              in
              let* () = Repo.Responses.save_profile ~db g.id answers in
              let* sub =
                Lwt.return
                  (Wire.Rsvp.decode h []
                     [ (Wire.Rsvp.status_name g.id e, "coming") ]
                  |> Result.map_error (fun es ->
                      Error.Backend
                        (Platform.Encoding.Error.errors_to_string es)))
              in
              let* () = Repo.Responses.submit ~db sub in
              let* kept = Profile_questions.answers ~db profile p in
              Lwt_result.return
                (Check.equal ~pp:string_of_int ~expected:1 (List.length kept))));
      case "a built-in question that keeps its answers migrates in place"
        (fun () ->
          outcome
          @@ with_db (fun db ->
              let* p = found db (one Gen.user) in
              let* h = Repo.Households.get ~db p in
              let g : _ D.User.user =
                Platform.Proof.Lists.to_list h.users |> List.hd
              in
              let* old = builtin db "main" (One (options [ "Fish"; "Beef" ])) in
              let* a = answer g.id old [ "Fish" ] in
              let* () = Repo.Responses.save_profile ~db g.id [ a ] in
              let* revised =
                builtin db "main" (Many (options [ "Fish"; "Beef"; "Tofu" ]))
              in
              let* kept = Repo.Responses.of_question ~db revised in
              Lwt_result.return
                (Check.all
                   [
                     Check.equal ~expected:(D.Question.id old)
                       (D.Question.id revised);
                     Check.equal ~pp:string_of_int ~expected:1
                       (List.length kept);
                   ])));
      case "a built-in change that would drop answers is refused" (fun () ->
          with_db (fun db ->
              let* p = found db (one Gen.user) in
              let* h = Repo.Households.get ~db p in
              let g : _ D.User.user =
                Platform.Proof.Lists.to_list h.users |> List.hd
              in
              let* old = builtin db "main" (One (options [ "Fish"; "Beef" ])) in
              let* a = answer g.id old [ "Fish" ] in
              let* () = Repo.Responses.save_profile ~db g.id [ a ] in
              builtin db "main" (One (options [ "Beef" ])))
          |> expect_error (function Error.Conflict _ -> true | _ -> false));
      case "revising a question drops only the answers it is told to" (fun () ->
          outcome
          @@ with_db (fun db ->
              let* f = Migrate.Builtin.form (Migrate.context db) in
              let draft =
                D.Question.make (text "Main?")
                  (One (options [ "Fish"; "Beef" ]))
              in
              let* id = Repo.Questions.insert ~db f draft in
              let q = D.Question.with_id id draft in
              let user choice =
                let* p = found db (one Gen.user) in
                let* h = Repo.Households.get ~db p in
                let g : _ D.User.user =
                  Platform.Proof.Lists.to_list h.users |> List.hd
                in
                let* a = answer g.id q [ choice ] in
                let* () = Repo.Responses.save_profile ~db g.id [ a ] in
                Lwt_result.return g.id
              in
              let* _ = user "Fish" in
              let* beef = user "Beef" in
              let (D.Question.Question d) = q in
              let revised =
                D.Question.revise q d.prompt (One (options [ "Beef" ]))
              in
              let* answers = Repo.Responses.of_question ~db q in
              let _, lost = D.Answer.migrate answers revised in
              let* () = Repo.Responses.revise ~db revised ~dropping:lost in
              let* stored = Repo.Questions.get ~db id in
              let* left = Repo.Responses.of_question ~db revised in
              Lwt_result.return
                (Check.all
                   [
                     Check.equal
                       ~expected:(Wire.Question.encode revised)
                       (Wire.Question.encode stored);
                     Check.equal ~expected:[ beef ]
                       (List.map (fun (D.Answer.Answer a) -> a.user) left);
                   ])));
      case "deleting a form takes its questions and answers with it" (fun () ->
          outcome
          @@ with_db (fun db ->
              let* p = found db (one Gen.user) in
              let* e = event db in
              let* () = Repo.Invitations.set ~db p [ e ] in
              let* f = form db e in
              let draft =
                D.Question.make (text "Coach?") (One (options [ "Yes"; "No" ]))
              in
              let* id = Repo.Questions.insert ~db f draft in
              let q = D.Question.with_id id draft in
              let* h = Repo.Households.get ~db p in
              let g : _ D.User.user =
                Platform.Proof.Lists.to_list h.users |> List.hd
              in
              let* forms = Repo.Forms.of_household ~db p in
              let* sub =
                decoded
                  (Wire.Rsvp.decode h forms
                     [
                       (Wire.Rsvp.status_name g.id e, "coming");
                       (Wire.Rsvp.answer_name g.id id, "Yes");
                     ])
              in
              let* () = Repo.Responses.submit ~db sub in
              let* before = Repo.Responses.of_question ~db q in
              let* () = Repo.Forms.delete ~db f in
              let* questions = Repo.Questions.all ~db in
              let* after = Repo.Responses.of_question ~db q in
              Lwt_result.return
                (Check.all
                   [
                     Check.equal ~pp:string_of_int ~expected:1
                       (List.length before);
                     Check.equal ~pp:string_of_int ~expected:3
                       (List.length questions);
                     Check.equal ~pp:string_of_int ~expected:0
                       (List.length after);
                   ])));
      case "a stale vacancy cannot overfill a household" (fun () ->
          with_db (fun db ->
              let* p = found db (one Gen.user) in
              let* h = Repo.Households.get ~db p in
              let* h =
                lift
                  (D.Household.update h { h.settings with seats = Gen.seats 2 })
              in
              let* () = Repo.Households.update ~db h in
              let* h = Repo.Households.get ~db p in
              let* first = lift (D.Household.join h (one Gen.user)) in
              let* second = lift (D.Household.join h (one Gen.user)) in
              let* _ = Repo.Households.join ~db first in
              Repo.Households.join ~db second)
          |> expect_error (function Error.Conflict _ -> true | _ -> false));
      case "a stale resize cannot leave guests without seats" (fun () ->
          with_db (fun db ->
              let* p = found db (one Gen.user) in
              let* h = Repo.Households.get ~db p in
              let* wide =
                lift
                  (D.Household.update h { h.settings with seats = Gen.seats 2 })
              in
              let* () = Repo.Households.update ~db wide in
              let* stale = Repo.Households.get ~db p in
              let* j = lift (D.Household.join stale (one Gen.user)) in
              let* _ = Repo.Households.join ~db j in
              let* narrow =
                lift
                  (D.Household.update stale
                     { stale.settings with seats = Gen.seats 1 })
              in
              Repo.Households.update ~db narrow)
          |> expect_error (function Error.Conflict _ -> true | _ -> false));
      case "un-inviting a household clears its replies to that event" (fun () ->
          outcome
          @@ with_db (fun db ->
              let* p = found db (one Gen.user) in
              let* a = event db in
              let* b = event db in
              let* () = Repo.Invitations.set ~db p [ a; b ] in
              let* f = form db b in
              let draft =
                D.Question.make (text "Coach?") (One (options [ "Yes"; "No" ]))
              in
              let* id = Repo.Questions.insert ~db f draft in
              let q = D.Question.with_id id draft in
              let* h = Repo.Households.get ~db p in
              let g : _ D.User.user =
                Platform.Proof.Lists.to_list h.users |> List.hd
              in
              let* forms = Repo.Forms.of_household ~db p in
              let* sub =
                decoded
                  (Wire.Rsvp.decode h forms
                     [
                       (Wire.Rsvp.status_name g.id a, "coming");
                       (Wire.Rsvp.status_name g.id b, "coming");
                       (Wire.Rsvp.answer_name g.id id, "Yes");
                     ])
              in
              let* () = Repo.Responses.submit ~db sub in
              let* () = Repo.Invitations.set ~db p [ a ] in
              let* rs, _ = Repo.Responses.of_household ~db [] p in
              let* answers = Repo.Responses.of_question ~db q in
              Lwt_result.return
                (Check.all
                   [
                     Check.equal ~expected:[ a ]
                       (List.map (fun (r : D.Rsvp.response) -> r.event) rs);
                     Check.equal ~pp:string_of_int ~expected:0
                       (List.length answers);
                   ])));
      case "questions keep the order they are put in" (fun () ->
          outcome
          @@ with_db (fun db ->
              let* e = event db in
              let* f = form db e in
              let ask prompt =
                let draft = D.Question.make (text prompt) Free in
                Lwt_result.map
                  (fun id -> D.Question.with_id id draft)
                  (Repo.Questions.insert ~db f draft)
              in
              let* a = ask "First" in
              let* b = ask "Second" in
              let* c = ask "Third" in
              let* added =
                Repo.Forms.get ~db f
                |> Lwt_result.map (fun (f : _ D.Form.form) -> f.questions)
              in
              let* () = Repo.Questions.reorder ~db [ c; a; b ] in
              let* moved =
                Repo.Forms.get ~db f
                |> Lwt_result.map (fun (f : _ D.Form.form) -> f.questions)
              in
              let ids = List.map D.Question.id in
              Lwt_result.return
                (Check.all
                   [
                     Check.equal ~expected:(ids [ a; b; c ]) (ids added);
                     Check.equal ~expected:(ids [ c; a; b ]) (ids moved);
                   ])));
      case "editing a user's details keeps them an admin" (fun () ->
          outcome
          @@ with_db (fun db ->
              let* p = found db (one Gen.user) in
              let* h = Repo.Households.get ~db p in
              let u : _ D.User.user =
                Platform.Proof.Lists.to_list h.users |> List.hd
              in
              let* () = Repo.Users.promote ~db u.id in
              let* () =
                Repo.Users.update ~db { (one Gen.user) with id = u.id }
              in
              let* got = Repo.Users.get ~db u.id in
              let* h = Repo.Households.of_user ~db u.id in
              Lwt_result.return
                (Check.all
                   [
                     Check.holds "still an admin" got.admin;
                     Check.equal ~expected:p h.id;
                   ])));
      case "new users are not admins" (fun () ->
          outcome
          @@ with_db (fun db ->
              let* p = found db (one Gen.user) in
              let* h = Repo.Households.get ~db p in
              Lwt_result.return
                (Check.holds "nobody is an admin"
                   (List.for_all
                      (fun (u : _ D.User.user) -> not u.admin)
                      (Platform.Proof.Lists.to_list h.users)))));
    ]
