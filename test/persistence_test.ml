open Harness
open Rsvp
open Persistence.Sqlite3
module G = QCheck2.Gen
module D = Domain
module Error = Platform.Service.Error

let ( let* ) = Lwt_result.bind

let with_db f =
  Lwt_main.run
  @@
  let* db =
    Migrate.connect (Uri.of_string "sqlite3::memory:")
    |> Lwt_result.map_error (fun e -> Error.Backend e)
  in
  let module C = (val db : Caqti_lwt.CONNECTION) in
  Lwt.finalize (fun () -> f db) C.disconnect

let statement sql =
  Caqti_request.Infix.(Caqti_type.unit ->. Caqti_type.unit) sql

let with_file f =
  let path = Filename.temp_file "rsvp" ".sqlite3" in
  let connect () =
    Migrate.connect (Uri.of_string ("sqlite3:" ^ path))
    |> Lwt_result.map_error (fun e -> Error.Backend e)
  in
  Fun.protect
    ~finally:(fun () ->
      List.iter
        (fun suffix ->
          if Sys.file_exists (path ^ suffix) then Sys.remove (path ^ suffix))
        [ ""; "-wal"; "-shm" ])
    (fun () -> Lwt_main.run (f connect))

let disconnect db =
  let module C = (val db : Caqti_lwt.CONNECTION) in
  Lwt_result.ok (C.disconnect ())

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

let data (g : _ D.User.t) = { g with id = () }
let event db = Repo.Events.insert ~db (one Gen.event)
let text s = Option.get (D.Text.parse s)
let prompt s = Gen.english (text s)

let options l =
  Platform.Proof.Lists.map
    (fun (c : _ D.Form.Choice.t) ->
      { c with key = Some (D.Text.local Language.En_gb c.label) })
    (Gen.choices (fun _ -> ()) (List.map text l))

let form db e =
  Repo.Forms.insert ~db (Some e)
    { id = (); builtin = None; title = prompt "Dinner"; questions = [] }

let decoded = function
  | Ok v -> Lwt_result.return v
  | Error es ->
      Lwt_result.fail
        (Error.Backend (Platform.Encoding.Error.errors_to_string es))

let members db p =
  let* h = Repo.Households.get ~db p in
  Lwt_result.return
    (List.map
       (fun (u : _ D.User.t) -> u.id)
       (Platform.Proof.Lists.to_list h.users))

let invite db p events =
  let* users = members db p in
  Repo.Event_users.replace ~db users events

let rsvp db p fields =
  let* users = members db p in
  let* events = Repo.Event_users.of_users ~db users in
  let* replies, answers = decoded (Wire.Event.responses events fields) in
  Repo.Event_users.update ~db replies answers

let invited db p =
  let* users = members db p in
  let* events = Repo.Event_users.of_users ~db users in
  Lwt_result.return
    (List.sort compare
       (List.sort_uniq compare
          (List.map (fun (r : D.Event.user) -> r.event.id) events)))

let chose (D.Form.Question.Question q) key =
  List.find_map
    (fun (c : _ D.Form.Choice.t) ->
      if c.key = Some key then
        Some (Wire.Form.Question.choice_codec.encode c.id)
      else None)
    (D.Form.Question.choices q.kind)

let answer g (D.Form.Question.Question q as question) keys =
  decoded
    (Wire.Form.Answer.decode
       (List.map
          (fun v -> (Wire.Form.Answer.name g q.id, v))
          (List.filter_map (chose question) keys))
       g question)

let builtin db name kind =
  let* f = Migrate.Builtin.form (Migrate.context db) in
  let* () =
    Migrate.Builtin.question (Migrate.context db) f
      (D.Form.Question.make ~builtin:name (prompt "Main") kind)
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
                Repo.Households.join ~db j []
              in
              let* _ = join () in
              let* _ = join () in
              let* h = Repo.Households.get ~db id in
              Lwt_result.return
                (Check.all
                   [
                     Check.equal ~pp:string_of_int ~expected:3
                       (D.Household.size h);
                     Check.holds "every seat is taken"
                       (Option.is_none (D.Household.join h (one Gen.user)));
                   ])));
      property ~count "guest update round-trips"
        ~print:Show.(pair user user)
        G.(pair Gen.user Gen.user)
        (fun (a, b) ->
          holds
          @@ with_db (fun db ->
              let* p = found db a in
              let* h = Repo.Households.get ~db p in
              let g : _ D.User.t =
                Platform.Proof.Lists.to_list h.users |> List.hd
              in
              let* () = Repo.User.update ~db { b with id = g.id } in
              let* got = Repo.User.get ~db g.id in
              Lwt_result.return (data got = b)));
      property ~count "localised text round-trips" Gen.localised (fun t ->
          holds
          @@ with_db (fun db ->
              let* id = Repo.Texts.insert ~db t in
              let* got = Repo.Texts.get ~db id in
              Lwt_result.return (got = t)));
      case "a text's use is where it appears" (fun () ->
          outcome
          @@ with_db (fun db ->
              let* e =
                Repo.Events.insert ~db
                  {
                    (one Gen.event) with
                    title = prompt "Ceremony";
                    description = Some (prompt "Smart dress, please");
                  }
              in
              let* f = form db e in
              let* _ =
                Repo.Questions.insert ~db f
                  (D.Form.Question.make (prompt "Coach?")
                     (One (options [ "Yes please"; "No thanks" ])))
              in
              let* texts = Repo.Texts.list ~db in
              let* uses =
                Sql.map
                  (fun (t, l) ->
                    Lwt_result.map
                      (fun use -> (D.Text.local Language.En_gb l, use))
                      (Repo.Texts.use ~db t))
                  texts
              in
              let expected =
                D.Localised.
                  [
                    ("Ceremony", Event_title);
                    ("Smart dress, please", Event_description);
                    ("Dinner", Form_title);
                    ("Coach?", Question_prompt);
                    ("Yes please", Choice_label);
                    ("No thanks", Choice_label);
                  ]
              in
              Lwt_result.return
                (Check.equal ~expected
                   (List.filter_map
                      (fun (written, _) ->
                        Option.map
                          (fun use -> (written, use))
                          (List.assoc_opt written uses))
                      expected))));
      case "deleting an event deletes its texts" (fun () ->
          outcome
          @@ with_db (fun db ->
              let* before = Repo.Texts.list ~db in
              let* e = event db in
              let* f = form db e in
              let* _ =
                Repo.Questions.insert ~db f
                  (D.Form.Question.make (prompt "Coach?")
                     (One (options [ "Yes"; "No" ])))
              in
              let* () = Repo.Events.delete ~db e in
              let* after = Repo.Texts.list ~db in
              Lwt_result.return
                (Check.equal ~pp:string_of_int ~expected:(List.length before)
                   (List.length after))));
      property ~count "event round-trips" ~print:Show.event Gen.event (fun e ->
          holds
          @@ with_db (fun db ->
              let* id = Repo.Events.insert ~db e in
              let* got = Repo.Events.get ~db id in
              Lwt_result.return (got = { e with id })));
      property ~count "questions round-trip" ~print:Show.question
        Gen.draft_question (fun (D.Form.Question.Question q) ->
          holds
          @@ with_db (fun db ->
              let* event = event db in
              let* f = form db event in
              let question = D.Form.Question.make q.prompt q.kind in
              let* id = Repo.Questions.insert ~db f question in
              let* got = Repo.Forms.get ~db f in
              Lwt_result.return
                (List.map
                   (fun q ->
                     ( D.Form.Question.id q,
                       Wire.Form.Question.encode Language.En_gb q ))
                   got.questions
                = [ (id, Wire.Form.Question.encode Language.En_gb question) ])));
      case "an edit keeps the choices of unchanged lines and adds the rest"
        (fun () ->
          outcome
          @@ with_db (fun db ->
              let* e = event db in
              let* f = form db e in
              let* id =
                Repo.Questions.insert ~db f
                  (D.Form.Question.make (prompt "Coach?")
                     (One (options [ "Yes"; "No" ])))
              in
              let* old = Repo.Questions.get ~db id in
              let* () =
                Repo.Questions.update ~db
                  (D.Form.Question.update Language.En_gb old
                     (D.Form.Question.make (prompt "Coach?")
                        (One (options [ "Maybe"; "Yes" ]))))
              in
              let* edited = Repo.Questions.get ~db id in
              let ids (D.Form.Question.Question q) =
                List.map
                  (fun (c : _ D.Form.Choice.t) -> c.id)
                  (D.Form.Question.choices q.kind)
              in
              Lwt_result.return
                (match (ids old, ids edited) with
                | [ _; yes ], [ maybe; yes' ] ->
                    Check.all
                      [
                        Check.equal ~expected:yes yes';
                        Check.holds "the new choice has a new id"
                          (not (List.mem maybe (ids old)));
                      ]
                | _ -> Fail "expected two choices before and after")));
      case "saving an unchanged event keeps its texts" (fun () ->
          outcome
          @@ with_db (fun db ->
              let* id = event db in
              let* e = Repo.Events.get ~db id in
              let* before = Repo.Texts.list ~db in
              let* () = Repo.Events.update ~db e in
              let* after = Repo.Texts.list ~db in
              Lwt_result.return (Check.equal ~expected:before after)));
      case "invitations round-trip" (fun () ->
          outcome
          @@ with_db (fun db ->
              let* p = found db (one Gen.user) in
              let* a = event db in
              let* b = event db in
              let* () = invite db p [ b; a ] in
              let* both = invited db p in
              let* () = invite db p [] in
              let* none = invited db p in
              Lwt_result.return
                (Check.all
                   [
                     Check.equal ~expected:(List.sort compare [ a; b ]) both;
                     Check.equal ~expected:[] none;
                   ])));
      case "joining a household copies its invitations" (fun () ->
          outcome
          @@ with_db (fun db ->
              let module Invitations =
                Core.Admin.Invitations (Migrate.Context) (Stores)
              in
              let module Users = Core.Admin.Users (Migrate.Context) (Stores) in
              let ctx = Migrate.context db in
              let* p = found db (one Gen.user) in
              let* h = Repo.Households.get ~db p in
              let* h =
                lift
                  (D.Household.update h { h.settings with seats = Gen.seats 2 })
              in
              let* () = Repo.Households.update ~db h in
              let* e = event db in
              let* () = Invitations.update ctx p [ e ] in
              let* joining = Users.create ctx p (data (one Gen.user)) in
              let* joined =
                lift
                  (match joining with
                  | Core.Admin.Joined id -> Some id
                  | Full -> None)
              in
              let* events = Repo.Event_users.of_users ~db [ joined ] in
              Lwt_result.return
                (Check.equal ~expected:[ e ]
                   (List.map (fun (r : D.Event.user) -> r.event.id) events))));
      case "a submission is read back, and replaced on resubmission" (fun () ->
          outcome
          @@ with_db (fun db ->
              let* p = found db (one Gen.user) in
              let* e = event db in
              let* () = invite db p [ e ] in
              let* f = form db e in
              let draft =
                D.Form.Question.make (prompt "Coach?")
                  (One (options [ "Yes"; "No" ]))
              in
              let* q = Repo.Questions.insert ~db f draft in
              let* stored = Repo.Questions.get ~db q in
              let* users = members db p in
              let g = List.hd users in
              let* () =
                rsvp db p
                  [
                    (Wire.Event.response_name g e, "accepted");
                    (Wire.Form.Answer.name g q, Option.get (chose stored "Yes"));
                  ]
              in
              let* () =
                rsvp db p [ (Wire.Event.response_name g e, "declined") ]
              in
              let* events = Repo.Event_users.of_users ~db users in
              let* xs = Repo.Answers.of_users ~db [ stored ] users in
              Lwt_result.return
                (Check.all
                   [
                     Check.equal ~expected:[ Some D.Event.Declined ]
                       (List.map (fun (r : D.Event.user) -> r.response) events);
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
              invite db p [ D.Event.Id 99 ])
          |> expect_error (function Error.Conflict _ -> true | _ -> false));
      case "deleting a household deletes its guests" (fun () ->
          outcome
          @@ with_db (fun db ->
              let* p = found db (one Gen.user) in
              let* () = Repo.Households.delete ~db p in
              let* users = Repo.User.list ~db in
              Lwt_result.return
                (Check.equal ~pp:string_of_int ~expected:0 (List.length users))));
      case "profile questions are stored once, however often we connect"
        (fun () ->
          outcome
          @@ with_db (fun db ->
              let* qs =
                Lwt_result.map D.Form.questions (Repo.Forms.profile ~db)
              in
              let* () = Migrate.Builtin.ensure (Migrate.context db) in
              let* again =
                Lwt_result.map D.Form.questions (Repo.Forms.profile ~db)
              in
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
              let* () = invite db p [ e ] in
              let* users = members db p in
              let g = List.hd users in
              let* profile =
                Lwt_result.map D.Form.questions (Repo.Forms.profile ~db)
              in
              let diet = List.hd profile in
              let* answer = answer g diet [ "vegan" ] in
              let* () = Repo.Answers.save_profile ~db g [ answer ] in
              let* () =
                rsvp db p [ (Wire.Event.response_name g e, "accepted") ]
              in
              let* kept = Repo.Answers.of_users ~db profile users in
              Lwt_result.return
                (Check.equal ~pp:string_of_int ~expected:1 (List.length kept))));
      case "a built-in question that keeps its answers migrates in place"
        (fun () ->
          outcome
          @@ with_db (fun db ->
              let* p = found db (one Gen.user) in
              let* h = Repo.Households.get ~db p in
              let g : _ D.User.t =
                Platform.Proof.Lists.to_list h.users |> List.hd
              in
              let* old = builtin db "main" (One (options [ "Fish"; "Beef" ])) in
              let* a = answer g.id old [ "Fish" ] in
              let* () = Repo.Answers.save_profile ~db g.id [ a ] in
              let* revised =
                builtin db "main" (Many (options [ "Fish"; "Beef"; "Tofu" ]))
              in
              let* kept = Repo.Answers.of_question ~db revised in
              Lwt_result.return
                (Check.all
                   [
                     Check.equal ~expected:(D.Form.Question.id old)
                       (D.Form.Question.id revised);
                     Check.equal ~pp:string_of_int ~expected:1
                       (List.length kept);
                   ])));
      case "a built-in change that would drop answers is refused" (fun () ->
          with_db (fun db ->
              let* p = found db (one Gen.user) in
              let* h = Repo.Households.get ~db p in
              let g : _ D.User.t =
                Platform.Proof.Lists.to_list h.users |> List.hd
              in
              let* old = builtin db "main" (One (options [ "Fish"; "Beef" ])) in
              let* a = answer g.id old [ "Fish" ] in
              let* () = Repo.Answers.save_profile ~db g.id [ a ] in
              builtin db "main" (One (options [ "Beef" ])))
          |> expect_error (function Error.Conflict _ -> true | _ -> false));
      case "revising a question drops only the answers it is told to" (fun () ->
          outcome
          @@ with_db (fun db ->
              let* f = Migrate.Builtin.form (Migrate.context db) in
              let draft =
                D.Form.Question.make (prompt "Main?")
                  (One (options [ "Fish"; "Beef" ]))
              in
              let* id = Repo.Questions.insert ~db f draft in
              let* q = Repo.Questions.get ~db id in
              let user choice =
                let* p = found db (one Gen.user) in
                let* h = Repo.Households.get ~db p in
                let g : _ D.User.t =
                  Platform.Proof.Lists.to_list h.users |> List.hd
                in
                let* a = answer g.id q [ choice ] in
                let* () = Repo.Answers.save_profile ~db g.id [ a ] in
                Lwt_result.return g.id
              in
              let* _ = user "Fish" in
              let* beef = user "Beef" in
              let (D.Form.Question.Question d) = q in
              let revised =
                D.Form.Question.update Language.En_gb q
                  (D.Form.Question.make d.prompt (One (options [ "Beef" ])))
              in
              let* answers = Repo.Answers.of_question ~db q in
              let _, lost = D.Form.Answer.migrate answers revised in
              let* () = Repo.Answers.revise ~db revised ~dropping:lost in
              let* stored = Repo.Questions.get ~db id in
              let* left = Repo.Answers.of_question ~db stored in
              Lwt_result.return
                (Check.all
                   [
                     Check.equal
                       ~expected:
                         (Wire.Form.Question.encode Language.En_gb revised)
                       (Wire.Form.Question.encode Language.En_gb stored);
                     Check.equal ~expected:[ beef ]
                       (List.map (fun (D.Form.Answer.Answer a) -> a.user) left);
                   ])));
      case "deleting a form takes its questions and answers with it" (fun () ->
          outcome
          @@ with_db (fun db ->
              let* p = found db (one Gen.user) in
              let* e = event db in
              let* () = invite db p [ e ] in
              let* f = form db e in
              let draft =
                D.Form.Question.make (prompt "Coach?")
                  (One (options [ "Yes"; "No" ]))
              in
              let* id = Repo.Questions.insert ~db f draft in
              let* q = Repo.Questions.get ~db id in
              let* users = members db p in
              let g = List.hd users in
              let* () =
                rsvp db p
                  [
                    (Wire.Event.response_name g e, "accepted");
                    (Wire.Form.Answer.name g id, Option.get (chose q "Yes"));
                  ]
              in
              let* before = Repo.Answers.of_question ~db q in
              let* () = Repo.Forms.delete ~db f in
              let* questions = Repo.Questions.list ~db in
              let* after = Repo.Answers.of_question ~db q in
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
              let* _ = Repo.Households.join ~db first [] in
              Repo.Households.join ~db second [])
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
              let* _ = Repo.Households.join ~db j [] in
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
              let* () = invite db p [ a; b ] in
              let* f = form db b in
              let draft =
                D.Form.Question.make (prompt "Coach?")
                  (One (options [ "Yes"; "No" ]))
              in
              let* id = Repo.Questions.insert ~db f draft in
              let* q = Repo.Questions.get ~db id in
              let* users = members db p in
              let g = List.hd users in
              let* () =
                rsvp db p
                  [
                    (Wire.Event.response_name g a, "accepted");
                    (Wire.Event.response_name g b, "accepted");
                    (Wire.Form.Answer.name g id, Option.get (chose q "Yes"));
                  ]
              in
              let* () = invite db p [ a ] in
              let* still = invited db p in
              let* answers = Repo.Answers.of_question ~db q in
              Lwt_result.return
                (Check.all
                   [
                     Check.equal ~expected:[ a ] still;
                     Check.equal ~pp:string_of_int ~expected:0
                       (List.length answers);
                   ])));
      case "questions keep the order they are put in" (fun () ->
          outcome
          @@ with_db (fun db ->
              let* e = event db in
              let* f = form db e in
              let ask prompt =
                Lwt_result.bind
                  (Repo.Questions.insert ~db f
                     (D.Form.Question.make (Gen.english (text prompt)) Free))
                  (Repo.Questions.get ~db)
              in
              let* a = ask "First" in
              let* b = ask "Second" in
              let* c = ask "Third" in
              let* added =
                Repo.Forms.get ~db f
                |> Lwt_result.map (fun (f : _ D.Form.t) -> f.questions)
              in
              let* () = Repo.Questions.reorder ~db [ c; a; b ] in
              let* moved =
                Repo.Forms.get ~db f
                |> Lwt_result.map (fun (f : _ D.Form.t) -> f.questions)
              in
              let ids = List.map D.Form.Question.id in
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
              let u : _ D.User.t =
                Platform.Proof.Lists.to_list h.users |> List.hd
              in
              let* () = Repo.User.promote ~db u.id in
              let* () =
                Repo.User.update ~db { (one Gen.user) with id = u.id }
              in
              let* got = Repo.User.get ~db u.id in
              let* h = Repo.Households.of_user ~db u.id in
              Lwt_result.return
                (Check.all
                   [
                     Check.holds "still an admin" got.admin;
                     Check.equal ~expected:p h.id;
                   ])));
      property ~count:10 "a 1.0.1 database keeps its users, now in English"
        ~print:Show.(list user)
        G.(list_size (int_range 1 4) Gen.user)
        (fun users ->
          holds
          @@ with_file (fun connect ->
              let* db = connect () in
              let* p = found db (List.hd users) in
              let* h = Repo.Households.get ~db p in
              let* h =
                lift
                  (D.Household.update h
                     { h.settings with seats = Gen.seats (List.length users) })
              in
              let* () = Repo.Households.update ~db h in
              let* () =
                Sql.each
                  (fun u ->
                    let* h = Repo.Households.get ~db p in
                    let* j = lift (D.Household.join h u) in
                    Lwt_result.map ignore (Repo.Households.join ~db j []))
                  (List.tl users)
              in
              let module C = (val db : Caqti_lwt.CONNECTION) in
              let* () =
                Sql.each
                  (fun sql ->
                    C.exec (statement sql) ()
                    |> Lwt_result.map_error (fun e ->
                        Error.Backend (Caqti_error.show e)))
                  [
                    "ALTER TABLE user DROP COLUMN language";
                    "UPDATE petrol_rsvp_version_db SET version = '1.0.1'";
                  ]
              in
              let* () = disconnect db in
              let* db = connect () in
              let* got = Repo.User.list ~db in
              let* version =
                Sql.value db Caqti_type.string
                  "SELECT version FROM petrol_rsvp_version_db"
              in
              let* () = disconnect db in
              Lwt_result.return
                (List.map data got
                 = List.map
                     (fun (u : _ D.User.t) ->
                       { u with language = Language.En_gb })
                     users
                && version = "1.0.2")));
      case "new users are not admins" (fun () ->
          outcome
          @@ with_db (fun db ->
              let* p = found db (one Gen.user) in
              let* h = Repo.Households.get ~db p in
              Lwt_result.return
                (Check.holds "nobody is an admin"
                   (List.for_all
                      (fun (u : _ D.User.t) -> not u.admin)
                      (Platform.Proof.Lists.to_list h.users)))));
    ]
