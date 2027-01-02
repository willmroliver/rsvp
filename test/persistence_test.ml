open Harness
open Persistence.Sqlite3
module G = QCheck2.Gen
module Error = Port.Error
open Lwt_result.Syntax

let connect uri =
  let* db =
    Migrate.connect uri |> Lwt_result.map_error (fun e -> Error.Backend e)
  in
  let+ () = Rsvp.Builtin.ensure db in
  db

let with_db f =
  Lwt_main.run
  @@
  let* db = connect (Uri.of_string "sqlite3::memory:") in
  let module C = (val db : Caqti_lwt.CONNECTION) in
  Lwt.finalize (fun () -> f db) C.disconnect

let versions = "petrol_rsvp_version_db"

let current =
  String.concat "." (List.map string_of_int (Version.version :> int list))

let downgrades =
  let otps = [ "ALTER TABLE otp RENAME TO code" ] in
  let photo_users = otps @ [ "DROP TABLE photo_user" ] in
  let tags = photo_users @ [ "DROP TABLE user_tag"; "DROP TABLE tag" ] in
  let last_names =
    tags
    @ [
        "ALTER TABLE user ADD COLUMN kept TEXT NOT NULL DEFAULT ''";
        "UPDATE user SET kept = coalesce(last_name, '')";
        "ALTER TABLE user DROP COLUMN last_name";
        "ALTER TABLE user RENAME COLUMN kept TO last_name";
      ]
  in
  let answer_photos = last_names @ [ "DROP TABLE answer_photo" ] in
  let mail_albums = answer_photos @ [ "DROP TABLE mail_album" ] in
  let mail_photos = mail_albums @ [ "DROP TABLE mail_photo" ] in
  let albums =
    mail_photos
    @ List.map (( ^ ) "DROP TABLE ")
        [
          "album_photo";
          "album_form";
          "album_event";
          "album_household";
          "album_user";
          "album";
        ]
  in
  let photos = albums @ [ "DROP TABLE photo" ] in
  let forms = photos @ [ "DROP TABLE mail_form" ] in
  let sign_in =
    forms @ [ "DROP TABLE code"; "ALTER TABLE user DROP COLUMN sign_in" ]
  in
  let log = sign_in @ [ "DROP TABLE mail_user" ] in
  let mails =
    log
    @ List.map (( ^ ) "DROP TABLE ")
        [ "hook"; "mail_event"; "mail_text"; "mail" ]
  in
  let seats =
    "ALTER TABLE household ADD COLUMN seats INTEGER NOT NULL DEFAULT 1"
  in
  [
    ("1.0.15", otps);
    ("1.0.14", photo_users);
    ("1.0.13", tags);
    ("1.0.12", last_names);
    ("1.0.11", answer_photos);
    ("1.0.10", mail_albums);
    ("1.0.9", mail_photos);
    ("1.0.8", albums);
    ("1.0.7", photos);
    ("1.0.6", forms);
    ("1.0.5", sign_in);
    ("1.0.4", log);
    ("1.0.3", mails);
    ("1.0.2", mails @ [ seats ]);
    ("1.0.1", mails @ [ seats; "ALTER TABLE user DROP COLUMN language" ]);
  ]

let downgrade db version =
  let module C = (val db : Caqti_lwt.CONNECTION) in
  Port.each
    (fun sql ->
      C.exec (Caqti_request.Infix.(Caqti_type.unit ->. Caqti_type.unit) sql) ()
      |> Lwt_result.map_error (fun e -> Error.Backend (Caqti_error.show e)))
    (List.assoc version downgrades
    @ [ Printf.sprintf "UPDATE %s SET version = '%s'" versions version ])

let version db =
  Sql.value db Caqti_type.string ("SELECT version FROM " ^ versions)

let schema db =
  Lwt_result.map
    (fun sql -> String.concat "" (String.split_on_char '"' sql))
    (Sql.value db Caqti_type.string
       "SELECT group_concat(sql, ';') FROM (SELECT sql FROM sqlite_master \
        ORDER BY name)")

let added = " DEFAULT '" ^ Wire.User.sign_in_codec.encode Link ^ "'"

let rec settled schema =
  let n = String.length added in
  let rec at i =
    if i + n > String.length schema then None
    else if String.sub schema i n = added then Some i
    else at (i + 1)
  in
  match at 0 with
  | None -> schema
  | Some i ->
      String.sub schema 0 i
      ^ settled (String.sub schema (i + n) (String.length schema - i - n))

let with_file f =
  let path = Filename.temp_file "rsvp" ".sqlite3" in
  let connect () = connect (Uri.of_string ("sqlite3:" ^ path)) in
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

let stored_texts ~db =
  let module C = (val db : Caqti_lwt.CONNECTION) in
  Lwt_result.bind
    (C.collect_list
       Caqti_request.Infix.(
         (Caqti_type.unit ->* Caqti_type.int) "SELECT id FROM text ORDER BY id")
       ()
    |> Lwt_result.map_error (fun e -> Error.Backend (Caqti_error.show e)))
    (fun ids -> Repo.Texts.of_ids ~db (List.map Domain.Localised.Id.of_int ids))

let holds = function
  | Ok b -> b
  | Error e -> QCheck2.Test.fail_report (Error.to_string e)

let outcome = function Ok o -> o | Error e -> Fail (Error.to_string e)

let gains older =
  outcome
  @@ with_file (fun connect ->
      let* db = connect () in
      let* fresh = schema db in
      let* () = downgrade db older in
      let* () = disconnect db in
      let* db = connect () in
      let* migrated = schema db in
      let* at = version db in
      let* () = disconnect db in
      Lwt_result.return
        (Check.all
           [
             Check.equal ~expected:fresh (settled migrated);
             Check.equal ~expected:current at;
           ]))

let one = G.generate1
let count = 30
let found db g = Repo.Households.insert ~db g

let expect_error matches = function
  | Ok _ -> Fail "expected an error"
  | Error e -> if matches e then Pass else Fail (Error.to_string e)

let conflict = function Error.Conflict _ -> true | _ -> false

let lift = function
  | Some v -> Lwt_result.return v
  | None -> Lwt_result.fail (Error.Conflict "invariant")

let data (u : Domain.User.t) = u.profile
let event db = Repo.Events.insert ~db (one Gen.event)
let text s = Option.get (Domain.Text.parse s)
let prompt s = Gen.english (text s)

let options l =
  Proof.Lists.map
    (fun (c : _ Domain.Form.Choice.t) ->
      { c with key = Some (Domain.Text.local Language.En_gb c.label) })
    (Gen.choices (fun _ -> ()) (List.map text l))

let rows (Domain.Form.Question.Question old) labels =
  Proof.Lists.map
    (fun (c : _ Domain.Form.Choice.t) ->
      {
        c with
        id =
          Option.map
            (fun (o : _ Domain.Form.Choice.t) -> o.id)
            (List.find_opt
               (fun (o : _ Domain.Form.Choice.t) ->
                 Domain.Localised.get Language.En_gb o.label
                 = Domain.Localised.get Language.En_gb c.label)
               (Domain.Form.Question.choices old.kind));
      })
    (options labels)

let form db e =
  Repo.Forms.insert ~db
    { id = (); place = Event e; title = prompt "Dinner"; questions = [] }

let leaf s =
  Domain.Mail.Text ({ id = (); text = prompt s } : (_, _) Domain.Localised.text)

let mail content : Domain.Mail.((draft, unit) t) =
  { id = (); subject = prompt "News"; content }

let written e =
  Domain.Mail.map (fun (t : (_, _) Domain.Localised.text) -> t.text) e

let decoded = function
  | Ok v -> Lwt_result.return v
  | Error es ->
      Lwt_result.fail (Error.Backend (Encoding.Error.errors_to_string es))

let members db p =
  let* h = Repo.Households.get ~db p in
  Lwt_result.return
    (List.map (fun (u : Domain.User.t) -> u.id) (Proof.Lists.to_list h.users))

let invite db p events =
  let* users = members db p in
  let* current = Repo.Event_users.of_users ~db users in
  let* () =
    Port.each
      (Repo.Event_users.delete ~db users)
      (List.sort_uniq compare
         (List.filter_map
            (fun (r : Domain.Event.user) ->
              if List.mem r.event.id events then None else Some r.event.id)
            current))
  in
  Port.each (Repo.Event_users.insert ~db users) events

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
          (List.map (fun (r : Domain.Event.user) -> r.event.id) events)))

let chose (Domain.Form.Question.Question q) key =
  List.find_map
    (fun (c : _ Domain.Form.Choice.t) ->
      if c.key = Some key then
        Some (Wire.Form.Question.choice_codec.encode c.id)
      else None)
    (Domain.Form.Question.choices q.kind)

let answer g (Domain.Form.Question.Question q as question) keys =
  decoded
    (Wire.Form.Answer.decode
       (List.map
          (fun v -> (Wire.Form.Answer.name g q.id, v))
          (List.filter_map (chose question) keys))
       g question)

let title = (Result.get_ok Rsvp.Builtin.content).title

let builtin db name kind =
  let* f = Rsvp.Builtin.Service.form (Migrate.context db) title in
  let* () =
    Rsvp.Builtin.Service.question (Migrate.context db) f
      (Domain.Form.Question.make ~builtin:name (prompt "Main") kind)
  in
  let* q = Repo.Questions.builtin ~db f name in
  lift q

let suite =
  suite "Persistence.Sqlite3"
    [
      property ~count "a founded household holds its founder" ~print:Show.user
        Gen.profile (fun g ->
          holds
          @@ with_db (fun db ->
              let* p = found db g in
              let* h = Repo.Households.get ~db p in
              Lwt_result.return
                (List.map data (Proof.Lists.to_list h.users) = [ g ]
                && h.settings = Domain.Household.default)));
      property ~count "household settings and address round-trip"
        ~print:Show.settings Gen.settings (fun s ->
          holds
          @@ with_db (fun db ->
              let* id = found db (one Gen.profile) in
              let* h = Repo.Households.get ~db id in
              let* () =
                Repo.Households.update ~db (Domain.Household.update h s)
              in
              let* got = Repo.Households.get ~db id in
              Lwt_result.return (got.settings = s)));
      property ~count "everyone who joins a household is in it"
        ~print:Show.(list user)
        G.(list_size (int_range 0 13) Gen.profile)
        (fun joining ->
          holds
          @@ with_db (fun db ->
              let* id = found db (one Gen.profile) in
              let* h = Repo.Households.get ~db id in
              let* () =
                Port.each
                  (fun u ->
                    Lwt_result.map ignore
                      (Repo.Households.join ~db (Domain.Household.join h u) []))
                  joining
              in
              let* h = Repo.Households.get ~db id in
              Lwt_result.return
                (List.map data (List.tl (Proof.Lists.to_list h.users)) = joining)));
      property ~count "the households of some guests are those holding them"
        G.(
          pair
            (list_size (int_range 1 4) (int_range 1 3))
            (list_size (int_range 0 6) bool))
        (fun (sizes, picks) ->
          holds
          @@ with_db (fun db ->
              let* () =
                Port.each
                  (fun size ->
                    let* id = found db (one Gen.profile) in
                    let* h = Repo.Households.get ~db id in
                    Port.each
                      (fun u ->
                        Lwt_result.map ignore
                          (Repo.Households.join ~db
                             (Domain.Household.join h u)
                             []))
                      (List.init (size - 1) (fun _ -> one Gen.profile)))
                  sizes
              in
              let* all = Repo.Households.all ~db in
              let users = Domain.Household.users all in
              let chosen =
                List.filteri
                  (fun n _ ->
                    Option.value ~default:false (List.nth_opt picks n))
                  users
              in
              let+ got =
                Repo.Households.of_users ~db (List.map Domain.User.id chosen)
              in
              got
              = List.filter
                  (fun (h : Domain.Household.t) ->
                    List.exists
                      (fun (u : Domain.User.t) ->
                        Option.is_some (Domain.Household.user h u.id))
                      chosen)
                  all));
      property ~count "guest update round-trips"
        ~print:Show.(pair user user)
        G.(pair Gen.profile Gen.profile)
        (fun (a, b) ->
          holds
          @@ with_db (fun db ->
              let* p = found db a in
              let* h = Repo.Households.get ~db p in
              let g : Domain.User.t = Proof.Lists.to_list h.users |> List.hd in
              let* () = Repo.User.update ~db g.id b in
              let* got = Repo.User.get ~db g.id in
              Lwt_result.return (data got = b)));
      property ~count "localised text round-trips" Gen.localised (fun t ->
          holds
          @@ with_db (fun db ->
              let* id = Repo.Texts.insert ~db t in
              let* got = Repo.Texts.get ~db id in
              Lwt_result.return (got = { id; text = t })));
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
                  (Domain.Form.Question.make (prompt "Coach?")
                     (One (options [ "Yes please"; "No thanks" ])))
              in
              let* _ = Repo.Mails.insert ~db (mail (leaf "Hello all")) in
              let* texts = stored_texts ~db in
              let* uses =
                Port.all
                  (fun (t : (_, _) Domain.Localised.text) ->
                    Lwt_result.map
                      (fun use ->
                        (Domain.Text.local Language.En_gb t.text, use))
                      (Repo.Texts.use ~db t.id))
                  texts
              in
              let expected =
                Domain.Localised.
                  [
                    ("Ceremony", Event_title);
                    ("Smart dress, please", Event_description);
                    ("Dinner", Form_title);
                    ("Coach?", Question_prompt);
                    ("Yes please", Choice_label);
                    ("No thanks", Choice_label);
                    ("News", Mail_subject);
                    ("Hello all", Mail_text);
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
              let* before = stored_texts ~db in
              let* e = event db in
              let* f = form db e in
              let* _ =
                Repo.Questions.insert ~db f
                  (Domain.Form.Question.make (prompt "Coach?")
                     (One (options [ "Yes"; "No" ])))
              in
              let* () = Repo.Events.delete ~db e in
              let* after = stored_texts ~db in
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
        Gen.draft_question (fun (Domain.Form.Question.Question q) ->
          holds
          @@ with_db (fun db ->
              let* event = event db in
              let* f = form db event in
              let question = Domain.Form.Question.make q.prompt q.kind in
              let* id = Repo.Questions.insert ~db f question in
              let* got = Repo.Forms.get ~db f in
              Lwt_result.return
                (List.map
                   (fun q ->
                     ( Domain.Form.Question.id q,
                       Wire.Form.Question.encode Language.En_gb
                         ~key:(Fun.const "") q ))
                   got.questions
                = [
                    ( id,
                      Wire.Form.Question.encode Language.En_gb
                        ~key:(Fun.const "") question );
                  ])));
      case "a form keeps where it lives: built in, an event's or on its own"
        (fun () ->
          outcome
          @@ with_db (fun db ->
              let* e = event db in
              let placed place =
                let* f =
                  Repo.Forms.insert ~db
                    { id = (); place; title = prompt "Songs"; questions = [] }
                in
                let+ (got : _ Domain.Form.t) = Repo.Forms.get ~db f in
                got.place
              in
              let* at_event = placed (Event e) in
              let* alone = placed Alone in
              let+ built_in = placed (Builtin "songs") in
              Check.equal
                ~expected:[ Domain.Form.Event e; Alone; Builtin "songs" ]
                [ at_event; alone; built_in ]));
      case "an edit keeps the choices of the rows it keeps and adds the rest"
        (fun () ->
          outcome
          @@ with_db (fun db ->
              let* e = event db in
              let* f = form db e in
              let* id =
                Repo.Questions.insert ~db f
                  (Domain.Form.Question.make (prompt "Coach?")
                     (One (options [ "Yes"; "No" ])))
              in
              let* old = Repo.Questions.get ~db id in
              let* () =
                Repo.Questions.update ~db
                  (Domain.Form.Question.update Language.En_gb old
                     (Domain.Form.Question.make (prompt "Coach?")
                        (One (rows old [ "Maybe"; "Yes" ]))))
              in
              let* edited = Repo.Questions.get ~db id in
              let ids (Domain.Form.Question.Question q) =
                List.map
                  (fun (c : _ Domain.Form.Choice.t) -> c.id)
                  (Domain.Form.Question.choices q.kind)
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
              let* before = stored_texts ~db in
              let* () = Repo.Events.update ~db e in
              let* after = stored_texts ~db in
              Lwt_result.return (Check.equal ~expected:before after)));
      property ~count "a mail round-trips with its texts in every language"
        G.(
          pair Gen.localised
            (Gen.expr
               ~event:(map Domain.Event.Id.of_int (int_range 1 2))
               ~form:(map Domain.Form.Id.of_int (int_range 1 2))
               (map
                  (fun text ->
                    ({ id = (); text } : (_, _) Domain.Localised.text))
                  Gen.localised)))
        (fun (subject, content) ->
          holds
          @@ with_db (fun db ->
              let* _ = event db in
              let* _ = event db in
              let* _ =
                Repo.Forms.insert ~db
                  {
                    id = ();
                    place = Alone;
                    title = prompt "Songs";
                    questions = [];
                  }
              in
              let* id = Repo.Mails.insert ~db { id = (); subject; content } in
              let* got = Repo.Mails.get ~db id in
              Lwt_result.return
                (got.id = id && got.subject = subject
                && written got.content = written content)));
      case
        "an edit keeps its texts' translations, and deletes the texts it drops"
        (fun () ->
          outcome
          @@ with_db (fun db ->
              let* id =
                Repo.Mails.insert ~db
                  (mail
                     (Col (Proof.Lists.make (leaf "Kept") [ leaf "Dropped" ])))
              in
              let* m = Repo.Mails.get ~db id in
              let* kept, dropped =
                lift
                  (match Domain.Mail.texts m.content with
                  | [ k; d ] -> Some (k, d)
                  | _ -> None)
              in
              let* () =
                Repo.Texts.update ~db
                  {
                    kept with
                    text =
                      Domain.Localised.translate Language.It (text "Tenuto")
                        kept.text;
                  }
              in
              let* kept = Repo.Texts.get ~db kept.id in
              let* () =
                Repo.Mails.update ~db
                  {
                    m with
                    content =
                      Row
                        (Proof.Lists.make
                           (Domain.Mail.Text { kept with id = Some kept.id })
                           [
                             Domain.Mail.Text
                               { id = None; text = prompt "Added" };
                           ]);
                  }
              in
              let* edited = Repo.Mails.get ~db id in
              let* gone = Lwt_result.ok (Repo.Texts.get ~db dropped.id) in
              Lwt_result.return
                (match (Domain.Mail.texts edited.content, gone) with
                | [ k; a ], Error Error.Not_found ->
                    Check.all
                      [
                        Check.equal ~expected:kept k;
                        Check.equal ~expected:(prompt "Added") a.text;
                      ]
                | _ ->
                    Fail
                      "expected the kept text, a new one, and the dropped one \
                       gone")));
      case "an edit can't take over another's text" (fun () ->
          outcome
          @@ with_db (fun db ->
              let* e =
                Repo.Events.insert ~db
                  {
                    (one Gen.event) with
                    title = prompt "Ceremony";
                    description = None;
                  }
              in
              let* texts = stored_texts ~db in
              let* title =
                lift
                  (List.find_opt
                     (fun (t : (_, _) Domain.Localised.text) ->
                       t.text = prompt "Ceremony")
                     texts)
              in
              let* id = Repo.Mails.insert ~db (mail (leaf "Hello")) in
              let* m = Repo.Mails.get ~db id in
              let* () =
                Repo.Mails.update ~db
                  {
                    m with
                    content =
                      Domain.Mail.Text
                        { id = Some title.id; text = prompt "Taken" };
                  }
              in
              let* event = Repo.Events.get ~db e in
              let* edited = Repo.Mails.get ~db id in
              Lwt_result.return
                (Check.all
                   [
                     Check.equal ~expected:(prompt "Ceremony") event.title;
                     Check.holds "the mail has a text of its own"
                       (List.for_all
                          (fun (t : (_, _) Domain.Localised.text) ->
                            t.id <> title.id)
                          (Domain.Mail.texts edited.content));
                   ])));
      case "deleting a mail deletes its texts" (fun () ->
          outcome
          @@ with_db (fun db ->
              let* before = stored_texts ~db in
              let* id =
                Repo.Mails.insert ~db
                  (mail (Col (Proof.Lists.make (leaf "Hello") [ leaf "Bye" ])))
              in
              let* () = Repo.Mails.delete ~db id in
              let* after = stored_texts ~db in
              Lwt_result.return (Check.equal ~expected:before after)));
      case "an event a mail shows is kept until the mail no longer shows it"
        (fun () ->
          outcome
          @@ with_db (fun db ->
              let* e = event db in
              let* id = Repo.Mails.insert ~db (mail (Domain.Mail.Event e)) in
              let* refused = Lwt_result.ok (Repo.Events.delete ~db e) in
              let* m = Repo.Mails.get ~db id in
              let* () =
                Repo.Mails.update ~db { m with content = Domain.Mail.Divider }
              in
              let* deleted = Lwt_result.ok (Repo.Events.delete ~db e) in
              Lwt_result.return
                (Check.all
                   [
                     expect_error conflict refused;
                     outcome (Result.map (fun () -> Pass) deleted);
                   ])));
      case
        "a letter holds the events, forms, photos and albums its mail shows, \
         and no others" (fun () ->
          outcome
          @@ with_db (fun db ->
              let module Mails = Core.Mails.Make (Migrate.Context) (Stores) in
              let* e = event db in
              let* _ = event db in
              let* f = form db e in
              let* _ = form db e in
              let* p = Repo.Photo.insert ~db (one (Gen.photo None)) in
              let* _ = Repo.Photo.insert ~db (one (Gen.photo None)) in
              let* a = Repo.Albums.insert ~db (one (Gen.album (G.return []))) in
              let* _ = Repo.Albums.insert ~db (one (Gen.album (G.return []))) in
              let* m =
                Repo.Mails.insert ~db
                  (mail
                     (Domain.Mail.Col
                        (Option.get
                           (Proof.Lists.of_list
                              [
                                Domain.Mail.Event e;
                                Form f;
                                Photo (Inline, p);
                                Album a;
                              ]))))
              in
              let* () = Repo.Hook.update ~db Invited m in
              let* letter = Mails.of_hook (Migrate.context db) Invited in
              let* event = Repo.Events.get ~db e in
              let* form = Repo.Forms.get ~db f in
              let* photo = Repo.Photo.get ~db p in
              let* album = Repo.Albums.get ~db a in
              Lwt_result.return
                (Check.equal
                   ~expected:
                     {
                       Domain.Mail.events = [ event ];
                       forms = [ form ];
                       photos = [ photo ];
                       albums = [ album ];
                     }
                   letter.available)));
      case "a new database gives each hook a built-in mail" (fun () ->
          outcome
          @@ with_db (fun db ->
              let* hooks = Repo.Hook.list ~db in
              let* mails =
                Port.all (fun (_, m) -> Repo.Mails.get ~db m) hooks
              in
              Lwt_result.return
                (Check.all
                   [
                     Check.equal ~expected:Domain.Mail.hooks
                       (List.map fst hooks);
                     Check.equal ~pp:string_of_int ~expected:2
                       (List.length mails);
                   ])));
      case "a hook sends one mail, which is kept while it does" (fun () ->
          outcome
          @@ with_db (fun db ->
              let* built_in = Repo.Hook.get ~db Invited in
              let* a = Repo.Mails.insert ~db (mail (leaf "First")) in
              let* b = Repo.Mails.insert ~db (mail (leaf "Second")) in
              let* () = Repo.Hook.update ~db Invited a in
              let* () = Repo.Hook.update ~db Invited b in
              let* sent = Repo.Hook.get ~db Invited in
              let* () = Repo.Mails.delete ~db a in
              let* () = Repo.Mails.delete ~db built_in in
              let* refused = Lwt_result.ok (Repo.Mails.delete ~db b) in
              Lwt_result.return
                (Check.all
                   [
                     Check.equal ~expected:b sent; expect_error conflict refused;
                   ])));
      case "a mail sent to a guest twice is had by them once" (fun () ->
          outcome
          @@ with_db (fun db ->
              let* p = found db (one Gen.profile) in
              let* users = members db p in
              let* u = lift (List.nth_opt users 0) in
              let* m = Repo.Mails.insert ~db (mail (leaf "Hello")) in
              let* () = Repo.Mail_user.insert ~db m u in
              let* () = Repo.Mail_user.insert ~db m u in
              let* had = Repo.Mail_user.of_mail ~db m in
              Lwt_result.return (Check.equal ~expected:[ u ] had)));
      case
        "an audience is the guests it names, leaving out those who've had the \
         mail" (fun () ->
          outcome
          @@ with_db (fun db ->
              let* p = found db (one Gen.profile) in
              let* h = Repo.Households.get ~db p in
              let* () =
                Port.each
                  (fun u ->
                    Lwt_result.map ignore
                      (Repo.Households.join ~db (Domain.Household.join h u) []))
                  [ one Gen.profile; one Gen.profile ]
              in
              let* users = members db p in
              let* a, b, c =
                lift
                  (match users with [ a; b; c ] -> Some (a, b, c) | _ -> None)
              in
              let* e = event db in
              let* () = invite db p [ e ] in
              let* invited = Repo.Event_users.of_event ~db e in
              let* () =
                Repo.Event_users.update ~db
                  (List.map
                     (fun (r : Domain.Event.user) ->
                       {
                         r with
                         response =
                           List.assoc_opt r.user.id
                             [ (a, Domain.Event.Accepted); (b, Declined) ];
                       })
                     invited)
                  []
              in
              let* f = form db e in
              let* alone =
                Repo.Forms.insert ~db
                  {
                    id = ();
                    place = Alone;
                    title = prompt "Songs";
                    questions = [];
                  }
              in
              let* q =
                Repo.Questions.insert ~db alone
                  (Domain.Form.Question.make (prompt "Which?") Free)
              in
              let* () =
                Repo.Answers.save ~db [ c ] alone
                  [
                    Domain.Form.Answer.Answer
                      {
                        user = c;
                        question = q;
                        kind = Free;
                        value = Some (text "Ours");
                      };
                  ]
              in
              let* m = Repo.Mails.insert ~db (mail (leaf "Hello")) in
              let* had_by_b = Repo.Mails.insert ~db (mail (leaf "Again")) in
              let* had_by_c = Repo.Mails.insert ~db (mail (leaf "Still")) in
              let* () = Repo.Mail_user.insert ~db had_by_b b in
              let* () = Repo.Mail_user.insert ~db had_by_c c in
              let unsent m audience =
                Lwt_result.map (List.sort compare)
                  (Repo.Mail_users.unsent ~db m audience)
              in
              let* everyone = unsent had_by_b Domain.User.everyone in
              let* invitees =
                unsent had_by_c (Gen.group [ Domain.Mail.Invitees e ])
              in
              let* accepted =
                unsent m (Gen.group [ Domain.Mail.Replied (e, Accepted) ])
              in
              let* unreplied =
                unsent m (Gen.group [ Domain.Mail.Unreplied e ])
              in
              let* asked = unsent m (Gen.group [ Domain.Mail.Unanswered f ]) in
              let* everyone_asked =
                unsent m (Gen.group [ Domain.Mail.Unanswered alone ])
              in
              let* either =
                unsent m
                  (Gen.group [ Domain.Mail.Replied (e, Accepted); Unreplied e ])
              in
              Lwt_result.return
                (Check.all
                   [
                     Check.equal ~expected:(List.sort compare [ a; c ]) everyone;
                     Check.equal ~expected:(List.sort compare [ a; b ]) invitees;
                     Check.equal ~expected:[ a ] accepted;
                     Check.equal ~expected:[ c ] unreplied;
                     Check.equal ~expected:[ a ] asked;
                     Check.equal
                       ~expected:(List.sort compare [ a; b ])
                       everyone_asked;
                     Check.equal ~expected:(List.sort compare [ a; c ]) either;
                   ])));
      case "invitations round-trip" (fun () ->
          outcome
          @@ with_db (fun db ->
              let* p = found db (one Gen.profile) in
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
                Core.Admin.Invitations.Make (Migrate.Context) (Stores)
              in
              let module Users =
                Core.Admin.Users.Make (Migrate.Context) (Stores)
              in
              let ctx = Migrate.context db in
              let* p = found db (one Gen.profile) in
              let* e = event db in
              let* () =
                Invitations.create ctx
                  ~access:(Gen.admin (Domain.User.Id.of_int 1))
                  (Proof.Lists.singleton p) e
              in
              let* joined =
                Users.create ctx
                  ~access:(Gen.admin (Domain.User.Id.of_int 1))
                  p (one Gen.profile)
              in
              let* events = Repo.Event_users.of_users ~db [ joined ] in
              Lwt_result.return
                (Check.equal ~expected:[ e ]
                   (List.map (fun (r : Domain.Event.user) -> r.event.id) events))));
      case "a submission is read back, and replaced on resubmission" (fun () ->
          outcome
          @@ with_db (fun db ->
              let* p = found db (one Gen.profile) in
              let* e = event db in
              let* () = invite db p [ e ] in
              let* f = form db e in
              let draft =
                Domain.Form.Question.make (prompt "Coach?")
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
                     Check.equal
                       ~expected:[ Some Domain.Event.Declined ]
                       (List.map
                          (fun (r : Domain.Event.user) -> r.response)
                          events);
                     Check.equal ~pp:string_of_int ~expected:0 (List.length xs);
                   ])));
      case "a missing row is Not_found" (fun () ->
          with_db (fun db ->
              Repo.Households.get ~db (Domain.Household.Id.of_int 42))
          |> expect_error (( = ) Error.Not_found));
      property ~count:20
        "the guests list shows the households its filters name: those with a \
         guest tagged, invited, or not invited, any of each and all of them \
         together"
        G.(
          list_size (int_range 1 5)
            (triple (int_range 1 3) bool (int_range 0 3)))
        (fun households ->
          holds
          @@ with_db (fun db ->
              let* e = event db in
              let* t = Repo.Tag.insert ~db { id = (); name = text "Family" } in
              let* made =
                Port.all
                  (fun (size, invited, tagged) ->
                    let* p = found db (one Gen.profile) in
                    let* h = Repo.Households.get ~db p in
                    let* () =
                      Port.each
                        (fun u ->
                          Lwt_result.map ignore
                            (Repo.Households.join ~db
                               (Domain.Household.join h u)
                               []))
                        (List.init (size - 1) (fun _ -> one Gen.profile))
                    in
                    let* () = invite db p (if invited then [ e ] else []) in
                    let* users = members db p in
                    let* () =
                      Repo.User_tag.insert ~db
                        (List.filteri (fun i _ -> i < tagged) users)
                        t
                    in
                    Lwt_result.return (p, invited, tagged > 0))
                  households
              in
              let shown filter =
                Lwt_result.map
                  (fun (page : _ Encoding.Listing.page) ->
                    List.map (fun (h : Domain.Household.t) -> h.id) page.items)
                  (Repo.Households.list ~db filter
                     {
                       Encoding.Listing.default with
                       lim = Encoding.Listing.Limit.clamp 100;
                     })
              in
              let those keep =
                List.filter_map
                  (fun (p, invited, tagged) ->
                    if keep invited tagged then Some p else None)
                  made
              in
              let everyone = Domain.Household.everyone in
              let* all = shown everyone in
              let* with_tag = shown { everyone with tagged = [ t ] } in
              let* invited = shown { everyone with invited = [ e ] } in
              let* uninvited = shown { everyone with uninvited = [ e ] } in
              let* both =
                shown { everyone with tagged = [ t ]; invited = [ e ] }
              in
              let* either =
                shown { everyone with tagged = [ t; Domain.Tag.Id.of_int 999 ] }
              in
              let* neither =
                shown { everyone with invited = [ e ]; uninvited = [ e ] }
              in
              Lwt_result.return
                (all = those (fun _ _ -> true)
                && with_tag = those (fun _ tagged -> tagged)
                && invited = those (fun invited _ -> invited)
                && uninvited = those (fun invited _ -> not invited)
                && both = those (fun invited tagged -> invited && tagged)
                && either = with_tag && neither = [])));
      case
        "tagging households tags each of their guests, untagging clears them, \
         and a household's own tags stay with its guests" (fun () ->
          outcome
          @@ with_db (fun db ->
              let module User_tags =
                Core.Admin.User_tags.Make (Migrate.Context) (Stores)
              in
              let ctx = Migrate.context db in
              let access = Gen.admin (Domain.User.Id.of_int 1) in
              let* p = found db (one Gen.profile) in
              let* h = Repo.Households.get ~db p in
              let* _ =
                Repo.Households.join ~db
                  (Domain.Household.join h (one Gen.profile))
                  []
              in
              let* other = found db (one Gen.profile) in
              let* family =
                Repo.Tag.insert ~db { id = (); name = text "Family" }
              in
              let* maybe =
                Repo.Tag.insert ~db { id = (); name = text "Maybe" }
              in
              let* users = members db p in
              let* outsiders = members db other in
              let pairs ids =
                Lwt_result.map
                  (fun tagged ->
                    List.sort compare
                      (List.concat_map
                         (fun ((t : _ Domain.Tag.t), users) ->
                           List.map
                             (fun u -> (u, t.id))
                             (Proof.Lists.to_list users))
                         tagged))
                  (Repo.User_tag.of_users ~db ids)
              in
              let* () =
                User_tags.create ctx ~access
                  (Proof.Lists.make p [ other ])
                  family
              in
              let* tagged = pairs (users @ outsiders) in
              let* () =
                User_tags.delete ctx ~access
                  (Proof.Lists.singleton other)
                  family
              in
              let* () =
                User_tags.update ctx ~access p
                  [ (List.hd users, [ maybe ]); (List.hd outsiders, [ maybe ]) ]
              in
              let* after = pairs (users @ outsiders) in
              Lwt_result.return
                (Check.all
                   [
                     Check.equal
                       ~expected:
                         (List.sort compare
                            (List.map
                               (fun u -> (u, family))
                               (users @ outsiders)))
                       tagged;
                     Check.equal
                       ~expected:
                         (List.sort compare
                            ((List.hd users, maybe)
                            :: List.map (fun u -> (u, family)) (List.tl users)))
                       after;
                   ])));
      case "pages report the total, not the page size" (fun () ->
          outcome
          @@ with_db (fun db ->
              let* _ = found db (one Gen.profile) in
              let* _ = found db (one Gen.profile) in
              let* _ = found db (one Gen.profile) in
              let* _ = found db (one Gen.profile) in
              let lim = Option.get @@ Encoding.Listing.Limit.of_int 3 in
              let* page =
                Repo.Households.list ~db Domain.Household.everyone
                  { Encoding.Listing.default with lim }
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
              let* p = found db (one Gen.profile) in
              invite db p [ Domain.Event.Id.of_int 99 ])
          |> expect_error (function Error.Conflict _ -> true | _ -> false));
      case "deleting a household deletes its guests" (fun () ->
          outcome
          @@ with_db (fun db ->
              let* p = found db (one Gen.profile) in
              let* () = Repo.Households.delete ~db p in
              let* users = Repo.User.list ~db in
              Lwt_result.return
                (Check.equal ~pp:string_of_int ~expected:0 (List.length users))));
      case "profile questions are stored once, however often we connect"
        (fun () ->
          outcome
          @@ with_db (fun db ->
              let* qs =
                Lwt_result.map Domain.Form.questions (Repo.Forms.profile ~db)
              in
              let* () = Rsvp.Builtin.ensure db in
              let* again =
                Lwt_result.map Domain.Form.questions (Repo.Forms.profile ~db)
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
              let* p = found db (one Gen.profile) in
              let* e = event db in
              let* () = invite db p [ e ] in
              let* users = members db p in
              let g = List.hd users in
              let* profile =
                Lwt_result.map Domain.Form.questions (Repo.Forms.profile ~db)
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
              let* p = found db (one Gen.profile) in
              let* h = Repo.Households.get ~db p in
              let g : Domain.User.t = Proof.Lists.to_list h.users |> List.hd in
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
                     Check.equal
                       ~expected:(Domain.Form.Question.id old)
                       (Domain.Form.Question.id revised);
                     Check.equal ~pp:string_of_int ~expected:1
                       (List.length kept);
                   ])));
      case "a built-in change that would drop answers is refused" (fun () ->
          with_db (fun db ->
              let* p = found db (one Gen.profile) in
              let* h = Repo.Households.get ~db p in
              let g : Domain.User.t = Proof.Lists.to_list h.users |> List.hd in
              let* old = builtin db "main" (One (options [ "Fish"; "Beef" ])) in
              let* a = answer g.id old [ "Fish" ] in
              let* () = Repo.Answers.save_profile ~db g.id [ a ] in
              builtin db "main" (One (options [ "Beef" ])))
          |> expect_error (function Error.Conflict _ -> true | _ -> false));
      case "revising a question drops only the answers it is told to" (fun () ->
          outcome
          @@ with_db (fun db ->
              let* f = Rsvp.Builtin.Service.form (Migrate.context db) title in
              let draft =
                Domain.Form.Question.make (prompt "Main?")
                  (One (options [ "Fish"; "Beef" ]))
              in
              let* id = Repo.Questions.insert ~db f draft in
              let* q = Repo.Questions.get ~db id in
              let user choice =
                let* p = found db (one Gen.profile) in
                let* h = Repo.Households.get ~db p in
                let g : Domain.User.t =
                  Proof.Lists.to_list h.users |> List.hd
                in
                let* a = answer g.id q [ choice ] in
                let* () = Repo.Answers.save_profile ~db g.id [ a ] in
                Lwt_result.return g.id
              in
              let* _ = user "Fish" in
              let* beef = user "Beef" in
              let (Domain.Form.Question.Question d) = q in
              let revised =
                Domain.Form.Question.update Language.En_gb q
                  (Domain.Form.Question.make d.prompt (One (rows q [ "Beef" ])))
              in
              let* answers = Repo.Answers.of_question ~db q in
              let _, lost = Domain.Form.Answer.migrate answers revised in
              let* () = Repo.Answers.revise ~db revised ~dropping:lost in
              let* stored = Repo.Questions.get ~db id in
              let* left = Repo.Answers.of_question ~db stored in
              Lwt_result.return
                (Check.all
                   [
                     Check.equal
                       ~expected:
                         (Wire.Form.Question.encode Language.En_gb
                            ~key:(Fun.const "") revised)
                       (Wire.Form.Question.encode Language.En_gb
                          ~key:(Fun.const "") stored);
                     Check.equal ~expected:[ beef ]
                       (List.map
                          (fun (Domain.Form.Answer.Answer a) -> a.user)
                          left);
                   ])));
      case "deleting a form takes its questions and answers with it" (fun () ->
          outcome
          @@ with_db (fun db ->
              let* p = found db (one Gen.profile) in
              let* e = event db in
              let* () = invite db p [ e ] in
              let* f = form db e in
              let draft =
                Domain.Form.Question.make (prompt "Coach?")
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
      case "un-inviting a household clears its replies to that event" (fun () ->
          outcome
          @@ with_db (fun db ->
              let* p = found db (one Gen.profile) in
              let* a = event db in
              let* b = event db in
              let* () = invite db p [ a; b ] in
              let* f = form db b in
              let draft =
                Domain.Form.Question.make (prompt "Coach?")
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
      case
        "inviting households to an event keeps their replies, and uninviting \
         them clears only that event's" (fun () ->
          outcome
          @@ with_db (fun db ->
              let module Invitations =
                Core.Admin.Invitations.Make (Migrate.Context) (Stores)
              in
              let ctx = Migrate.context db in
              let access = Gen.admin (Domain.User.Id.of_int 1) in
              let* p = found db (one Gen.profile) in
              let* other = found db (one Gen.profile) in
              let* a = event db in
              let* b = event db in
              let* () = invite db p [ a; b ] in
              let* f = form db b in
              let* id =
                Repo.Questions.insert ~db f
                  (Domain.Form.Question.make (prompt "Coach?")
                     (One (options [ "Yes"; "No" ])))
              in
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
              let* () =
                Invitations.create ctx ~access (Proof.Lists.make p [ other ]) a
              in
              let* () =
                Invitations.delete ctx ~access (Proof.Lists.singleton p) b
              in
              let* kept = invited db p in
              let* joined = invited db other in
              let* replies = Repo.Event_users.of_users ~db [ g ] in
              let* answers = Repo.Answers.of_question ~db q in
              Lwt_result.return
                (Check.all
                   [
                     Check.equal ~expected:[ a ] kept;
                     Check.equal ~expected:[ a ] joined;
                     Check.equal
                       ~expected:[ Some Domain.Event.Accepted ]
                       (List.map
                          (fun (r : Domain.Event.user) -> r.response)
                          replies);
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
                     (Domain.Form.Question.make
                        (Gen.english (text prompt))
                        Free))
                  (Repo.Questions.get ~db)
              in
              let* a = ask "First" in
              let* b = ask "Second" in
              let* c = ask "Third" in
              let* added =
                Repo.Forms.get ~db f
                |> Lwt_result.map (fun (f : _ Domain.Form.t) -> f.questions)
              in
              let* () = Repo.Questions.reorder ~db [ c; a; b ] in
              let* moved =
                Repo.Forms.get ~db f
                |> Lwt_result.map (fun (f : _ Domain.Form.t) -> f.questions)
              in
              let ids = List.map Domain.Form.Question.id in
              Lwt_result.return
                (Check.all
                   [
                     Check.equal ~expected:(ids [ a; b; c ]) (ids added);
                     Check.equal ~expected:(ids [ c; a; b ]) (ids moved);
                   ])));
      case "editing a user's details keeps them an admin" (fun () ->
          outcome
          @@ with_db (fun db ->
              let* p = found db (one Gen.profile) in
              let* h = Repo.Households.get ~db p in
              let u : Domain.User.t = Proof.Lists.to_list h.users |> List.hd in
              let* () = Repo.User.promote ~db u.id in
              let* () = Repo.User.update ~db u.id (one Gen.profile) in
              let* got = Repo.User.get ~db u.id in
              let* h = Repo.Households.of_user ~db u.id in
              Lwt_result.return
                (Check.all
                   [
                     Check.holds "still an admin" (got.role = Admin);
                     Check.equal ~expected:p h.id;
                   ])));
      property ~count "the admins are the guests promoted and not demoted"
        G.(list_size (int_range 1 5) (int_range 0 2))
        (fun roles ->
          holds
          @@ with_db (fun db ->
              let* users =
                Port.all
                  (fun role ->
                    let* p = found db (one Gen.profile) in
                    let* h = Repo.Households.get ~db p in
                    let u = h.users.head in
                    let* () =
                      match role with
                      | 0 -> Lwt_result.return ()
                      | 1 -> Repo.User.promote ~db u.id
                      | _ ->
                          let* () = Repo.User.promote ~db u.id in
                          Repo.User.demote ~db u.id
                    in
                    Repo.User.get ~db u.id)
                  roles
              in
              let+ admins = Repo.User.admins ~db in
              admins
              = List.filter
                  (fun (u : Domain.User.t) ->
                    Option.is_some (Domain.User.admin u))
                  users));
      property ~count:10 "a 1.0.1 database keeps its users, now in English"
        ~print:Show.(list user)
        G.(list_size (int_range 1 4) Gen.profile)
        (fun users ->
          holds
          @@ with_file (fun connect ->
              let* db = connect () in
              let* p = found db (List.hd users) in
              let* h = Repo.Households.get ~db p in
              let* () =
                Port.each
                  (fun u ->
                    Lwt_result.map ignore
                      (Repo.Households.join ~db (Domain.Household.join h u) []))
                  (List.tl users)
              in
              let* () = downgrade db "1.0.1" in
              let* () = disconnect db in
              let* db = connect () in
              let* got = Repo.User.list ~db in
              let* at = version db in
              let* () = disconnect db in
              Lwt_result.return
                (List.map data got
                 = List.map
                     (fun (u : Domain.User.profile) ->
                       { u with language = Language.En_gb })
                     users
                && at = current)));
      property ~count:10
        "a 1.0.2 database keeps its households, without their seats, in the \
         schema of a new one"
        ~print:Show.(list settings)
        G.(list_size (int_range 1 4) Gen.settings)
        (fun settings ->
          holds
          @@ with_file (fun connect ->
              let* db = connect () in
              let* () =
                Port.each
                  (fun s ->
                    let* id = found db (one Gen.profile) in
                    let* h = Repo.Households.get ~db id in
                    Repo.Households.update ~db (Domain.Household.update h s))
                  settings
              in
              let* before = Repo.Households.all ~db in
              let* fresh = schema db in
              let* () = downgrade db "1.0.2" in
              let* () = disconnect db in
              let* db = connect () in
              let* after = Repo.Households.all ~db in
              let* migrated = schema db in
              let* at = version db in
              let* () = disconnect db in
              Lwt_result.return
                (after = before && settled migrated = fresh && at = current)));
      case "a 1.0.3 database gains the mail tables, in the schema of a new one"
        (fun () -> gains "1.0.3");
      case "a 1.0.4 database gains the send log, in the schema of a new one"
        (fun () -> gains "1.0.4");
      case
        "a 1.0.5 database gains sign-in methods and codes, in the schema of a \
         new one" (fun () -> gains "1.0.5");
      case
        "a 1.0.6 database gains the forms its mails link to, in the schema of \
         a new one" (fun () -> gains "1.0.6");
      case "a 1.0.11 database gains photos given as answers" (fun () ->
          gains "1.0.11");
      case "a 1.0.13 database gains tags, in the schema of a new one" (fun () ->
          gains "1.0.13");
      case "a 1.0.14 database gains the guests in photos" (fun () ->
          gains "1.0.14");
      property ~count:30
        "a photo's guests come first, then everyone, by name, matching each \
         word of a search in a first or last name"
        G.(
          pair
            (list_size (int_range 0 8)
               (triple
                  (oneof_list [ "Ada"; "Alan"; "ada"; "Grace"; "Tom" ])
                  (option (oneof_list [ "Lovelace"; "Turing"; "Hopper" ]))
                  bool))
            (oneof_list
               [ None; Some "a"; Some "ADA"; Some "an tu"; Some "race" ]))
        (fun (people, term) ->
          holds
          @@ with_db (fun db ->
              let* p = Repo.Photo.insert ~db (one (Gen.photo None)) in
              let* made =
                Port.all
                  (fun (first, last, tagged) ->
                    let* h =
                      found db
                        {
                          (one Gen.profile) with
                          first_name = text first;
                          last_name = Option.map text last;
                        }
                    in
                    let* users = members db h in
                    Lwt_result.return (List.hd users, first, last, tagged))
                  people
              in
              let* () =
                Repo.Photo_user.insert ~db p
                  (List.filter_map
                     (fun (u, _, _, tagged) -> if tagged then Some u else None)
                     made)
              in
              let words =
                Option.fold ~none:[]
                  ~some:(fun t ->
                    List.filter (( <> ) "")
                      (String.split_on_char ' ' (String.lowercase_ascii t)))
                  term
              in
              let within word name =
                let name = String.lowercase_ascii name in
                let n = String.length word in
                let rec at i =
                  i + n <= String.length name
                  && (String.sub name i n = word || at (i + 1))
                in
                at 0
              in
              let expected =
                List.sort compare
                  (List.filter_map
                     (fun (u, first, last, tagged) ->
                       if
                         List.for_all
                           (fun w ->
                             within w first
                             || Option.fold ~none:false ~some:(within w) last)
                           words
                       then Some (not tagged, first, last, u)
                       else None)
                     made)
              in
              let+ page =
                Repo.Photo_user.list ~db p (Option.map text term)
                  {
                    Encoding.Listing.default with
                    lim = Encoding.Listing.Limit.clamp 100;
                  }
              in
              page.total = List.length expected
              && List.map
                   (function
                     | Domain.Photo.Tagged (u : Domain.User.t) -> (false, u.id)
                     | Untagged u -> (true, u.id))
                   page.items
                 = List.map (fun (untagged, _, _, u) -> (untagged, u)) expected));
      case "a guest's photos are the ones they are in" (fun () ->
          outcome
          @@ with_db (fun db ->
              let* h = found db (one Gen.profile) in
              let* users = members db h in
              let u = List.hd users in
              let* a = Repo.Photo.insert ~db (one (Gen.photo None)) in
              let* _ = Repo.Photo.insert ~db (one (Gen.photo None)) in
              let* c = Repo.Photo.insert ~db (one (Gen.photo None)) in
              let* () = Repo.Photo_user.insert ~db a [ u ] in
              let* () = Repo.Photo_user.insert ~db c [ u ] in
              let* () = Repo.Photo_user.delete ~db c [ u ] in
              let+ shown = Repo.Photo.all ~db (Users u) in
              Check.equal ~expected:[ a ]
                (List.map (fun (p : _ Domain.Photo.t) -> p.id) shown)));
      property ~count:10
        "a 1.0.12 database keeps its guests' last names, in the schema of a \
         new one"
        ~print:Show.(list user)
        G.(list_size (int_range 1 4) Gen.profile)
        (fun users ->
          holds
          @@ with_file (fun connect ->
              let* db = connect () in
              let* () =
                Port.each (fun u -> Lwt_result.map ignore (found db u)) users
              in
              let* before = Repo.User.list ~db in
              let* fresh = schema db in
              let* () = downgrade db "1.0.12" in
              let* () = disconnect db in
              let* db = connect () in
              let* after = Repo.User.list ~db in
              let* migrated = schema db in
              let* at = version db in
              let* () = disconnect db in
              Lwt_result.return
                (after = before && settled migrated = fresh && at = current)));
      case "a photo taken out of the site leaves the answers it was in"
        (fun () ->
          outcome
          @@ with_db (fun db ->
              let* h = found db (one Gen.profile) in
              let* users = members db h in
              let u = List.hd users in
              let* f =
                Repo.Forms.insert ~db
                  {
                    id = ();
                    place = Alone;
                    title = prompt "Photos";
                    questions = [];
                  }
              in
              let* q =
                Repo.Questions.insert ~db f
                  (Domain.Form.Question.make (prompt "A photo?") Photos)
              in
              let* first = Repo.Photo.insert ~db (one (Gen.photo (Some u))) in
              let* second = Repo.Photo.insert ~db (one (Gen.photo (Some u))) in
              let* () =
                Repo.Answers.save ~db [ u ] f
                  [
                    Domain.Form.Answer.Answer
                      {
                        user = u;
                        question = q;
                        kind = Photos;
                        value = [ first; second ];
                      };
                  ]
              in
              let* form = Repo.Forms.get ~db f in
              let* before = Repo.Answers.of_users ~db form.questions [ u ] in
              let* () = Repo.Photo.delete ~db first in
              let* after = Repo.Answers.of_users ~db form.questions [ u ] in
              Lwt_result.return
                (Check.all
                   [
                     Check.holds "not read back"
                       (List.concat_map Domain.Form.Answer.photos before
                       = [ first; second ]);
                     Check.holds "not left"
                       (List.concat_map Domain.Form.Answer.photos after
                       = [ second ]);
                   ])));
      case "a 1.0.10 database gains the albums its mails link to" (fun () ->
          gains "1.0.10");
      case "an album a mail links to is kept until the mail no longer does"
        (fun () ->
          with_db (fun db ->
              let* a = Repo.Albums.insert ~db (one (Gen.album (G.return []))) in
              let* _ = Repo.Mails.insert ~db (mail (Domain.Mail.Album a)) in
              Repo.Albums.delete ~db a)
          |> expect_error conflict);
      case "a 1.0.9 database gains the photos its mails show" (fun () ->
          gains "1.0.9");
      case "a photo a mail shows is kept until the mail no longer shows it"
        (fun () ->
          with_db (fun db ->
              let* p = Repo.Photo.insert ~db (one (Gen.photo None)) in
              let* _ =
                Repo.Mails.insert ~db (mail (Domain.Mail.Photo (Inline, p)))
              in
              Repo.Photo.delete ~db p)
          |> expect_error conflict);
      case "a 1.0.8 database gains albums, in the schema of a new one"
        (fun () -> gains "1.0.8");
      property ~count:20
        "the store picks texts by how far they are translated, as the domain \
         does, and pages them"
        G.(
          pair
            (list_size (int_range 0 8) Gen.localised)
            (pair (int_range 0 8) (int_range 1 4)))
        (fun (texts, (off, lim)) ->
          holds
          @@ with_db (fun db ->
              let* _ = Port.all (fun t -> Repo.Texts.insert ~db t) texts in
              let* all = stored_texts ~db in
              let args : Encoding.Listing.args =
                {
                  off = Option.get (Encoding.Listing.Offset.of_int off);
                  lim = Encoding.Listing.Limit.clamp lim;
                }
              in
              let expected status =
                List.filter
                  (fun (t : (_, _) Domain.Localised.text) ->
                    Domain.Localised.status t.text = status)
                  all
              in
              let+ pages =
                Port.all
                  (fun status -> Repo.Texts.list ~db status args)
                  Domain.Localised.statuses
              in
              List.for_all2
                (fun status page -> page = Gen.page args (expected status))
                Domain.Localised.statuses pages));
      property ~count:20 "an album round-trips with whoever it is for"
        G.(
          pair
            (Gen.album (return []))
            (list_size (int_range 0 4) (int_range 0 3)))
        (fun (a, kinds) ->
          holds
          @@ with_db (fun db ->
              let* h = found db (one Gen.profile) in
              let* users = members db h in
              let* e = event db in
              let* f = form db e in
              let keys =
                List.map
                  (function
                    | 0 -> Domain.Photo.Album.Guest (List.hd users)
                    | 1 -> Household h
                    | 2 -> Invitees e
                    | _ -> Asked f)
                  kinds
              in
              let a = { a with audience = Gen.group keys } in
              let* id = Repo.Albums.insert ~db a in
              let* got = Repo.Albums.get ~db id in
              let* edited =
                Repo.Albums.update ~db
                  { got with audience = Domain.User.everyone; access = Sharing }
              in
              let* again = Repo.Albums.get ~db id in
              Lwt_result.return
                (edited = ()
                && got = { a with id }
                && again
                   = {
                       got with
                       audience = Domain.User.everyone;
                       access = Sharing;
                     })));
      property ~count:20
        "a person's albums are the ones that reach them, holding a photo when \
         asked"
        G.(
          pair
            (list_size (int_range 1 4)
               (pair
                  (Gen.album (return []))
                  (list_size (int_range 0 2) (int_range 0 3))))
            (list_size (int_range 0 4) (int_range 0 3)))
        (fun (albums, kinds) ->
          holds
          @@ with_db (fun db ->
              let* h = found db (one Gen.profile) in
              let* users = members db h in
              let* e = event db in
              let* f = form db e in
              let key = function
                | 0 -> Domain.Photo.Album.Guest (List.hd users)
                | 1 -> Household h
                | 2 -> Invitees e
                | _ -> Asked f
              in
              let* ids =
                Port.all
                  (fun ((a : _ Domain.Photo.Album.t), audience) ->
                    Repo.Albums.insert ~db
                      { a with audience = Gen.group (List.map key audience) })
                  albums
              in
              let* p = Repo.Photo.insert ~db (one (Gen.photo None)) in
              let* () =
                Port.each
                  (fun id -> Repo.Album_photo.insert ~db id [ p ])
                  (List.filteri (fun i _ -> i mod 2 = 0) ids)
              in
              let person = List.map key kinds in
              let reaches a =
                match Domain.Photo.Album.reach person a with
                | Hidden -> false
                | Viewing | Sharing -> true
              in
              let* all = Repo.Albums.list ~db in
              let* holding = Repo.Album_photo.of_photo ~db p in
              let* mine = Repo.Albums.of_person ~db person in
              let+ with_photo = Repo.Albums.of_person ~db ~photo:p person in
              mine = List.filter reaches all
              && with_photo
                 = List.filter
                     (fun (a : _ Domain.Photo.Album.t) ->
                       reaches a && List.mem a.id holding)
                     all));
      property ~count:20
        "the forms asking someone are the ones Event.asked says"
        G.(
          pair
            (list_size (int_range 0 3)
               (option (oneof_list Domain.Event.responses)))
            (list_size (int_range 1 4) (int_range 0 2)))
        (fun (responses, places) ->
          holds
          @@ with_db (fun db ->
              let* p = found db (one Gen.profile) in
              let* h = Repo.Households.get ~db p in
              let* () =
                Port.each
                  (fun _ ->
                    Lwt_result.map ignore
                      (Repo.Households.join ~db
                         (Domain.Household.join h (one Gen.profile))
                         []))
                  responses
              in
              let* users = members db p in
              let* e = event db in
              let* other = event db in
              let* () = invite db p [ e; other ] in
              let* invited = Repo.Event_users.of_event ~db e in
              let* () =
                Repo.Event_users.update ~db
                  (List.map
                     (fun (r : Domain.Event.user) ->
                       {
                         r with
                         response =
                           Option.join
                             (List.assoc_opt r.user.id
                                (List.combine (List.tl users) responses));
                       })
                     invited)
                  []
              in
              let* _ =
                Port.all
                  (fun place ->
                    Repo.Forms.insert ~db
                      {
                        id = ();
                        place =
                          (match place with
                          | 0 -> Event e
                          | 1 -> Event other
                          | _ -> Alone);
                        title = prompt "Dinner";
                        questions = [];
                      })
                  places
              in
              let* forms = Repo.Forms.list ~db in
              let* event_users = Repo.Event_users.of_users ~db users in
              let+ asking =
                Port.all
                  (fun u ->
                    Lwt_result.map (List.sort compare) (Repo.Forms.asking ~db u))
                  users
              in
              asking
              = List.map
                  (fun u ->
                    List.sort compare
                      (List.filter_map
                         (fun (f : _ Domain.Form.t) ->
                           match
                             Domain.Event.asked f event_users Fun.id [ u ]
                           with
                           | [] -> None
                           | _ :: _ -> Some f.id)
                         forms))
                  users));
      case "an event an album is for is kept until the album is not" (fun () ->
          with_db (fun db ->
              let* e = event db in
              let a = one (Gen.album (G.return [])) in
              let* _ =
                Repo.Albums.insert ~db
                  {
                    a with
                    audience = Gen.group [ Domain.Photo.Album.Invitees e ];
                  }
              in
              Repo.Events.delete ~db e)
          |> expect_error conflict);
      case "an album's photos are in the order they were taken, each once"
        (fun () ->
          outcome
          @@ with_db (fun db ->
              let a = one (Gen.album (G.return [])) in
              let* album = Repo.Albums.insert ~db a in
              let at hour =
                Result.to_option
                  (Domain.Calendar.make_datetime ~year:2026 ~month:6 ~day:20
                     ~hour ~minute:0)
              in
              let* late =
                Repo.Photo.insert ~db
                  { (one (Gen.photo None)) with taken = at 22 }
              in
              let* early =
                Repo.Photo.insert ~db
                  { (one (Gen.photo None)) with taken = at 14 }
              in
              let* undated =
                Repo.Photo.insert ~db
                  { (one (Gen.photo None)) with taken = None }
              in
              let* () =
                Repo.Album_photo.insert ~db album [ undated; late; early; late ]
              in
              let* stored = Repo.Albums.get ~db album in
              let* photos = Repo.Album_photo.of_albums ~db [ stored ] in
              let* albums = Repo.Album_photo.of_photo ~db late in
              Lwt_result.return
                (Check.all
                   [
                     Check.holds "not in the order taken"
                       (List.concat_map
                          (fun (_, photos) ->
                            List.map (fun (p : _ Domain.Photo.t) -> p.id) photos)
                          photos
                       = [ early; late; undated ]);
                     Check.holds "not in its album" (albums = [ album ]);
                   ])));
      case "a 1.0.7 database gains photos, in the schema of a new one"
        (fun () -> gains "1.0.7");
      property ~count "a photo round-trips, and is found by its digest"
        (Gen.photo None) (fun p ->
          holds
          @@ with_db (fun db ->
              let* id = Repo.Photo.insert ~db p in
              let* got = Repo.Photo.get ~db id in
              let* found = Repo.Photo.of_digest ~db p.digest in
              let* missing =
                Repo.Photo.of_digest ~db
                  (Option.get (Domain.Photo.digest (String.make 64 'f')))
              in
              Lwt_result.return
                (got = { p with id } && found = Some got && missing = None)));
      case "a digest is stored once" (fun () ->
          let p = one (Gen.photo None) in
          with_db (fun db ->
              let* _ = Repo.Photo.insert ~db p in
              Repo.Photo.insert ~db p)
          |> expect_error conflict);
      case "a photo outlives its uploader, as uploaded by nobody" (fun () ->
          outcome
          @@ with_db (fun db ->
              let* h = found db (one Gen.profile) in
              let* users = members db h in
              let u = List.hd users in
              let* id = Repo.Photo.insert ~db (one (Gen.photo (Some u))) in
              let* before = Repo.Photo.get ~db id in
              let* () = Repo.User.delete ~db u in
              let* p = Repo.Photo.get ~db id in
              Lwt_result.return
                (Check.all
                   [
                     Check.holds "was uploaded by them"
                       (before.uploader = Some u);
                     Check.holds "still has an uploader" (p.uploader = None);
                   ])));
      property ~count:10 "a 1.0.5 database's users all sign in by link"
        ~print:Show.(list user)
        G.(list_size (int_range 1 4) Gen.profile)
        (fun users ->
          holds
          @@ with_file (fun connect ->
              let* db = connect () in
              let* p = found db (List.hd users) in
              let* h = Repo.Households.get ~db p in
              let* () =
                Port.each
                  (fun u ->
                    Lwt_result.map ignore
                      (Repo.Households.join ~db (Domain.Household.join h u) []))
                  (List.tl users)
              in
              let* before = Repo.User.list ~db in
              let* () =
                Port.each
                  (fun (u : Domain.User.t) ->
                    Repo.User.update_sign_in ~db u.id Email)
                  before
              in
              let* () = downgrade db "1.0.5" in
              let* () = disconnect db in
              let* db = connect () in
              let* after = Repo.User.list ~db in
              let* () = disconnect db in
              Lwt_result.return
                (after
                = List.map
                    (fun (u : Domain.User.t) -> { u with sign_in = Link })
                    before)));
      case "new users are not admins" (fun () ->
          outcome
          @@ with_db (fun db ->
              let* p = found db (one Gen.profile) in
              let* h = Repo.Households.get ~db p in
              Lwt_result.return
                (Check.holds "nobody is an admin"
                   (List.for_all
                      (fun (u : Domain.User.t) -> u.role = Guest)
                      (Proof.Lists.to_list h.users)))));
    ]
