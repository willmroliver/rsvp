open Harness
open Persistence.Sqlite3
module G = QCheck2.Gen
module Lists = Proof.Lists
module Error = Port.Error
module Answers = Core.Answers.Make (Migrate.Context) (Handler.Uploads.Stores)

let bucket = Platform.Files.Folder (Filename.get_temp_dir_name ())

let update ctx link ~editor id answers =
  Lwt_result.bind (Answers.get ctx link ~editor id) (fun v ->
      Lwt_result.map ignore
        (Answers.update ctx ~bucket ~file:Handler.Uploads.file v answers []))

open Lwt_result.Syntax

let text s = Gen.english (Option.get (Domain.Text.parse s))

let asking db event =
  let* f =
    Repo.Forms.insert ~db
      { id = (); place = event; title = text "Songs"; questions = [] }
  in
  let* _ =
    Repo.Questions.insert ~db f
      (Domain.Form.Question.make (text "Which song?") Free)
  in
  Repo.Forms.get ~db f

let couple db =
  let* h = Auth_test.household db 2 in
  let a, b =
    match Lists.to_list h.users with
    | [ a; b ] -> (a, b)
    | _ -> failwith "expected two users"
  in
  let* l =
    Repo.Links.insert ~db
      (Option.get (Domain.Auth.make h ~links:[] [ a.id; b.id ]))
  in
  let* link = Repo.Links.get ~db l in
  Lwt_result.return (Migrate.context db, link, a, b)

let ids people =
  List.sort compare (List.map (fun ((u : Domain.User.t), _) -> u.id) people)

let answer (form : _ Domain.Form.t) user value =
  match form.questions with
  | [ q ] ->
      Result.get_ok
        (Wire.Form.Answer.decode_all [ user ] form.questions
           [ (Wire.Form.Answer.name user (Domain.Form.Question.id q), value) ])
  | _ -> failwith "expected one question"

let refused = function
  | Error Error.Not_found -> Lwt_result.return true
  | Error e -> Lwt_result.fail e
  | Ok _ -> Lwt_result.return false

let photo db uploader =
  Repo.Photo.insert ~db
    { (G.generate1 (Gen.photo (Some uploader))) with taken = None }

let suite =
  suite "Forms on their own page"
    [
      property
        "an upload is addressed only to a photo question of someone answering"
        G.(
          let* n = int_range 0 4 in
          flatten_list
            (List.init n (fun i ->
                 Gen.question (Domain.Form.Question.Id.of_int (i + 1)))))
        (fun questions ->
          let user = Domain.User.Id.of_int in
          let answering = [ user 1; user 2 ] in
          List.for_all
            (fun (u, Domain.Form.Question.Question q) ->
              Wire.Form.Answer.addressed answering questions
                (Wire.Form.Answer.name u q.id)
              =
              match q.kind with
              | Photos when List.mem u answering -> Some (u, q.id)
              | Photos | One _ | Many _ | Free -> None)
            (List.concat_map
               (fun u -> List.map (fun q -> (u, q)) questions)
               [ user 1; user 2; user 3 ]));
      case
        "a photo answer keeps only the photos it had, adds those uploaded, and \
         deletes those taken back unless an album has them" (fun () ->
          Persistence_test.outcome
          @@ Persistence_test.with_db (fun db ->
              let* ctx, link, a, b = couple db in
              let* f =
                Repo.Forms.insert ~db
                  {
                    id = ();
                    place = Alone;
                    title = text "Photos";
                    questions = [];
                  }
              in
              let* q =
                Repo.Questions.insert ~db f
                  (Domain.Form.Question.make (text "A photo of us?") Photos)
              in
              let* kept = photo db a.id in
              let* filed = photo db a.id in
              let* dropped = photo db a.id in
              let* forged = photo db b.id in
              let* album =
                Repo.Albums.insert ~db (G.generate1 (Gen.album (G.return [])))
              in
              let* () = Repo.Album_photo.insert ~db album [ filed ] in
              let answer photos =
                [
                  Domain.Form.Answer.Answer
                    { user = a.id; question = q; kind = Photos; value = photos };
                ]
              in
              let* () =
                Repo.Answers.save ~db [ a.id ] f
                  (answer [ kept; filed; dropped ])
              in
              let upload =
                ((a.id, q), (G.generate1 (Gen.photo (Some a.id)), "bytes"))
              in
              let* before = Answers.get ctx link ~editor:a.id f in
              let* deleted =
                Answers.update ctx ~bucket ~file:Handler.Uploads.file before
                  (answer [ kept; forged ])
                  [ upload ]
              in
              let* v = Answers.get ctx link ~editor:a.id f in
              let given =
                Option.fold ~none:[]
                  ~some:(fun (_, answers) ->
                    List.concat_map Domain.Form.Answer.photos answers)
                  v.yours
              in
              let* remaining = Repo.Photo.all ~db Domain.Photo.Everything in
              let ids = List.map (fun (p : _ Domain.Photo.t) -> p.id) in
              Lwt_result.return
                (Check.all
                   [
                     Check.holds "not kept and added"
                       (List.length given = 2
                       && List.mem kept given
                       && not (List.mem forged given));
                     Check.holds
                       "not deleting only the unfiled photo taken back"
                       (ids deleted = [ dropped ]
                       && List.mem filed (ids remaining)
                       && not (List.mem dropped (ids remaining)));
                     Check.holds "not showing the photos answered"
                       (List.length v.photos = 2);
                   ])));
      case
        "a form added on its own is asked of everyone on the link, and is no \
         part of anyone's details" (fun () ->
          Auth_test.outcome
          @@ Auth_test.with_db (fun db ->
              let* ctx, link, a, b = couple db in
              let* form = asking db Alone in
              let* v = Answers.get ctx link ~editor:a.id form.id in
              let answering = Core.Answers.answering v and others = v.locked in
              let* profile = Repo.Forms.profile ~db in
              Lwt_result.return
                (Check.all
                   [
                     Check.equal
                       ~expected:(List.sort compare [ a.id; b.id ])
                       (ids answering);
                     Check.equal ~expected:[] (ids others);
                     Check.equal ~expected:[]
                       (List.map (fun (f : _ Domain.Form.t) -> f.id) profile);
                   ])));
      case
        "an event's form is asked only of those on the link who accepted the \
         event" (fun () ->
          Auth_test.outcome
          @@ Auth_test.with_db (fun db ->
              let* ctx, link, a, b = couple db in
              let* e = Repo.Events.insert ~db (G.generate1 Gen.event) in
              let* form = asking db (Event e) in
              let* () = Repo.Event_users.insert ~db [ a.id; b.id ] e in
              let* unasked =
                Lwt.bind (Answers.get ctx link ~editor:a.id form.id) refused
              in
              let* events = Repo.Event_users.of_users ~db [ a.id; b.id ] in
              let* replies, answers =
                Lwt.return
                  (Result.map_error
                     (fun es ->
                       Error.Backend (Encoding.Error.errors_to_string es))
                     (Wire.Event.responses events
                        [
                          (Wire.Event.response_name a.id e, "accepted");
                          (Wire.Event.response_name b.id e, "declined");
                        ]))
              in
              let* () = Repo.Event_users.update ~db replies answers in
              let* v = Answers.get ctx link ~editor:b.id form.id in
              let answering = Core.Answers.answering v and others = v.locked in
              Lwt_result.return
                (Check.all
                   [
                     Check.holds "nobody is asked before anyone accepts" unasked;
                     Check.equal ~expected:[ a.id ] (ids answering);
                     Check.equal ~expected:[] (ids others);
                   ])));
      case
        "a member who signs in by email answers only for themselves, and \
         saving replaces what was given" (fun () ->
          Auth_test.outcome
          @@ Auth_test.with_db (fun db ->
              let* ctx, link, a, b = couple db in
              let* () = Repo.User.update_sign_in ~db b.id Email in
              let* link = Repo.Links.get ~db link.id in
              let* form = asking db Alone in
              let* v = Answers.get ctx link ~editor:a.id form.id in
              let answering = Core.Answers.answering v and others = v.locked in
              let forged =
                Wire.Form.Answer.decode_all (ids answering) form.questions
                  (Wire.Form.Answer.encode (answer form b.id "mine now"))
              in
              let* () =
                update ctx link ~editor:a.id form.id (answer form a.id "first")
              in
              let* () =
                update ctx link ~editor:a.id form.id (answer form a.id "second")
              in
              let* saved = Answers.get ctx link ~editor:a.id form.id in
              Lwt_result.return
                (Check.all
                   [
                     Check.equal ~expected:[ a.id ] (ids answering);
                     Check.equal ~expected:[ b.id ] (ids others);
                     Check.error forged;
                     Check.equal ~pp:Show.fields
                       ~expected:
                         (Wire.Form.Answer.encode (answer form a.id "second"))
                       (Wire.Form.Answer.encode
                          (List.concat_map snd (Option.to_list saved.yours)));
                   ])));
    ]
