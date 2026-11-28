open Rsvp
open Persistence.Sqlite3
module Error = Core.Common.Error
module W = Wire
module D = Domain
module E = W.Event.Model
module L = W.Address.Model
module G = W.Guest.Model
module H = W.Household.Model
module N = W.Question.Name

let ( let* ) = Lwt_result.bind

let rec each f = function
  | [] -> Lwt_result.return ()
  | x :: xs ->
      let* () = f x in
      each f xs

let parse decode fields =
  Lwt.return
    (decode fields
    |> Result.map_error (fun es ->
        Error.Backend (W.Common.Error.errors_to_string es)))

let lift = function
  | Some v -> Lwt_result.return v
  | None -> Lwt_result.fail (Error.Conflict "seed data breaks an invariant")

let event title (starts, ends) venue description =
  [
    (E.name Title, title);
    (E.name Schedule, starts);
    (E.name Schedule, ends);
    (E.name Venue, venue);
    (L.name Line1, "1 Church Lane");
    (L.name Line2, "");
    (L.name City, "Cambridge");
    (L.name Country, "United Kingdom");
    (L.name PostCode, "CB1 1AA");
    (E.name Description, description);
  ]

let question prompt kind options =
  [
    (N.prompt, prompt);
    (N.kind, W.Question.Kind.codec.encode kind);
    (N.options, String.concat "\n" options);
  ]

type person = {
  fields : (string * string) list;
  diet : string;
  allergies : string list;
}

let guest ?(diet = "No restrictions") ?(allergies = []) name =
  let first, last = Scanf.sscanf name "%s %[^\n]" (fun f l -> (f, l)) in
  {
    fields =
      [
        (G.name FirstName, first);
        (G.name LastName, last);
        (G.name Email, String.lowercase_ascii first ^ "@example.com");
        (G.name Mobile, "");
      ];
    diet;
    allergies;
  }

let preferences questions (g : _ D.Guest.guest) m =
  let fields =
    List.concat_map
      (fun (D.Question.Question q) ->
        List.map
          (fun v -> (W.Rsvp.answer_name g.id q.id, v))
          (match q.kind with
          | One _ -> [ m.diet ]
          | Many _ -> m.allergies
          | Free -> []))
      questions
  in
  W.Common.Decode.all (List.map (W.Rsvp.answer fields g.id) questions)

type plan = {
  name : string;
  seats : int;
  people : person list;
  evening_only : bool;
  replies : bool;
}

let household ?(evening_only = false) ?(replies = true) ?seats name people =
  {
    name;
    seats = Option.value ~default:(List.length people) seats;
    people;
    evening_only;
    replies;
  }

let plans =
  [
    household "The Lovelaces"
      [ guest "Ada Lovelace" ~allergies:[ "Peanuts" ]; guest "William King" ]
      ~replies:false;
    household "" [ guest "Grace Hopper" ~diet:"Vegetarian" ];
    household "The Turings" ~seats:3
      [ guest "Alan Turing"; guest "Joan Clarke" ~diet:"Pescatarian" ];
    household "" [ guest "Barbara Liskov" ~allergies:[ "Milk"; "Eggs" ] ];
    household "The Dijkstras"
      [ guest "Edsger Dijkstra"; guest "Ria Debets" ~diet:"Vegan" ];
    household "" [ guest "Frances Allen" ];
    household "The Milners" ~seats:4
      [
        guest "Robin Milner";
        guest "Lucy Milner";
        guest "Barnaby Milner" ~allergies:[ "Gluten" ];
      ];
    household ""
      [ guest "Margaret Hamilton" ~diet:"Vegetarian" ]
      ~evening_only:true;
    household "" [ guest "Tony Hoare" ];
    household "The Perlmans" [ guest "Radia Perlman"; guest "Sam Perlman" ];
    household ""
      [ guest "Philip Wadler" ~allergies:[ "Sesame" ] ]
      ~replies:false;
    household "" [ guest "Xavier Leroy" ~diet:"Pescatarian" ];
  ]

let pick i l = List.nth l (i mod List.length l)

let answer i (D.Question.Question q) =
  let os = List.map D.Text.to_string (D.Question.options q.kind) in
  match q.kind with
  | One _ -> [ pick i os ]
  | Many _ -> List.filteri (fun j _ -> (i + j) mod 3 <> 0) os
  | Free -> pick i [ [ "September by Earth, Wind & Fire" ]; []; [] ]

let reply i (h : D.Household.t) forms =
  Proof.Lists.to_list h.guests
  |> List.concat_map (fun (g : _ D.Guest.guest) ->
      let n = D.Guest.id_to_int g.id + i in
      h.invited
      |> List.concat_map (fun e ->
          let coming = n mod 5 <> 3 in
          (W.Rsvp.status_name g.id e, if coming then "coming" else "not_coming")
          ::
          (if coming then
             D.Form.asked_at e forms
             |> List.concat_map (fun q ->
                 List.map
                   (fun v -> (W.Rsvp.answer_name g.id (D.Question.id q), v))
                   (answer n q))
           else [])))

let seed db =
  let* page = Db.Household.Repo.page ~db Core.Common.Listing.default in
  if page.total > 0 then
    Lwt_result.fail
      (Error.Conflict "database already has guests; delete it to reseed")
  else
    let add fields =
      Lwt_result.bind (parse W.Event.decode fields) (Db.Event.Repo.insert ~db)
    in
    let* ceremony =
      add
        (event "Ceremony"
           ("2027-06-05T13:00", "2027-06-05T14:00")
           "St Mary's Church" "Please arrive by 12:45.")
    in
    let* reception =
      add
        (event "Reception"
           ("2027-06-05T16:00", "2027-06-05T23:30")
           "The Old Granary" "Dinner, speeches and dancing.")
    in
    let form title =
      Lwt_result.bind
        (parse
           (W.Form.decode ~owner:(Event reception))
           [ (W.Form.Model.name Title, title) ])
        (Db.Form.Repo.insert ~db)
    in
    let* travel = form "Travel" in
    let* dinner = form "Dinner" in
    let ask form fields =
      Lwt_result.bind
        (parse W.Question.decode fields)
        (Db.Question.Repo.insert ~db form)
    in
    let* _ =
      ask travel
        (question "Would you like a seat on the coach from the church?" One
           [ "Yes"; "No" ])
    in
    let* _ =
      ask dinner
        (question "Main course" One
           [ "Beef wellington"; "Wild mushroom risotto"; "Sea bass" ])
    in
    let* _ =
      ask dinner
        (question "Which drinks would you enjoy?" Many
           [ "Wine"; "Beer"; "Cocktails"; "Soft drinks" ])
    in
    let* _ = ask dinner (question "Any song requests?" Free []) in
    let* forms = Db.Form.Repo.all ~db in
    plans
    |> List.mapi (fun i p -> (i, p))
    |> each (fun (i, p) ->
        let* founder = parse W.Guest.decode (List.hd p.people).fields in
        let* id = Db.Household.Repo.create ~db founder in
        let* h = Db.Household.Repo.get ~db id in
        let* settings =
          parse W.Household.decode
            ([ (H.name Name, p.name); (H.name Seats, string_of_int p.seats) ]
            @ List.map (fun k -> (k, "")) W.Address.Model.names)
        in
        let* h = lift (D.Household.update h settings) in
        let* () = Db.Household.Repo.update ~db h in
        let* () =
          each
            (fun m ->
              let* g = parse W.Guest.decode m.fields in
              let* h = Db.Household.Repo.get ~db id in
              let* j = lift (D.Household.join h g) in
              let* _ = Db.Household.Repo.join ~db j in
              Lwt_result.return ())
            (List.tl p.people)
        in
        let* profile = Db.Profile.questions ~db in
        let* h = Db.Household.Repo.get ~db id in
        let* () =
          each
            (fun ((g : _ D.Guest.guest), m) ->
              let* answers = parse (preferences profile g) m in
              Db.Profile.save ~db g.id answers)
            (List.combine (Proof.Lists.to_list h.guests) p.people)
        in
        let* () =
          Db.Invitation.Repo.set ~db id
            (if p.evening_only then [ reception ] else [ ceremony; reception ])
        in
        if not p.replies then Lwt_result.return ()
        else
          let* h = Db.Household.Repo.get ~db id in
          let* asked = Db.Form.Repo.of_household ~db id in
          let* sub = parse (W.Rsvp.decode h asked) (reply i h forms) in
          Db.Response.Repo.submit ~db sub)

let () =
  let uri = Migrate.uri () in
  match
    Lwt_main.run
      (let* db =
         Migrate.connect uri |> Lwt_result.map_error (fun e -> Error.Backend e)
       in
       seed db)
  with
  | Ok () -> print_endline ("seeded " ^ uri)
  | Error e ->
      prerr_endline (Error.to_string e);
      exit 1
