open Rsvp
open Persistence.Sqlite3
module Error = Platform.Service.Error
module W = Wire
module D = Domain
module E = W.Event.Model
module L = W.Address.Model
module G = W.User.Model
module H = W.Household.Model
module N = W.Form.Question.Name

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
        Error.Backend (Platform.Encoding.Error.errors_to_string es)))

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
    (N.kind, W.Form.Question.Kind.codec.encode kind);
    (N.options, String.concat "\n" options);
  ]

type person = {
  fields : (string * string) list;
  diet : string;
  allergies : string list;
}

let user ?(diet = "none") ?(allergies = []) ?(language = Language.En_gb) name =
  let first, last = Scanf.sscanf name "%s %[^\n]" (fun f l -> (f, l)) in
  {
    fields =
      [
        (G.name FirstName, first);
        (G.name LastName, last);
        (G.name Email, String.lowercase_ascii first ^ "@example.com");
        (G.name Mobile, "");
        (G.name Language, W.Localised.language.encode language);
      ];
    diet;
    allergies;
  }

let keyed kind keys =
  List.filter_map
    (fun (c : _ D.Form.Choice.t) ->
      Option.map
        (fun _ -> W.Form.Question.choice_codec.encode c.id)
        (List.find_opt (fun k -> c.key = Some k) keys))
    (D.Form.Question.choices kind)

let preferences questions (g : _ D.User.t) m =
  let fields =
    List.concat_map
      (fun (D.Form.Question.Question q) ->
        List.map
          (fun v -> (W.Form.Answer.name g.id q.id, v))
          (match q.kind with
          | One _ -> keyed q.kind [ m.diet ]
          | Many _ -> keyed q.kind m.allergies
          | Free -> []))
      questions
  in
  Platform.Encoding.Decode.all
    (List.map (W.Form.Answer.decode fields g.id) questions)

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
      [ user "Ada Lovelace" ~allergies:[ "peanuts" ]; user "William King" ]
      ~replies:false;
    household "" [ user "Grace Hopper" ~diet:"vegetarian" ~language:It ];
    household "The Turings" ~seats:3
      [ user "Alan Turing"; user "Joan Clarke" ~diet:"pescatarian" ];
    household "" [ user "Barbara Liskov" ~allergies:[ "milk"; "eggs" ] ];
    household "The Dijkstras"
      [ user "Edsger Dijkstra"; user "Ria Debets" ~diet:"vegan" ];
    household "" [ user "Frances Allen" ];
    household "The Milners" ~seats:4
      [
        user "Robin Milner";
        user "Lucy Milner";
        user "Barnaby Milner" ~allergies:[ "gluten" ];
      ];
    household ""
      [ user "Margaret Hamilton" ~diet:"vegetarian" ]
      ~evening_only:true;
    household "" [ user "Tony Hoare" ];
    household "The Perlmans"
      [ user "Radia Perlman"; user "Sam Perlman" ]
      ~replies:false;
    household "" [ user "Philip Wadler" ~allergies:[ "sesame" ] ] ~replies:false;
    household "" [ user "Xavier Leroy" ~diet:"pescatarian" ];
  ]

let italian =
  [
    ("Ceremony", "Cerimonia");
    ("Please arrive by 12:45.", "Vi preghiamo di arrivare entro le 12:45.");
    ( "Would you like a seat on the coach from the church?",
      "Vuoi un posto sul pullman dalla chiesa?" );
    ("Yes", "Sì");
    ("No", "No");
  ]

let pick i l = List.nth l (i mod List.length l)

let answer i (D.Form.Question.Question q) =
  let os =
    List.map
      (fun (c : _ D.Form.Choice.t) -> W.Form.Question.choice_codec.encode c.id)
      (D.Form.Question.choices q.kind)
  in
  match q.kind with
  | One _ -> [ pick i os ]
  | Many _ -> List.filteri (fun j _ -> (i + j) mod 3 <> 0) os
  | Free -> pick i [ [ "September by Earth, Wind & Fire" ]; []; [] ]

let reply i events =
  List.map (fun (r : D.Event.user) -> (r.event, r.user.id)) events
  |> List.concat_map (fun ((e : _ D.Event.t), u) ->
      let n = D.User.id_to_int u + i in
      let coming = n mod 5 <> 3 in
      (W.Event.response_name u e.id, if coming then "accepted" else "declined")
      ::
      (if coming then
         D.Form.questions e.forms
         |> List.concat_map (fun q ->
             List.map
               (fun v -> (W.Form.Answer.name u (D.Form.Question.id q), v))
               (answer n q))
       else []))

let seed db =
  let* page = Repo.Households.page ~db Platform.Service.Listing.default in
  if page.total > 0 then
    Lwt_result.fail
      (Error.Conflict "database already has guests; delete it to reseed")
  else
    let add fields =
      Lwt_result.bind
        (parse (W.Event.decode Language.En_gb) fields)
        (Repo.Events.insert ~db)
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
           (W.Form.decode Language.En_gb)
           [ (W.Form.Model.name Title, title) ])
        (Repo.Forms.insert ~db (Some reception))
    in
    let* travel = form "Travel" in
    let* dinner = form "Dinner" in
    let ask form fields =
      Lwt_result.bind
        (parse (W.Form.Question.decode Language.En_gb) fields)
        (Repo.Questions.insert ~db form)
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
    let* texts = Repo.Texts.list ~db in
    let* () =
      each
        (fun (id, (t : _ D.Localised.t)) ->
          Option.fold ~none:(Lwt_result.return ())
            ~some:(fun it ->
              let* it = lift (D.Text.parse it) in
              Repo.Texts.update ~db id (D.Localised.translate Language.It it t))
            (List.assoc_opt (D.Text.to_string (snd t.source)) italian))
        texts
    in
    let* forms = Repo.Forms.list ~db in
    let* () =
      plans
      |> List.mapi (fun i p -> (i, p))
      |> each (fun (i, p) ->
          let* founder = parse W.User.decode (List.hd p.people).fields in
          let* id = Repo.Households.create ~db founder in
          let* h = Repo.Households.get ~db id in
          let* settings =
            parse W.Household.decode
              ([ (H.name Name, p.name); (H.name Seats, string_of_int p.seats) ]
              @ List.map (fun k -> (k, "")) W.Address.Model.names)
          in
          let* h = lift (D.Household.update h settings) in
          let* () = Repo.Households.update ~db h in
          let* () =
            each
              (fun m ->
                let* g = parse W.User.decode m.fields in
                let* h = Repo.Households.get ~db id in
                let* j = lift (D.Household.join h g) in
                let* _ = Repo.Households.join ~db j [] in
                Lwt_result.return ())
              (List.tl p.people)
          in
          let* profile =
            Lwt_result.map D.Form.questions (Repo.Forms.profile ~db)
          in
          let* h = Repo.Households.get ~db id in
          let* () =
            each
              (fun ((g : _ D.User.t), m) ->
                let* answers = parse (preferences profile g) m in
                Repo.Answers.save_profile ~db g.id answers)
              (List.combine (Platform.Proof.Lists.to_list h.users) p.people)
          in
          let users =
            List.map
              (fun (u : _ D.User.t) -> u.id)
              (Platform.Proof.Lists.to_list h.users)
          in
          let* () =
            Repo.Event_users.replace ~db users
              (if p.evening_only then [ reception ] else [ ceremony; reception ])
          in
          if not p.replies then Lwt_result.return ()
          else
            let* events = Repo.Event_users.of_users ~db users in
            let* replies, answers =
              parse (W.Event.responses events) (reply i events)
            in
            Repo.Event_users.update ~db replies answers)
    in
    let* couple = Repo.Households.get ~db (D.Household.Id 1) in
    let* () =
      each
        (fun (u : _ D.User.t) -> Repo.User.promote ~db u.id)
        (Platform.Proof.Lists.to_list couple.users)
    in
    let* households = Repo.Households.list ~db in
    each
      (fun (h : D.Household.t) ->
        let users =
          List.map
            (fun (u : _ D.User.t) -> u.id)
            (Platform.Proof.Lists.to_list h.users)
        in
        let* link = lift (D.Auth.make h ~links:[] users) in
        Lwt_result.map ignore (Repo.Links.insert ~db link))
      households

let () =
  let config = Config.local () in
  match
    Lwt_main.run
      (let* db =
         Migrate.connect config.db
         |> Lwt_result.map_error (fun e -> Error.Backend e)
       in
       seed db)
  with
  | Ok () ->
      print_endline ("seeded " ^ Uri.to_string config.db);
      let sign_in n = Handler.Common.sign_in config (D.Auth.Id n) in
      print_endline ("sign in as an admin: " ^ sign_in 1);
      print_endline ("sign in as a guest:  " ^ sign_in 2);
      print_endline ("sign in as a guest who hasn't replied: " ^ sign_in 10)
  | Error e ->
      prerr_endline (Error.to_string e);
      exit 1
