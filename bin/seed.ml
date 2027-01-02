open Persistence.Sqlite3
module Error = Port.Error
open Lwt_result.Syntax

let rec each f = function
  | [] -> Lwt_result.return ()
  | x :: xs ->
      let* () = f x in
      each f xs

let parse decode fields =
  Lwt.return
    (decode fields
    |> Result.map_error (fun es ->
        Error.Backend (Encoding.Error.errors_to_string es)))

let lift = function
  | Some v -> Lwt_result.return v
  | None -> Lwt_result.fail (Error.Conflict "seed data breaks an invariant")

let event title (starts, ends) venue description =
  [
    (Wire.Event.Model.name Title, title);
    (Wire.Event.Model.name Schedule, starts);
    (Wire.Event.Model.name Schedule, ends);
    (Wire.Event.Model.name Venue, venue);
    (Wire.Address.Model.name Line1, "1 Church Lane");
    (Wire.Address.Model.name Line2, "");
    (Wire.Address.Model.name City, "Cambridge");
    (Wire.Address.Model.name Country, "United Kingdom");
    (Wire.Address.Model.name PostCode, "CB1 1AA");
    (Wire.Event.Model.name Description, description);
  ]

let question prompt kind options =
  [
    (Wire.Form.Question.Name.prompt, prompt);
    (Wire.Form.Question.Name.kind, Wire.Form.Question.Kind.codec.encode kind);
  ]
  @ List.concat_map
      (fun o ->
        [
          (Wire.Form.Question.Name.choice, "");
          (Wire.Form.Question.Name.options, o);
        ])
      options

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
        (Wire.User.Model.name FirstName, first);
        (Wire.User.Model.name LastName, last);
        ( Wire.User.Model.name Email,
          String.lowercase_ascii first ^ "@example.com" );
        (Wire.User.Model.name Mobile, "");
        ( Wire.User.Model.name Language,
          Wire.Localised.language_codec.encode language );
      ];
    diet;
    allergies;
  }

let keyed kind keys =
  List.filter_map
    (fun (c : _ Domain.Form.Choice.t) ->
      Option.map
        (fun _ -> Wire.Form.Question.choice_codec.encode c.id)
        (List.find_opt (fun k -> c.key = Some k) keys))
    (Domain.Form.Question.choices kind)

let preferences questions (g : Domain.User.t) m =
  let fields =
    List.concat_map
      (fun (Domain.Form.Question.Question q) ->
        List.map
          (fun v -> (Wire.Form.Answer.name g.id q.id, v))
          (match q.kind with
          | One _ -> keyed q.kind [ m.diet ]
          | Many _ -> keyed q.kind m.allergies
          | Free | Photos -> []))
      questions
  in
  Encoding.Decode.all (List.map (Wire.Form.Answer.decode fields g.id) questions)

type plan = {
  name : string;
  people : person list;
  evening_only : bool;
  replies : bool;
}

let household ?(evening_only = false) ?(replies = true) name people =
  { name; people; evening_only; replies }

let plans =
  [
    household "The Lovelaces"
      [ user "Ada Lovelace" ~allergies:[ "peanuts" ]; user "William King" ]
      ~replies:false;
    household "" [ user "Grace Hopper" ~diet:"vegetarian" ~language:It ];
    household "The Turings"
      [ user "Alan Turing"; user "Joan Clarke" ~diet:"pescatarian" ];
    household "" [ user "Barbara Liskov" ~allergies:[ "milk"; "eggs" ] ];
    household "The Dijkstras"
      [ user "Edsger Dijkstra"; user "Ria Debets" ~diet:"vegan" ];
    household "" [ user "Frances Allen" ];
    household "The Milners"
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

let rec texts ~db status (args : Encoding.Listing.args) =
  let* page = Repo.Texts.list ~db status args in
  match page.items with
  | [] -> Lwt_result.return []
  | items ->
      let+ rest =
        texts ~db status
          {
            args with
            off =
              Encoding.Listing.Offset.clamp
                (Encoding.Listing.Offset.to_int args.off + List.length items);
          }
      in
      items @ rest

let answer i (Domain.Form.Question.Question q) =
  let os =
    List.map
      (fun (c : _ Domain.Form.Choice.t) ->
        Wire.Form.Question.choice_codec.encode c.id)
      (Domain.Form.Question.choices q.kind)
  in
  match q.kind with
  | One _ -> [ pick i os ]
  | Many _ -> List.filteri (fun j _ -> (i + j) mod 3 <> 0) os
  | Free -> pick i [ [ "September by Earth, Wind & Fire" ]; []; [] ]
  | Photos -> []

let reply i events =
  List.map (fun (r : Domain.Event.user) -> (r.event, r.user.id)) events
  |> List.concat_map (fun ((e : _ Domain.Event.t), u) ->
      let n = Domain.User.Id.to_int u + i in
      let coming = n mod 5 <> 3 in
      ( Wire.Event.response_name u e.id,
        if coming then "accepted" else "declined" )
      ::
      (if coming then
         Domain.Form.questions e.forms
         |> List.concat_map (fun q ->
             List.map
               (fun v ->
                 (Wire.Form.Answer.name u (Domain.Form.Question.id q), v))
               (answer n q))
       else []))

let seed db =
  let* page =
    Repo.Households.list ~db Domain.Household.everyone Encoding.Listing.default
  in
  if page.total > 0 then
    Lwt_result.fail
      (Error.Conflict "database already has guests; delete it to reseed")
  else
    let add fields =
      Lwt_result.bind
        (parse (Wire.Event.decode Language.En_gb) fields)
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
           (Wire.Form.decode Language.En_gb (Event reception))
           [ (Wire.Form.Model.name Title, title) ])
        (Repo.Forms.insert ~db)
    in
    let* travel = form "Travel" in
    let* dinner = form "Dinner" in
    let ask form fields =
      Lwt_result.bind
        (parse (Wire.Form.Question.decode Language.En_gb) fields)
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
    let* texts =
      texts ~db Untranslated
        { off = Encoding.Listing.Offset.min; lim = Encoding.Listing.Limit.max }
    in
    let* () =
      each
        (fun (t : (_, _) Domain.Localised.text) ->
          Option.fold ~none:(Lwt_result.return ())
            ~some:(fun it ->
              let* it = lift (Domain.Text.parse it) in
              Repo.Texts.update ~db
                {
                  t with
                  text = Domain.Localised.translate Language.It it t.text;
                })
            (List.assoc_opt (Domain.Text.to_string (snd t.text.source)) italian))
        texts
    in
    let* forms = Repo.Forms.list ~db in
    let* () =
      plans
      |> List.mapi (fun i p -> (i, p))
      |> each (fun (i, p) ->
          let* founder = parse Wire.User.decode (List.hd p.people).fields in
          let* id = Repo.Households.insert ~db founder in
          let* h = Repo.Households.get ~db id in
          let* settings =
            parse Wire.Household.decode
              ((Wire.Household.Model.name Name, p.name)
              :: List.map (fun k -> (k, "")) Wire.Address.Model.names)
          in
          let h = Domain.Household.update h settings in
          let* () = Repo.Households.update ~db h in
          let* () =
            each
              (fun m ->
                let* g = parse Wire.User.decode m.fields in
                Lwt_result.map ignore
                  (Repo.Households.join ~db (Domain.Household.join h g) []))
              (List.tl p.people)
          in
          let* profile =
            Lwt_result.map Domain.Form.questions (Repo.Forms.profile ~db)
          in
          let* h = Repo.Households.get ~db id in
          let* () =
            each
              (fun ((g : Domain.User.t), m) ->
                let* answers = parse (preferences profile g) m in
                Repo.Answers.save_profile ~db g.id answers)
              (List.combine (Proof.Lists.to_list h.users) p.people)
          in
          let users =
            List.map
              (fun (u : Domain.User.t) -> u.id)
              (Proof.Lists.to_list h.users)
          in
          let* () =
            Port.each
              (Repo.Event_users.insert ~db users)
              (if p.evening_only then [ reception ] else [ ceremony; reception ])
          in
          if not p.replies then Lwt_result.return ()
          else
            let* events = Repo.Event_users.of_users ~db users in
            let* replies, answers =
              parse (Wire.Event.responses events) (reply i events)
            in
            Repo.Event_users.update ~db replies answers)
    in
    let* couple = Repo.Households.get ~db (Domain.Household.Id.of_int 1) in
    let* () =
      each
        (fun (u : Domain.User.t) -> Repo.User.promote ~db u.id)
        (Proof.Lists.to_list couple.users)
    in
    let* households = Repo.Households.all ~db in
    each
      (fun (h : Domain.Household.t) ->
        let users =
          List.map
            (fun (u : Domain.User.t) -> u.id)
            (Proof.Lists.to_list h.users)
        in
        let* link = lift (Domain.Auth.make h ~links:[] users) in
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
       let* () = Rsvp.Builtin.ensure db in
       seed db)
  with
  | Ok () ->
      print_endline ("seeded " ^ Uri.to_string config.db);
      let sign_in n = Handler.Common.sign_in config (Domain.Auth.Id.of_int n) in
      print_endline ("sign in as an admin: " ^ sign_in 1);
      print_endline ("sign in as a guest:  " ^ sign_in 2);
      print_endline ("sign in as a guest who hasn't replied: " ^ sign_in 10)
  | Error e ->
      prerr_endline (Error.to_string e);
      exit 1
