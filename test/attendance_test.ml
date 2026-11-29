open Harness
module Lists = Rsvp.Platform.Proof.Lists
open Rsvp.Domain
module G = QCheck2.Gen

let replies =
  let open G in
  let* h = Gen.invited [ Event.Id 1 ] in
  let+ statuses =
    flatten_list
      (List.map
         (fun _ -> oneof_list [ None; Some Rsvp.Coming; Some Rsvp.NotComing ])
         (Lists.to_list h.users))
  in
  let responses =
    List.concat
      (List.map2
         (fun (u : _ User.user) status ->
           Option.fold ~none:[]
             ~some:(fun status ->
               [ ({ user = u.id; event = Event.Id 1; status } : Rsvp.response) ])
             status)
         (Lists.to_list h.users) statuses)
  in
  ([ h ], responses)

let suite =
  suite "Domain.Attendance"
    [
      property "a profile form asks everyone" replies (fun (hs, rs) ->
          List.length (Attendance.asked hs rs Profile)
          = List.length (Attendance.everyone hs));
      property "an event's form asks exactly the people coming" replies
        (fun (hs, rs) ->
          let asked = Attendance.asked hs rs (Event (Event.Id 1)) in
          List.for_all
            (fun (a : Attendance.attendee) -> a.status = Some Coming)
            asked
          && List.length asked
             = List.length
                 (List.filter (fun (r : Rsvp.response) -> r.status = Coming) rs));
      property "the tally counts every invited person once" replies
        (fun (hs, rs) ->
          let attendees = Attendance.invited hs rs (Event.Id 1) in
          List.fold_left ( + ) 0 (List.map snd (Attendance.tally attendees))
          = List.length attendees);
      property "an audience's answers come only from that audience" replies
        (fun (hs, rs) ->
          let coming = Attendance.asked hs rs (Event (Event.Id 1)) in
          let q =
            Question.with_id (Question.Id 1)
              (Question.make (Option.get (Text.parse "Song?")) Free)
          in
          let answer (u : _ User.user) =
            Answer.Answer
              {
                user = u.id;
                question = Question.id q;
                kind = Free;
                value = Text.parse "Hey Jude";
              }
          in
          let all = List.map answer (Lists.to_list (List.hd hs).users) in
          List.for_all
            (fun a ->
              List.exists
                (fun (c : Attendance.attendee) -> c.user.id = Answer.user a)
                coming)
            (Attendance.answers coming all));
      property "among keeps exactly the attendees named, in order" replies
        (fun (hs, rs) ->
          let everyone = Attendance.invited hs rs (Event.Id 1) in
          let some =
            List.filteri
              (fun i _ -> i mod 2 = 0)
              (List.map (fun (a : Attendance.attendee) -> a.user.id) everyone)
          in
          List.map
            (fun (a : Attendance.attendee) -> a.user.id)
            (Attendance.among some everyone)
          = some);
      property "an answer is found by its person and question, and only those"
        replies (fun (hs, _) ->
          let q n = Question.Id n in
          let answer (u : _ User.user) n =
            Answer.Answer
              {
                user = u.id;
                question = q n;
                kind = Free;
                value = Text.parse "Hi";
              }
          in
          let users = Lists.to_list (List.hd hs).users in
          let all =
            List.concat_map (fun u -> [ answer u 1; answer u 2 ]) users
          in
          List.for_all
            (fun (u : _ User.user) ->
              List.for_all
                (fun n ->
                  Option.map
                    (fun a -> (Answer.user a, Answer.question a))
                    (Answer.find u.id (q n) all)
                  = Some (u.id, q n))
                [ 1; 2 ]
              && Answer.find u.id (q 3) all = None)
            users);
    ]
