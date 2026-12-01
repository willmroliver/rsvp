open Harness
open Rsvp
module G = QCheck2.Gen
module Mail = Platform.Mail

let sent =
  {|{"success":true,"errors":[],"messages":[],"result":{"message_id":"m","delivered":["a@example.com"],"permanent_bounces":[],"queued":[],"suppressed_recipients":[]}}|}

let bounced =
  {|{"success":true,"errors":[],"messages":[],"result":{"message_id":"m","delivered":[],"permanent_bounces":["a@example.com"],"queued":[],"suppressed_recipients":[]}}|}

let refused =
  {|{"success":false,"errors":[{"code":10001,"message":"email.sending.error.invalid_request_schema"}],"messages":[],"result":null}|}

let config : Mail.config =
  {
    account = "a";
    token = "t";
    from = { name = "Will & Ari"; address = "rsvp@wedding.example" };
    reply_to = "us@example.com";
  }

let message content : Mail.t =
  {
    to_ = "a@example.com";
    subject = "s";
    html = "<p>h</p>";
    text = "h";
    attachments = [ { name = "calendar.ics"; kind = "text/calendar"; content } ];
  }

let attached body =
  match
    Platform.Cloudflare.member "attachments" (Yojson.Safe.from_string body)
  with
  | `List [ a ] ->
      Option.map Base64.decode_exn
        (List.nth_opt
           (Platform.Cloudflare.strings
              (Platform.Cloudflare.member "content" a))
           0)
  | _ -> None

let contains s part =
  let n = String.length part in
  let rec at i =
    i + n <= String.length s && (String.sub s i n = part || at (i + 1))
  in
  at 0

let url = "https://wedding.example/auth/1-0123456789abcdef0123456789abcdef"

let link (h : Domain.Household.t) =
  Domain.Auth.with_id (Domain.Auth.Id 1)
    (Option.get
       (Domain.Auth.make h ~links:[]
          (List.map
             (fun (u : _ Domain.User.t) -> u.id)
             (Platform.Proof.Lists.to_list h.users))))

let suite =
  suite "Platform.Mail"
    [
      property
        "a sign-in email carries its link in both parts, in the guest's \
         language"
        G.(pair Gen.household Gen.email)
        (fun (h, email) ->
          let user = h.users.head in
          let l = Lang.get user.language in
          let m = Page.Mail.sign_in l ~url (link h) user email in
          m.subject = l.mail.sign_in_subject
          && contains m.text url && contains m.html url
          && m.to_ = Domain.Contact.email_to_string email);
      property "an rsvp email attaches a calendar exactly when there are events"
        G.(triple Gen.household Gen.email Gen.event)
        (fun (h, email, e) ->
          let attached events =
            List.map
              (fun (a : Mail.attachment) -> a.kind)
              (Page.Mail.rsvp Lang.en_gb ~url
                 ~origin:(Uri.of_string "https://wedding.example")
                 ~now:0. h.users.head email
                 {
                   users = h.users;
                   event_users = [];
                   events = [];
                   answers = [];
                 }
                 events)
                .attachments
          in
          attached [] = []
          && attached [ { e with id = Domain.Event.Id 1 } ]
             = [ Page.Calendar.media ]);
      property
        "an rsvp email shows each guest's reply, and carries its link in both \
         parts"
        G.(triple Gen.household Gen.email Gen.event)
        (fun (h, email, e) ->
          let l = Lang.en_gb in
          let rows =
            Platform.Proof.Lists.map
              (fun user ->
                Domain.Event.
                  {
                    user;
                    event = { e with id = Id 1 };
                    response = Some Accepted;
                  })
              h.users
          in
          let m =
            Page.Mail.rsvp l ~url
              ~origin:(Uri.of_string "https://wedding.example")
              ~now:0. h.users.head email
              {
                users = h.users;
                event_users = Platform.Proof.Lists.to_list rows;
                events = [ rows ];
                answers = [];
              }
              []
          in
          contains m.text url && contains m.html url
          && List.for_all
               (fun u ->
                 contains m.text (Domain.User.full_name u)
                 && contains m.text l.reply.accepted)
               (Platform.Proof.Lists.to_list h.users));
      property "a sender round-trips through its Name <address> form"
        G.(pair Gen.text_string Gen.email_string)
        (fun (name, address) ->
          let s : Mail.sender = { name; address } in
          Mail.sender.decode (Mail.sender.encode s) = Ok s);
      case "a sender needs a name and an address in angle brackets" (fun () ->
          Check.all
            (List.map
               (fun v -> Check.error (Mail.sender.decode v))
               [ "rsvp@wedding.example"; "<rsvp@wedding.example>"; "Us <a" ]));
      case "a send succeeds exactly when it is accepted and nobody bounced"
        (fun () ->
          Check.all
            [
              Check.equal ~expected:(Ok ()) (Mail.reply 200 sent);
              Check.error (Mail.reply 200 bounced);
              Check.equal
                ~expected:
                  (Error "400; email.sending.error.invalid_request_schema")
                (Mail.reply 400 refused);
              Check.error (Mail.reply 502 "<html>bad gateway</html>");
            ]);
      property "an attachment survives the request body" G.string
        (fun content ->
          attached (Mail.body config (message content)) = Some content);
    ]
