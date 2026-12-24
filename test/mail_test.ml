open Harness
module G = QCheck2.Gen
module Mail = Platform.Mail
module Email = Platform.Cloudflare.Email
module Api = Platform.Cloudflare.Api

let sent =
  {|{"success":true,"errors":[],"messages":[],"result":{"message_id":"m","delivered":["a@example.com"],"permanent_bounces":[],"queued":[],"suppressed_recipients":[]}}|}

let bounced =
  {|{"success":true,"errors":[],"messages":[],"result":{"message_id":"m","delivered":[],"permanent_bounces":["a@example.com"],"queued":[],"suppressed_recipients":[]}}|}

let refused =
  {|{"success":false,"errors":[{"code":10001,"message":"email.sending.error.invalid_request_schema"}],"messages":[],"result":null}|}

let config : Email.config =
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
    attachments =
      [
        {
          name = "calendar.ics";
          kind = "text/calendar";
          content;
          disposition = Attached;
        };
      ];
  }

let attached body =
  match Api.member "attachments" (Yojson.Safe.from_string body) with
  | `List [ a ] ->
      Option.map Base64.decode_exn
        (List.nth_opt (Api.strings (Api.member "content" a)) 0)
  | _ -> None

let url = "https://wedding.example/auth/1-0123456789abcdef0123456789abcdef"
let onward = function None -> url | Some p -> url ^ "?to=" ^ Path.to_string p

let link (h : Domain.Household.t) =
  Domain.Auth.with_id (Domain.Auth.Id.of_int 1)
    (Option.get
       (Domain.Auth.make h ~links:[]
          (List.map
             (fun (u : Domain.User.t) -> u.id)
             (Proof.Lists.to_list h.users))))

let origin = Uri.of_string "https://wedding.example"
let invited = Result.get_ok Rsvp.Builtin.Mails.invited
let replied = Result.get_ok Rsvp.Builtin.Mails.replied

let recipient (h : Domain.Household.t) email : Core.Mails.recipient =
  {
    user = h.users.head;
    email;
    link = link h;
    replies = { users = h.users; event_users = []; events = []; answers = [] };
    joined = [];
  }

let part = Gen.expr ~event:Gen.event_id ~form:Gen.form_id Gen.text

let compose ?(l = Lang.en_gb) ?(events = []) ?(forms = []) ?(photos = [])
    ?(albums = []) ?(fetched = []) r m =
  Page.Mail.compose l ~origin ~now:0. ~url:onward
    ~image:(fun p -> "cid:" ^ Page.Mail.cid p)
    ~available:{ events; forms; photos; albums }
    ~fetched r m

let suite =
  suite "Platform.Cloudflare.Email"
    [
      property
        "a sign-in email carries its link in both parts, in the guest's \
         language"
        G.(pair Gen.household Gen.email)
        (fun (h, email) ->
          let user = h.users.head in
          let l = Lang.get user.profile.language in
          let m = compose ~l (recipient h email) invited in
          m.subject = l.mail.invitation_subject
          && contains m.text url && contains m.html url
          && m.to_ = Domain.Contact.email_to_string email);
      property "an rsvp email attaches a calendar exactly when there are events"
        G.(triple Gen.household Gen.email Gen.event)
        (fun (h, email, e) ->
          let attached joined =
            List.map
              (fun (a : Mail.attachment) -> a.kind)
              (compose { (recipient h email) with joined } replied).attachments
          in
          attached [] = []
          && attached [ { e with id = Domain.Event.Id.of_int 1 } ]
             = [ Page.Calendar.media ]);
      property
        "an rsvp email shows each guest's reply, and carries its link in both \
         parts"
        G.(triple Gen.household Gen.email Gen.event)
        (fun (h, email, e) ->
          let l = Lang.en_gb in
          let rows =
            Proof.Lists.map
              (fun user ->
                Domain.Event.
                  {
                    user;
                    event = { e with id = Id.of_int 1 };
                    response = Some Accepted;
                  })
              h.users
          in
          let m =
            compose
              {
                (recipient h email) with
                replies =
                  {
                    users = h.users;
                    event_users = Proof.Lists.to_list rows;
                    events = [ rows ];
                    answers = [];
                  };
              }
              replied
          in
          contains m.text url && contains m.html url
          && List.for_all
               (fun u ->
                 contains m.text (Domain.User.full_name u)
                 && contains m.text l.reply.joyfully_accepts)
               (Proof.Lists.to_list h.users));
      property "a mail shows the events it names, and attaches each once"
        G.(triple Gen.household Gen.email Gen.event)
        (fun (h, email, e) ->
          let e = { e with id = Domain.Event.Id.of_int 1 } in
          let shown = Domain.Mail.Event e.id in
          let m =
            compose ~events:[ e ] (recipient h email)
              { invited with content = Col (Proof.Lists.make shown [ shown ]) }
          in
          contains m.text (Domain.Text.local Language.En_gb e.title)
          && List.length m.attachments = 1);
      property
        "a mail links each form it names through the guest's own sign-in, \
         landing on the form"
        G.(triple Gen.household Gen.email Gen.localised)
        (fun (h, email, title) ->
          let f : _ Domain.Form.t =
            {
              id = Domain.Form.Id.of_int 4;
              place = Alone;
              title;
              questions = [];
            }
          in
          let m =
            compose ~forms:[ f ] (recipient h email)
              {
                invited with
                content = Col (Proof.Lists.singleton (Domain.Mail.Form f.id));
              }
          in
          let link = onward (Some (Path.link Path.answers f.id)) in
          contains m.text link
          && contains m.text (Domain.Text.local Language.En_gb title));
      property
        "a mail shows its photos inline by content id and attaches the rest, \
         leaving out any it couldn't fetch"
        G.(triple Gen.household Gen.email (Gen.photo None))
        (fun (h, email, p) ->
          let shown = { p with id = Domain.Photo.Id.of_int 5 }
          and kept = { p with id = Domain.Photo.Id.of_int 6 }
          and lost = { p with id = Domain.Photo.Id.of_int 7 } in
          let m =
            compose ~photos:[ shown; kept; lost ]
              ~fetched:
                [
                  (Inline (Page.Mail.cid shown), shown, "inline bytes");
                  (Attached, kept, "attached bytes");
                ]
              (recipient h email)
              {
                invited with
                content =
                  Col
                    (Proof.Lists.make
                       (Domain.Mail.Photo (Inline, shown.id))
                       [ Photo (Attached, kept.id); Photo (Attached, lost.id) ]);
              }
          in
          let body = Platform.Cloudflare.Email.body config m in
          contains m.html ("src=\"cid:" ^ Page.Mail.cid shown ^ "\"")
          && List.map
               (fun (a : Mail.attachment) -> (a.content, a.disposition))
               m.attachments
             = [
                 ("inline bytes", Inline (Page.Mail.cid shown));
                 ("attached bytes", Attached);
               ]
          && contains body "\"content_id\":\"photo-5\""
          && contains body "\"disposition\":\"inline\"");
      property
        "a mail links an album through the guest's own sign-in, asking for \
         their photos only while it takes them, and not at all while hidden"
        G.(triple Gen.household Gen.email (Gen.album (return [])))
        (fun (h, email, a) ->
          let a = { a with id = Domain.Photo.Album.Id.of_int 3 } in
          let m =
            compose ~albums:[ a ] (recipient h email)
              {
                invited with
                content = Col (Proof.Lists.singleton (Domain.Mail.Album a.id));
              }
          in
          let title = Domain.Text.local Language.En_gb a.title in
          let link = onward (Some (Path.link Path.album_view a.id)) in
          match a.access with
          | Hidden -> not (contains m.text link)
          | Viewing ->
              contains m.text link
              && contains m.text (Lang.en_gb.mail.see_the_photos ~title)
          | Sharing ->
              contains m.text link
              && contains m.text (Lang.en_gb.mail.add_your_photos ~title));
      property "a part added to a mail can be removed, giving it back"
        G.(triple part (list_size (int_range 0 3) part) part)
        (fun (first, rest, added) ->
          let tree = Domain.Mail.Col (Proof.Lists.make first rest) in
          Option.bind
            (Domain.Mail.edit (Add ([], added)) tree)
            (Domain.Mail.edit (Remove [ 1 + List.length rest ]))
          = Some tree);
      property "a part moved down and back up gives the mail back"
        G.(triple part (list_size (int_range 1 3) part) nat)
        (fun (first, rest, n) ->
          let tree = Domain.Mail.Col (Proof.Lists.make first rest) in
          let i = n mod List.length rest in
          Option.bind
            (Domain.Mail.edit (Down [ i ]) tree)
            (Domain.Mail.edit (Up [ i + 1 ]))
          = Some tree);
      property "the only part of a row or column can't be removed" part
        (fun only ->
          Domain.Mail.edit (Remove [ 0 ]) (Col (Proof.Lists.singleton only))
          = None);
      property "saving a mail unchanged keeps its texts and their translations"
        G.(
          triple Gen.language Gen.localised
            (list_size (int_range 1 4) Gen.localised))
        (fun (language, subject, texts) ->
          let old : Domain.((Mail.id, Localised.id) Mail.t) =
            {
              id = Domain.Mail.Id.of_int 1;
              subject;
              content =
                Col
                  (Option.get
                     (Proof.Lists.of_list
                        (List.mapi
                           (fun i text ->
                             Domain.Mail.Text
                               ({
                                  id = Domain.Localised.Id.of_int (i + 1);
                                  text;
                                }
                                 : (_, _) Domain.Localised.text))
                           texts)));
            }
          in
          let posted : Domain.((Mail.draft, Localised.id option) Mail.t) =
            {
              id = ();
              subject =
                Domain.Localised.make language
                  (Domain.Localised.get language subject);
              content =
                Domain.Mail.map
                  (fun (t : (_, _) Domain.Localised.text) ->
                    ({
                       id = Some t.id;
                       text =
                         Domain.Localised.make language
                           (Domain.Localised.get language t.text);
                     }
                      : (_, _) Domain.Localised.text))
                  old.content;
            }
          in
          Domain.Mail.update language old posted
          = {
              old with
              content =
                Domain.Mail.map
                  (fun (t : (_, _) Domain.Localised.text) ->
                    { t with id = Some t.id })
                  old.content;
            });
      case
        "an audience picks the guests it names, leaving out those who've had \
         the mail" (fun () ->
          let e =
            { (G.generate1 Gen.event) with id = Domain.Event.Id.of_int 1 }
          in
          let user i = Gen.with_id i (G.generate1 Gen.profile) in
          let a, b, c = (user 1, user 2, user 3) in
          let row (u : Domain.User.t) response : Domain.Event.user =
            { user = u; event = e; response }
          in
          let f : _ Domain.Form.t =
            {
              id = Domain.Form.Id.of_int 1;
              place = Event e.id;
              title = Gen.english (Option.get (Domain.Text.parse "Songs"));
              questions = [];
            }
          in
          let alone = { f with id = Domain.Form.Id.of_int 2; place = Alone } in
          let answers =
            [
              Domain.Form.Answer.Answer
                {
                  user = c.id;
                  question = Domain.Form.Question.Id.of_int 1;
                  kind = Free;
                  value = None;
                };
            ]
          in
          let chosen audience received =
            Domain.Mail.chosen audience ~received [ a.id; b.id; c.id ]
              [ row a (Some Accepted); row b (Some Declined); row c None ]
          in
          Check.all
            [
              Check.equal ~expected:[ a.id; c.id ] (chosen Everyone [ b.id ]);
              Check.equal ~expected:[ a.id; b.id ]
                (chosen (Invitees e.id) [ c.id ]);
              Check.equal ~expected:[ a.id ]
                (chosen (Responded (e.id, Accepted)) []);
              Check.equal ~expected:[ c.id ] (chosen (Unreplied e.id) []);
              Check.equal ~expected:[ a.id ]
                (chosen (Unanswered (f, answers)) []);
              Check.equal ~expected:[ a.id; b.id ]
                (chosen (Unanswered (alone, answers)) []);
            ]);
      property "a sender round-trips through its Name <address> form"
        G.(pair Gen.text_string Gen.email_string)
        (fun (name, address) ->
          let s : Email.sender = { name; address } in
          Email.sender.decode (Email.sender.encode s) = Ok s);
      case "a sender needs a name and an address in angle brackets" (fun () ->
          Check.all
            (List.map
               (fun v -> Check.error (Email.sender.decode v))
               [ "rsvp@wedding.example"; "<rsvp@wedding.example>"; "Us <a" ]));
      case "a send succeeds exactly when it is accepted and nobody bounced"
        (fun () ->
          Check.all
            [
              Check.equal ~expected:(Ok ()) (Email.reply 200 sent);
              Check.error (Email.reply 200 bounced);
              Check.equal
                ~expected:
                  (Error "400; email.sending.error.invalid_request_schema")
                (Email.reply 400 refused);
              Check.error (Email.reply 502 "<html>bad gateway</html>");
            ]);
      property "an attachment survives the request body" G.string
        (fun content ->
          attached (Email.body config (message content)) = Some content);
    ]
