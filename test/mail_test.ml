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
  match Mail.member "attachments" (Yojson.Safe.from_string body) with
  | `List [ a ] ->
      Option.map Base64.decode_exn
        (List.nth_opt (Mail.strings (Mail.member "content" a)) 0)
  | _ -> None

let suite =
  suite "Platform.Mail"
    [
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
