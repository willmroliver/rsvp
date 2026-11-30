type attachment = { name : string; kind : string; content : string }

type t = {
  to_ : string;
  subject : string;
  html : string;
  text : string;
  attachments : attachment list;
}

type sender = { name : string; address : string }

type config = {
  account : string;
  token : string;
  from : sender;
  reply_to : string;
}

let sender =
  Encoding.Codec.
    {
      encode = (fun s -> s.name ^ " <" ^ s.address ^ ">");
      decode =
        (fun v ->
          match (String.rindex_opt v '<', String.ends_with ~suffix:">" v) with
          | Some i, true when i > 0 ->
              Ok
                {
                  name = String.trim (String.sub v 0 i);
                  address = String.sub v (i + 1) (String.length v - i - 2);
                }
          | _ -> Error ("not a sender such as Name <name@example.com>: " ^ v));
    }

let body config m =
  Yojson.Safe.to_string
    (`Assoc
       ([
          ("to", `String m.to_);
          ( "from",
            `Assoc
              [
                ("address", `String config.from.address);
                ("name", `String config.from.name);
              ] );
          ("reply_to", `String config.reply_to);
          ("subject", `String m.subject);
          ("html", `String m.html);
          ("text", `String m.text);
        ]
       @
       match m.attachments with
       | [] -> []
       | attachments ->
           [
             ( "attachments",
               `List
                 (List.map
                    (fun (a : attachment) ->
                      `Assoc
                        [
                          ("content", `String (Base64.encode_string a.content));
                          ("filename", `String a.name);
                          ("type", `String a.kind);
                          ("disposition", `String "attachment");
                        ])
                    attachments) );
           ]))

let reply =
  Cloudflare.reply (fun result ->
      match
        Cloudflare.strings (Cloudflare.member "permanent_bounces" result)
        @ Cloudflare.strings (Cloudflare.member "suppressed_recipients" result)
      with
      | [] -> Ok ()
      | _ :: _ -> Error "bounced or suppressed")

let log m =
  Dream.log "mail to %s: %s\n%s\n%s%s" m.to_ m.subject m.text m.html
    (String.concat ""
       (List.map
          (fun (a : attachment) ->
            Printf.sprintf "\nattached %s (%s, %d bytes)" a.name a.kind
              (String.length a.content))
          m.attachments))

let send config m =
  match config with
  | None ->
      log m;
      Lwt.return_ok ()
  | Some config ->
      Cloudflare.post ~token:config.token
        (Cloudflare.endpoint config.account [ "email/sending/send" ])
        reply (body config m)
