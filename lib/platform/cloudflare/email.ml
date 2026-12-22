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

let body config (m : Mail.t) =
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
                    (fun (a : Mail.attachment) ->
                      `Assoc
                        ([
                           ("content", `String (Base64.encode_string a.content));
                           ("filename", `String a.name);
                           ("type", `String a.kind);
                         ]
                        @
                        match a.disposition with
                        | Attached -> [ ("disposition", `String "attachment") ]
                        | Inline id ->
                            [
                              ("disposition", `String "inline");
                              ("content_id", `String id);
                            ]))
                    attachments) );
           ]))

let reply =
  Api.reply (fun result ->
      match
        Api.strings (Api.member "permanent_bounces" result)
        @ Api.strings (Api.member "suppressed_recipients" result)
      with
      | [] -> Ok ()
      | _ :: _ -> Error "bounced or suppressed")

let send config m =
  Api.post ~token:config.token
    (Api.endpoint config.account [ "email/sending/send" ])
    reply (body config m)
