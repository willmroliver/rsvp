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

let endpoint account =
  Uri.make ~scheme:"https" ~host:"api.cloudflare.com"
    ~path:
      (String.concat "/"
         [ "/client/v4/accounts"; account; "email/sending/send" ])
    ()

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

let member name = function
  | `Assoc fields -> Option.value ~default:`Null (List.assoc_opt name fields)
  | _ -> `Null

let strings json =
  List.concat_map
    (function `String s -> [ s ] | _ -> [])
    (match json with `List items -> items | _ -> [ json ])

let reply status body =
  match Yojson.Safe.from_string body with
  | exception Yojson.Json_error e -> Error (Printf.sprintf "%d: %s" status e)
  | json -> (
      let result = member "result" json in
      match
        ( member "success" json,
          strings (member "permanent_bounces" result)
          @ strings (member "suppressed_recipients" result) )
      with
      | `Bool true, [] -> Ok ()
      | `Bool true, _ :: _ -> Error "bounced or suppressed"
      | _ ->
          Error
            (String.concat "; "
               (string_of_int status
               :: List.concat_map
                    (fun e -> strings (member "message" e))
                    (match member "errors" json with
                    | `List errors -> errors
                    | _ -> []))))

let post config m =
  Lwt.catch
    (fun () ->
      Lwt_unix.with_timeout 20. (fun () ->
          let%lwt response, body =
            Cohttp_lwt_unix.Client.post
              ~headers:
                (Cohttp.Header.of_list
                   [
                     ("Authorization", "Bearer " ^ config.token);
                     ("Content-Type", "application/json");
                   ])
              ~body:(Cohttp_lwt.Body.of_string (body config m))
              (endpoint config.account)
          in
          let%lwt body = Cohttp_lwt.Body.to_string body in
          Lwt.return
            (reply
               (Cohttp.Code.code_of_status (Cohttp.Response.status response))
               body)))
    (fun e -> Lwt.return_error (Printexc.to_string e))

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
  | Some config -> post config m
