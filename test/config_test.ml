open Harness
open Rsvp
module G = QCheck2.Gen
module D = Domain
module Error = Platform.Encoding.Error

let env =
  [
    ("PORT", "8080");
    ("DB", "sqlite3:/data/db.sqlite3?busy_timeout=5000");
    ("SECRET", String.make 32 's');
    ("ORIGIN", "https://wedding.example");
  ]

let config = Result.get_ok (Config.decode env)

let missing es =
  List.filter_map
    (fun (e : Error.t) -> if e.reason = Missing then Some e.field else None)
    (Platform.Proof.Lists.to_list es)

let absent =
  G.map
    (List.concat_map (fun ((k, _), gone) -> if gone then [ k ] else []))
    (G.map (List.combine env) (G.list_size (G.return (List.length env)) G.bool))

let suite =
  suite "Config"
    [
      case "a complete environment decodes" (fun () ->
          Check.ok (Config.decode env));
      property "every missing name is reported at once"
        ~print:(String.concat ", ") absent (fun names ->
          match
            Config.decode
              (List.filter (fun (k, _) -> not (List.mem k names)) env)
          with
          | Ok _ -> names = []
          | Error es -> List.sort compare (missing es) = List.sort compare names);
      case "an origin is http or https with a host and no path" (fun () ->
          Check.all
            (List.map
               (fun (v, expected) ->
                 Check.equal ~pp:string_of_bool ~expected
                   (Result.is_ok (Config.origin.decode v)))
               [
                 ("https://wedding.example", true);
                 ("http://localhost:8080", true);
                 ("wedding.example", false);
                 ("https://wedding.example/rsvp", false);
                 ("ftp://wedding.example", false);
               ]));
      case "a maps key is optional" (fun () ->
          Check.equal
            ~expected:[ Ok None; Ok None; Ok (Some "key") ]
            (List.map
               (fun extra ->
                 Result.map
                   (fun (c : Config.t) -> c.maps)
                   (Config.decode (extra @ env)))
               [ []; [ ("MAPS_KEY", "") ]; [ ("MAPS_KEY", "key") ] ]));
      case "mail is off without a token" (fun () ->
          Check.equal ~expected:[ Ok true; Ok true ]
            (List.map
               (fun extra ->
                 Result.map
                   (fun (c : Config.t) -> Option.is_none c.mail)
                   (Config.decode (extra @ env)))
               [ []; [ ("MAIL_TOKEN", "") ] ]));
      case "with a token, every other mail name is required at once" (fun () ->
          match Config.decode (("MAIL_TOKEN", "t") :: env) with
          | Ok _ -> Fail "expected the other mail names to be required"
          | Error es ->
              Check.equal ~pp:(String.concat ", ")
                ~expected:[ "CLOUDFLARE_ACCOUNT"; "MAIL_FROM"; "MAIL_REPLY_TO" ]
                (List.sort compare (missing es)));
      case "a mail configuration names its sender and reply address" (fun () ->
          Check.equal
            ~expected:
              (Ok
                 (Some
                    Platform.Cloudflare.Email.
                      {
                        account = "a";
                        token = "t";
                        from =
                          {
                            name = "Will & Ari";
                            address = "rsvp@wedding.example";
                          };
                        reply_to = "us@example.com";
                      }))
            (Result.map
               (fun (c : Config.t) -> c.mail)
               (Config.decode
                  ([
                     ("MAIL_TOKEN", "t");
                     ("CLOUDFLARE_ACCOUNT", "a");
                     ("MAIL_FROM", "Will & Ari <rsvp@wedding.example>");
                     ("MAIL_REPLY_TO", "Us@Example.com");
                   ]
                  @ env))));
      case "suggestions are off without a token and need the account with one"
        (fun () ->
          let ai extra =
            Result.map
              (fun (c : Config.t) -> c.ai)
              (Config.decode (extra @ env))
          in
          Check.all
            [
              Check.equal
                ~expected:
                  [
                    Ok None;
                    Ok None;
                    Ok
                      (Some
                         Platform.Cloudflare.Ai.{ account = "a"; token = "t" });
                  ]
                (List.map ai
                   [
                     [];
                     [ ("AI_TOKEN", "") ];
                     [ ("AI_TOKEN", "t"); ("CLOUDFLARE_ACCOUNT", "a") ];
                   ]);
              (match ai [ ("AI_TOKEN", "t") ] with
              | Ok _ -> Fail "expected the account to be required"
              | Error es ->
                  Check.equal ~pp:(String.concat ", ")
                    ~expected:[ "CLOUDFLARE_ACCOUNT" ] (missing es));
            ]);
      case "a database is a sqlite3 URI" (fun () ->
          Check.error (Config.database.decode "postgresql://localhost/rsvp"));
      case "a secret shorter than 32 characters is rejected" (fun () ->
          Check.error (Config.secret.decode (String.make 31 's')));
      case "cookies are secure exactly when the origin is https" (fun () ->
          Check.all
            [
              Check.equal ~pp:string_of_bool ~expected:true
                (Config.secure config);
              Check.equal ~pp:string_of_bool ~expected:false
                (Config.secure
                   {
                     config with
                     origin = Uri.of_string "http://localhost:8080";
                   });
            ]);
      case "passkeys are on exactly when the origin is https" (fun () ->
          Check.equal ~expected:[ Ok true; Ok false ]
            (List.map
               (fun v ->
                 Result.map
                   (fun (_, p) -> Option.is_some p)
                   (Config.origin.decode v))
               [ "https://wedding.example"; "http://localhost:8080" ]));
      property "a sign-in URL is the origin followed by the token's path"
        G.(int_range 1 100_000)
        (fun n ->
          let id = D.Auth.Id n in
          Handler.Common.sign_in config id
          = Uri.to_string config.origin
            ^ Path.to_string
                (Path.link Path.auth
                   (Handler.Common.token config Handler.Common.auth_link id)));
    ]
