type config = { account : string; token : string }

let body ~max_tokens ~system input =
  Yojson.Safe.to_string
    (`Assoc
       [
         ( "messages",
           `List
             (List.map
                (fun (role, content) ->
                  `Assoc
                    [ ("role", `String role); ("content", `String content) ])
                [ ("system", system); ("user", input) ]) );
         ("max_tokens", `Int max_tokens);
       ])

let reply =
  Cloudflare.reply (fun result ->
      match Cloudflare.member "response" result with
      | `String response -> Ok response
      | _ -> Error "no response")

let run config ~model ~max_tokens ~system input =
  Cloudflare.post ~token:config.token
    (Cloudflare.endpoint config.account [ "ai/run"; model ])
    reply
    (body ~max_tokens ~system input)
