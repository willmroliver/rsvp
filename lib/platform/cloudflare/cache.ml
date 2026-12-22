type config = { zone : string; token : string }

let purge config urls =
  Api.post ~token:config.token
    (Uri.make ~scheme:"https" ~host:"api.cloudflare.com"
       ~path:("/client/v4/zones/" ^ config.zone ^ "/purge_cache")
       ())
    (Api.reply (fun _ -> Ok ()))
    (Yojson.Safe.to_string
       (`Assoc [ ("files", `List (List.map (fun u -> `String u) urls)) ]))
