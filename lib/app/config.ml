open Encoding

type t = {
  port : int;
  db : Uri.t;
  secret : string;
  origin : Uri.t;
  passkeys : Webauthn.t option;
  maps : string option;
  mail : Platform.Cloudflare.Email.config option;
  ai : Platform.Cloudflare.Ai.config option;
  files : Platform.Files.bucket;
  images : Platform.Cloudflare.Images.delivery;
  cache : Platform.Cloudflare.Cache.config option;
}

let database =
  Codec.
    {
      encode = Uri.to_string;
      decode =
        (fun v ->
          let u = Uri.of_string v in
          if Uri.scheme u = Some "sqlite3" then Ok u
          else Error ("not a sqlite3 URI: " ^ v));
    }

let secret =
  Codec.
    {
      encode = Fun.id;
      decode =
        (fun v ->
          if String.length v >= 32 then Ok v
          else Error "shorter than 32 characters");
    }

let origin =
  Codec.
    {
      encode = (fun (u, _) -> Uri.to_string u);
      decode =
        (fun v ->
          let u = Uri.of_string v in
          match (Uri.scheme u, Uri.host u, Uri.path u) with
          | Some "http", Some _, "" -> Ok (u, None)
          | Some "https", Some _, "" ->
              Result.map (fun w -> (u, Some w)) (Webauthn.create v)
          | _ -> Error ("not an origin such as https://example.com: " ^ v));
    }

let account = "CLOUDFLARE_ACCOUNT"

let with_token name env decode =
  Result.bind
    (Field.one ~missing:"" (Field.optional Codec.identity) env name)
    (function
      | None -> Ok None | Some token -> Result.map Option.some (decode token))

let mail env =
  let open Decode in
  let one c name = Field.one c env name in
  with_token "MAIL_TOKEN" env (fun token ->
      let+ account = one Codec.identity account
      and+ from = one Platform.Cloudflare.Email.sender "MAIL_FROM"
      and+ reply_to = one Wire.Contact.email_codec "MAIL_REPLY_TO" in
      Platform.Cloudflare.Email.
        {
          account;
          token;
          from;
          reply_to = Domain.Contact.email_to_string reply_to;
        })

let ai env =
  with_token "AI_TOKEN" env (fun token ->
      Result.map
        (fun account -> Platform.Cloudflare.Ai.{ account; token })
        (Field.one Codec.identity env account))

let endpoint =
  Codec.
    {
      encode = Uri.to_string;
      decode =
        (fun v ->
          let u = Uri.of_string v in
          match (Uri.scheme u, Uri.host u) with
          | Some "https", Some _ -> Ok u
          | _ -> Error ("not an https endpoint: " ^ v));
    }

let folder db = Filename.concat (Filename.dirname (Uri.path db)) "files"

let files env =
  let open Decode in
  let one c name = Field.one c env name in
  Result.map
    (Option.fold
       ~none:(fun db -> Platform.Files.Folder (folder db))
       ~some:(fun r2 _ -> Platform.Files.R2 r2))
    (with_token "R2_SECRET_ACCESS_KEY" env (fun secret_key ->
         let+ endpoint = one endpoint "R2_ENDPOINT"
         and+ bucket = one Codec.identity "R2_BUCKET"
         and+ access_key = one Codec.identity "R2_ACCESS_KEY_ID" in
         Platform.Cloudflare.R2.{ endpoint; bucket; access_key; secret_key }))

let cache env =
  with_token "CACHE_TOKEN" env (fun token ->
      Result.map
        (fun zone -> Platform.Cloudflare.Cache.{ zone; token })
        (Field.one Codec.identity env "CLOUDFLARE_ZONE"))

let decode env =
  let open Decode in
  let one ?missing c name = Field.one ?missing c env name in
  let+ port = one Field.int_codec "PORT"
  and+ db = one database "DB"
  and+ secret = one secret "SECRET"
  and+ origin, passkeys = one origin "ORIGIN"
  and+ maps = one ~missing:"" (Field.optional Codec.identity) "MAPS_KEY"
  and+ mail = mail env
  and+ ai = ai env
  and+ images =
    one
      ~missing:(Platform.Cloudflare.Images.delivery.encode Direct)
      Platform.Cloudflare.Images.delivery "IMAGES"
  and+ cache = cache env
  and+ files = files env in
  {
    port;
    db;
    secret;
    origin;
    passkeys;
    maps;
    mail;
    ai;
    files = files db;
    images;
    cache;
  }

let environment () = List.map Field.pair (Array.to_list (Unix.environment ()))

let run start =
  match decode (environment ()) with
  | Ok config -> start config
  | Error es ->
      prerr_endline ("configuration: " ^ Error.errors_to_string es);
      exit 1

let local () =
  let port = 8080 in
  let db = Uri.of_string "sqlite3:./data/db.sqlite3" in
  {
    port;
    db;
    secret = Platform.Auth.Secret.load db;
    origin = Uri.make ~scheme:"http" ~host:"localhost" ~port ();
    passkeys = None;
    maps = None;
    mail = None;
    ai = None;
    files = Folder (folder db);
    images = Direct;
    cache = None;
  }

let secure t = Uri.scheme t.origin = Some "https"
