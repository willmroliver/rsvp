open Platform.Encoding

type t = { port : int; db : Uri.t; secret : string; origin : Uri.t }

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
      encode = Uri.to_string;
      decode =
        (fun v ->
          let u = Uri.of_string v in
          match (Uri.scheme u, Uri.host u, Uri.path u) with
          | Some ("http" | "https"), Some _, "" -> Ok u
          | _ -> Error ("not an origin such as https://example.com: " ^ v));
    }

let decode env =
  let open Decode in
  let one c name = Field.one c env name in
  let+ port = one Field.int_codec "PORT"
  and+ db = one database "DB"
  and+ secret = one secret "SECRET"
  and+ origin = one origin "ORIGIN" in
  { port; db; secret; origin }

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
  }

let secure t = Uri.scheme t.origin = Some "https"
