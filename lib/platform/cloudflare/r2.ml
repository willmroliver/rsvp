type config = {
  endpoint : Uri.t;
  bucket : string;
  access_key : string;
  secret_key : string;
}

let region = "auto"
let service = "s3"
let sha256 s = Digestif.SHA256.(to_hex (digest_string s))
let hmac key s = Digestif.SHA256.(to_raw_string (hmac_string ~key s))

let stamp now =
  let t = Unix.gmtime now in
  let date =
    Printf.sprintf "%04d%02d%02d" (t.tm_year + 1900) (t.tm_mon + 1) t.tm_mday
  in
  (date, Printf.sprintf "%sT%02d%02d%02dZ" date t.tm_hour t.tm_min t.tm_sec)

let authorization ~access_key ~secret_key ~region ~service ~now ~meth ~path
    headers ~payload =
  let date, _ = stamp now in
  let headers =
    List.sort compare
      (List.map
         (fun (k, v) -> (String.lowercase_ascii k, String.trim v))
         headers)
  in
  let signed = String.concat ";" (List.map fst headers) in
  let canonical =
    String.concat "\n"
      [
        meth;
        path;
        "";
        String.concat "" (List.map (fun (k, v) -> k ^ ":" ^ v ^ "\n") headers);
        signed;
        payload;
      ]
  in
  let scope = String.concat "/" [ date; region; service; "aws4_request" ] in
  let key =
    List.fold_left hmac ("AWS4" ^ secret_key)
      [ date; region; service; "aws4_request" ]
  in
  let signature =
    Digestif.SHA256.(
      to_hex
        (hmac_string ~key
           (String.concat "\n"
              [ "AWS4-HMAC-SHA256"; snd (stamp now); scope; sha256 canonical ])))
  in
  Printf.sprintf
    "AWS4-HMAC-SHA256 Credential=%s/%s, SignedHeaders=%s, Signature=%s"
    access_key scope signed signature

let path bucket key =
  String.concat "/"
    (""
    :: List.map
         (Uri.pct_encode ~component:`Path)
         (bucket :: String.split_on_char '/' key))

let request config meth ?(headers = []) ?(body = "") key =
  let now = Unix.gettimeofday () in
  let uri = Uri.with_path config.endpoint (path config.bucket key) in
  let payload = sha256 body in
  let headers =
    [
      ("host", Option.value ~default:"" (Uri.host uri));
      ("x-amz-content-sha256", payload);
      ("x-amz-date", snd (stamp now));
    ]
    @ headers
  in
  let authorization =
    authorization ~access_key:config.access_key ~secret_key:config.secret_key
      ~region ~service ~now
      ~meth:(Cohttp.Code.string_of_method meth)
      ~path:(Uri.path uri) headers ~payload
  in
  Lwt.catch
    (fun () ->
      Lwt_unix.with_timeout 120. (fun () ->
          let%lwt response, body =
            Cohttp_lwt_unix.Client.call
              ~headers:
                (Cohttp.Header.of_list
                   (("authorization", authorization)
                   :: List.filter (fun (k, _) -> k <> "host") headers))
              ~body:(Cohttp_lwt.Body.of_string body)
              meth uri
          in
          let%lwt body = Cohttp_lwt.Body.to_string body in
          Lwt.return_ok
            (Cohttp.Code.code_of_status (Cohttp.Response.status response), body)))
    (fun e -> Lwt.return_error (Printexc.to_string e))
