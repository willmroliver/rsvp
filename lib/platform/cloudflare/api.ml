let member name = function
  | `Assoc fields -> Option.value ~default:`Null (List.assoc_opt name fields)
  | _ -> `Null

let strings json =
  List.concat_map
    (function `String s -> [ s ] | _ -> [])
    (match json with `List items -> items | _ -> [ json ])

let endpoint account path =
  Uri.make ~scheme:"https" ~host:"api.cloudflare.com"
    ~path:(String.concat "/" ("/client/v4/accounts" :: account :: path))
    ()

let reply result status body =
  match Yojson.Safe.from_string body with
  | exception Yojson.Json_error e -> Error (Printf.sprintf "%d: %s" status e)
  | json -> (
      match member "success" json with
      | `Bool true -> result (member "result" json)
      | _ ->
          Error
            (String.concat "; "
               (string_of_int status
               :: List.concat_map
                    (fun e -> strings (member "message" e))
                    (match member "errors" json with
                    | `List errors -> errors
                    | _ -> []))))

let post ~token uri reply body =
  Lwt.catch
    (fun () ->
      Lwt_unix.with_timeout 20. (fun () ->
          let%lwt response, body =
            Cohttp_lwt_unix.Client.post
              ~headers:
                (Cohttp.Header.of_list
                   [
                     ("Authorization", "Bearer " ^ token);
                     ("Content-Type", "application/json");
                   ])
              ~body:(Cohttp_lwt.Body.of_string body)
              uri
          in
          let%lwt body = Cohttp_lwt.Body.to_string body in
          Lwt.return
            (reply
               (Cohttp.Code.code_of_status (Cohttp.Response.status response))
               body)))
    (fun e -> Lwt.return_error (Printexc.to_string e))
