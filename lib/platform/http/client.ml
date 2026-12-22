let get uri =
  Lwt.catch
    (fun () ->
      Lwt_unix.with_timeout 60. (fun () ->
          let%lwt response, body = Cohttp_lwt_unix.Client.get uri in
          let%lwt body = Cohttp_lwt.Body.to_string body in
          match
            Cohttp.Code.code_of_status (Cohttp.Response.status response)
          with
          | 200 -> Lwt.return_ok body
          | status ->
              Lwt.return_error
                (Printf.sprintf "%d from %s" status (Uri.to_string uri))))
    (fun e -> Lwt.return_error (Printexc.to_string e))
