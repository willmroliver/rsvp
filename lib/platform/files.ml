module Error = Port.Error

type bucket = R2 of Cloudflare.R2.config | Folder of string

let digest content = Digestif.SHA256.(to_hex (digest_string content))

let reply ok = function
  | Ok (status, body) when status >= 200 && status < 300 -> Ok (ok body)
  | Ok (404, _) -> Error Error.Not_found
  | Ok (status, body) ->
      Error (Error.Backend (Printf.sprintf "storage %d: %s" status body))
  | Error e -> Error (Error.Backend ("storage: " ^ e))

let local f =
  Lwt.catch
    (fun () -> Lwt.map Result.ok (f ()))
    (function
      | Unix.Unix_error (Unix.ENOENT, _, _) -> Lwt.return_error Error.Not_found
      | e -> Lwt.return_error (Error.Backend (Printexc.to_string e)))

let rec directory path =
  match Sys.file_exists path with
  | true -> ()
  | false ->
      directory (Filename.dirname path);
      Sys.mkdir path 0o755

let put ~bucket ~kind key content =
  match bucket with
  | R2 config ->
      Lwt.map (reply ignore)
        (Cloudflare.R2.request config `PUT
           ~headers:[ ("content-type", kind) ]
           ~body:content key)
  | Folder root ->
      local (fun () ->
          let path = Filename.concat root key in
          directory (Filename.dirname path);
          Lwt_io.with_file ~mode:Output path (fun c -> Lwt_io.write c content))

let get ~bucket key =
  match bucket with
  | R2 config -> Lwt.map (reply Fun.id) (Cloudflare.R2.request config `GET key)
  | Folder root ->
      local (fun () ->
          Lwt_io.with_file ~mode:Input (Filename.concat root key) Lwt_io.read)

let delete ~bucket key =
  match bucket with
  | R2 config ->
      Lwt.map (reply ignore) (Cloudflare.R2.request config `DELETE key)
  | Folder root -> local (fun () -> Lwt_unix.unlink (Filename.concat root key))
