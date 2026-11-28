let file uri =
  Filename.concat (Filename.dirname (Uri.path (Uri.of_string uri))) "secret"

let create path =
  let secret = Dream.to_base64url (Dream.random 32) in
  Out_channel.with_open_gen [ Open_wronly; Open_creat; Open_excl ] 0o600 path
    (fun oc -> Out_channel.output_string oc secret);
  secret

let load uri =
  match Sys.getenv_opt "SECRET" with
  | Some secret -> secret
  | None ->
      let path = file uri in
      if Sys.file_exists path then
        String.trim (In_channel.with_open_text path In_channel.input_all)
      else create path
