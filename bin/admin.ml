open Rsvp
open Persistence.Sqlite3
module Error = Platform.Service.Error
module Admins = Core.Admin.Admins.Make (Migrate.Context) (Stores)

let ( let* ) = Lwt_result.bind

let parse args =
  let fields = List.map Platform.Encoding.Field.pair args in
  Wire.User.decode
    (fields
    @ List.filter
        (fun (name, _) -> not (List.mem_assoc name fields))
        Wire.User.defaults)
  |> Result.map_error (fun es ->
      Error.Conflict
        ("the first admin needs " ^ Platform.Encoding.Error.errors_to_string es))

let admit ctx = function
  | [] -> Lwt_result.return ()
  | args ->
      let* user = Lwt.return (parse args) in
      Lwt_result.map ignore (Admins.admit ctx user)

let show config =
  List.iter (fun ((u : _ Domain.User.t), (l : _ Domain.Auth.link)) ->
      print_endline
        (Domain.User.full_name u ^ ": " ^ Handler.Common.sign_in config l.id))

let run (config : Config.t) args =
  match
    Lwt_main.run
      (let* db =
         Migrate.connect config.db
         |> Lwt_result.map_error (fun e -> Error.Backend e)
       in
       let ctx = Migrate.context db in
       let* () = admit ctx args in
       Admins.links ctx)
  with
  | Ok [] ->
      prerr_endline
        (Result.fold (parse []) ~ok:(Fun.const "no admin yet")
           ~error:Error.to_string);
      exit 1
  | Ok links -> show config links
  | Error e ->
      prerr_endline (Error.to_string e);
      exit 1

let () =
  Config.run (fun config ->
      match Array.to_list Sys.argv with
      | _ :: args -> run config args
      | [] -> run config [])
