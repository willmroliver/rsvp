open Persistence.Sqlite3
open Common
module Service = Core.Admin.Responses.Make (Context) (Stores)

let overview =
  In.admin @@ fun access ->
  In.query
  @@ pipe Wire.Selection.by_event (fun ctx filter ->
      Service.overview ctx ~access filter
      |> Lwt_result.map (fun s -> (s, filter)))
  @@ Out.html Page.Admin.Responses.view

let answers =
  In.admin @@ fun access ->
  In.query
  @@ pipe Wire.Selection.decode (fun ctx -> function
    | Some (selection : Wire.Selection.t) ->
        Service.answers ctx ~access selection.scope selection.question
        |> Lwt_result.map (fun x -> Some (x, selection))
    | None -> Lwt_result.return None)
  @@ function
  | Some (x, selection) -> Out.html (Page.Admin.Answers.view x) selection
  | None -> Out.to_route Path.admin_responses ()
