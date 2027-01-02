open Persistence.Sqlite3
open Common
module Service = Core.Admin.Responses.Make (Context) (Stores)

let overview =
  In.admin @@ fun access ->
  In.query
  @@ pipe Wire.Filter.by_event (fun ctx filter ->
      Service.overview ctx ~access filter
      |> Lwt_result.map (fun s -> (s, filter)))
  @@ Out.html Page.Admin.Responses.view

let answers =
  In.admin @@ fun access ->
  In.query
  @@ pipe Wire.Filter.decode (fun ctx -> function
    | Some (filter : Wire.Filter.t) ->
        Service.answers ctx ~access filter.scope filter.question
        |> Lwt_result.map (fun x -> Some (x, filter))
    | None -> Lwt_result.return None)
  @@ function
  | Some (x, filter) -> Out.html (Page.Admin.Answers.view x) filter
  | None -> Out.to_route Path.admin_responses ()
