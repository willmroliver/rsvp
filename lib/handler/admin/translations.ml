open Persistence.Sqlite3
open Common
module Service = Core.Admin.Translations.Make (Context) (Stores)

let model = "@cf/meta/llama-3.3-70b-instruct-fp8-fast"

let list =
  In.admin @@ fun access ->
  In.query
  @@ pipe Wire.Localised.decode_query (fun ctx (status, args) ->
      Service.list ctx ~access status args)
  @@ Out.html Page.Admin.Translations.view

let show (config : Config.t) =
  In.admin @@ fun access ->
  In.param Path.admin_translation @@ fun id ->
  In.unit
  @@ pipe Result.ok (fun ctx () -> Service.get ctx ~access id)
  @@ Out.html
       (Page.Admin.Translations.edit
          (Option.fold ~none:Page.Admin.Translations.Off
             ~some:(fun _ -> Page.Admin.Translations.On [])
             config.ai))

let update =
  In.admin @@ fun access ->
  In.param Path.admin_translation @@ fun id ->
  In.form
  @@ pipe Wire.Localised.decode (fun ctx translations ->
      Service.update ctx ~access id translations)
  @@ Out.to_route ~notice:(fun l -> l.notice.saved) Path.admin_translations

let suggest (config : Config.t) =
  In.admin @@ fun access ->
  match config.ai with
  | None -> not_found
  | Some ai -> (
      In.param Path.admin_translation_suggest @@ fun id ->
      In.form
      @@ pipe
           (fun _ -> Ok id)
           (fun ctx id ->
             let open Lwt_result.Syntax in
             let* t = Service.get ctx ~access id in
             let+ use = Service.use ctx ~access id in
             (use, t))
      @@ fun (use, t) req ->
      match%lwt
        Core.Suggestion.suggest
          (Platform.Cloudflare.Ai.run ai ~model)
          use t.text
      with
      | Ok suggested ->
          Out.html (Page.Admin.Translations.edit (On suggested)) t req
      | Error reason ->
          Dream.log "text %d not suggested: %s"
            (Domain.Localised.Id.to_int id)
            reason;
          Out.to_path
            ~notice:(fun l -> l.notice.not_suggested)
            (Path.link Path.admin_translation id)
            () req)
