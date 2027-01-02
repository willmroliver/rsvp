open Persistence.Sqlite3
open Common
module Service = Core.Answers.Make (Context) (Uploads.Stores)

let show =
  In.session @@ fun { link; user = me; _ } ->
  In.param Path.answers @@ fun id ->
  In.unit
  @@ pipe Result.ok (fun ctx () -> Service.get ctx link ~editor:me.id id)
  @@ fun v ->
  Out.html (Page.Answers.view v)
    (Entry.of_values
       (Wire.Form.Answer.encode
          (List.concat_map snd (Core.Answers.answering v))))

let update (config : Config.t) =
  In.session @@ fun { link; user = me; _ } ->
  In.param Path.answers @@ fun id ->
  In.multipart
  @@ In.load (fun ctx -> Service.get ctx link ~editor:me.id id)
  @@ fun v parts req ->
  let answering =
    List.map (fun ((u : Domain.User.t), _) -> u.id) (Core.Answers.answering v)
  in
  let%lwt uploads, refused =
    Uploads.parse_all me.id
      (List.filter_map
         (fun (field, name, content) ->
           Option.map
             (fun key -> (key, name, content))
             (Wire.Form.Answer.addressed answering v.form.questions field))
         (Uploads.files parts))
  in
  pipe
    ~invalid:(Invalid.page (Page.Answers.view v))
    (Wire.Form.Answer.decode_all answering v.form.questions)
    (fun ctx answers ->
      Service.update ctx ~bucket:config.files ~file:Uploads.file v answers
        uploads)
    (fun deleted req ->
      let%lwt () = Lwt_list.iter_s (Uploads.purge config) deleted in
      Out.to_path
        ~notice:(fun l ->
          match refused with
          | [] -> l.notice.saved
          | names ->
              l.notice.saved_but_refused ~names:(String.concat ", " names))
        (Path.link Path.answers id)
        () req)
    (Uploads.fields parts) req
