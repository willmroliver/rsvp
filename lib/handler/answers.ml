open Persistence.Sqlite3
open Common
module Service = Core.Answers.Make (Context) (Stores)

let answering (v : Core.Answers.view) = Option.to_list v.yours @ v.others

let show =
  In.session @@ fun { link; user = me; _ } ->
  In.param Path.answers @@ fun id ->
  In.unit
  @@ pipe Result.ok (fun ctx () -> Service.get ctx link ~by:me.id id)
  @@ fun v ->
  Out.html (Page.Answers.view v)
    (Entry.of_values
       (Wire.Form.Answer.encode (List.concat_map snd (answering v))))

let update =
  In.session @@ fun { link; user = me; _ } ->
  In.param Path.answers @@ fun id ->
  In.form
  @@ In.load (fun ctx -> Service.get ctx link ~by:me.id id)
  @@ fun v ->
  pipe
    ~invalid:(Invalid.page (Page.Answers.view v))
    (Wire.Form.Answer.form
       (List.map (fun ((u : _ Domain.User.t), _) -> u.id) (answering v))
       v.form.questions)
    (fun ctx answers -> Service.update ctx link ~by:me.id id answers)
  @@ Out.to_path ~notice:(fun l -> l.notice.saved) (Path.link Path.answers id)
