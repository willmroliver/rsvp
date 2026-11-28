open Petrol
open Petrol.Sqlite3
open Common
module D = Domain
module W = Wire.Form.Model
module N = Wire.Question.Name

let table, Expr.[ id; named; event_id; title ] =
  VersionedSchema.declare_table Version.schema ~name:"form"
    Schema.
      [
        field
          ~constraints:[ primary_key ~auto_increment:true () ]
          "id" ~ty:Type.int;
        field "builtin" ~constraints:[ unique () ] ~ty:Type.text;
        field "event_id"
          ~constraints:[ Household.cascade Event.table Event.id ]
          ~ty:Type.int;
        field (W.name Title) ~constraints:[ not_null () ] ~ty:Type.text;
      ]

let ( questions,
      Expr.
        [
          question_id;
          form_id;
          position;
          question_builtin;
          prompt;
          kind;
          options;
        ] ) =
  VersionedSchema.declare_table Version.schema ~name:"question"
    Schema.
      [
        field
          ~constraints:[ primary_key ~auto_increment:true () ]
          "id" ~ty:Type.int;
        field "form_id"
          ~constraints:[ not_null (); Household.cascade table id ]
          ~ty:Type.int;
        field "position" ~constraints:[ not_null () ] ~ty:Type.int;
        field "builtin" ~ty:Type.text;
        field N.prompt ~constraints:[ not_null () ] ~ty:Type.text;
        field N.kind ~constraints:[ not_null () ] ~ty:Type.text;
        field N.options ~ty:Type.text;
      ]

let question_columns =
  [ (N.prompt, Text prompt); (N.kind, Text kind); (N.options, Text options) ]

let select_questions () =
  Query.order_by_ Expr.[ position; question_id ]
  @@ Query.select
       Expr.
         [
           question_id;
           nullable question_builtin;
           prompt;
           kind;
           nullable options;
         ]
       ~from:questions

let question (row, (builtin, (prompt, (kind, (options, ()))))) =
  Wire.Question.decode ?builtin
    [ (N.prompt, prompt); (N.kind, kind); (N.options, opt options) ]
  |> Result.map (D.Question.with_id (D.Question.Id row))

let in_form form = Expr.(form_id = i (D.Form.id_to_int form))

let in_forms where =
  Query.select Expr.[ question_id ] ~from:questions
  |> Query.where
       Expr.(
         in_ form_id (Query.select Expr.[ id ] ~from:table |> Query.where where))

let select () =
  Query.select Expr.[ id; nullable named; nullable event_id; title ] ~from:table

let header (key, (builtin, (event, (title, ())))) =
  let owner =
    Option.fold ~none:D.Form.Profile
      ~some:(fun e -> D.Form.Event (D.Event.Id e))
      event
  in
  Wire.Form.decode ~owner [ (W.name Title, title) ]
  |> Result.map (fun (f : _ D.Form.form) ->
      { f with id = D.Form.Id key; builtin })

let assemble ~db (f : D.Form.id D.Form.form) =
  let* qs =
    select_questions () |> Query.where (in_form f.id) |> collect db question
  in
  Lwt_result.return { f with questions = qs }

let by_id form = Expr.(id = i (D.Form.id_to_int form))
let profile = Expr.is_null event_id

module Repo = struct
  type db = Caqti_lwt.connection

  let where ~db w =
    Lwt_result.bind
      (select () |> Query.where w |> collect db header)
      (map (assemble ~db))

  let get ~db f =
    Lwt_result.bind
      (select () |> Query.where (by_id f) |> find db header)
      (assemble ~db)

  let of_event ~db e = where ~db Expr.(event_id = i (D.Event.id_to_int e))
  let of_household ~db h = where ~db Expr.(in_ event_id (Household.invited h))
  let profile ~db = where ~db profile
  let all ~db = where ~db Expr.true_

  let builtin ~db name =
    where ~db Expr.(named = s name)
    |> Lwt_result.map (fun l -> List.nth_opt l 0)

  let insert ~db (form : D.Form.draft D.Form.form) =
    let owner =
      match form.owner with
      | Event e -> [ Expr.(event_id := i (D.Event.id_to_int e)) ]
      | Profile -> []
    in
    let named =
      Option.fold ~none:[]
        ~some:(fun name -> [ Expr.(named := s name) ])
        form.builtin
    in
    Query.insert ~table
      ~values:
        ((Expr.(title := s (D.Text.to_string form.title)) :: owner) @ named)
    |> Common.insert db
    |> Lwt_result.map (fun i -> D.Form.Id i)

  let rename ~db f t =
    Query.update ~table ~set:Expr.[ title := s (D.Text.to_string t) ]
    |> Query.where (by_id f)
    |> exec db

  let delete ~db f =
    Query.delete ~from:table |> Query.where (by_id f) |> exec db
end
