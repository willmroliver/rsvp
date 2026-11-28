open Petrol
open Petrol.Sqlite3
open Common
module D = Domain
module Errors = Wire.Common.Error
module W = Wire

let fk table column =
  [
    Schema.not_null ();
    Schema.foreign_key ~table
      ~columns:Expr.[ column ]
      ~on_update:`CASCADE ~on_delete:`CASCADE ();
  ]

module Column = struct
  let guest = "guest_id"
  let event = "event_id"
  let question = "question_id"
  let status = "status"
  let value = "value"
end

let responses, Expr.[ r_guest; r_event; status ] =
  VersionedSchema.declare_table Version.schema ~name:"response"
    ~constraints:[ Schema.table_primary_key Column.[ guest; event ] ]
    Schema.
      [
        field Column.guest
          ~constraints:(fk Household.guests Household.guest_id)
          ~ty:Type.int;
        field Column.event ~constraints:(fk Event.table Event.id) ~ty:Type.int;
        field Column.status ~constraints:[ not_null () ] ~ty:Type.text;
      ]

let answers_table, Expr.[ a_guest; a_question; value ] =
  VersionedSchema.declare_table Version.schema ~name:"answer"
    ~constraints:[ Schema.table_primary_key Column.[ guest; question ] ]
    Schema.
      [
        field Column.guest
          ~constraints:(fk Household.guests Household.guest_id)
          ~ty:Type.int;
        field Column.question
          ~constraints:(fk Form.questions Form.question_id)
          ~ty:Type.int;
        field Column.value ~constraints:[ not_null () ] ~ty:Type.text;
      ]

let members = Household.members
let invalid name = Result.map_error (fun m -> Errors.one name (Invalid m))

let response (g, (e, (v, ()))) =
  Wire.Rsvp.status_codec.decode v
  |> Result.map (fun status ->
      D.Rsvp.{ guest = D.Guest.Id g; event = D.Event.Id e; status })
  |> invalid Column.status

let answer questions (g, (q, (v, ()))) =
  Wire.Rsvp.read questions (D.Guest.Id g) (D.Question.Id q) v
  |> invalid Column.value

let replies ~db where =
  Query.select Expr.[ r_guest; r_event; status ] ~from:responses
  |> where |> collect db response

let given ~db questions where =
  let asked (_, (q, _)) =
    List.exists (fun x -> D.Question.id_to_int (D.Question.id x) = q) questions
  in
  let* rows =
    Query.select Expr.[ a_guest; a_question; value ] ~from:answers_table
    |> where |> collect db Result.ok
  in
  Lwt.return
    (W.Common.Decode.all (List.map (answer questions) (List.filter asked rows))
    |> corrupt)

let read ~db questions where_r where_a =
  let* rs = replies ~db where_r in
  let* xs = given ~db questions where_a in
  Lwt_result.return (rs, xs)

let in_forms = Form.in_forms

let prune ~db h =
  let invited = Household.invited h in
  let* () =
    Query.delete ~from:responses
    |> Query.where Expr.(in_ r_guest (members h) && not (in_ r_event invited))
    |> exec db
  in
  Query.delete ~from:answers_table
  |> Query.where
       Expr.(
         in_ a_guest (members h)
         && in_ a_question
              (in_forms
                 (is_not_null Form.event_id && not (in_ Form.event_id invited))))
  |> exec db

let insert ~db xs =
  each
    (fun (D.Answer.Answer a) ->
      Query.insert ~table:answers_table
        ~values:
          Expr.
            [
              a_guest := i (D.Guest.id_to_int a.guest);
              a_question := i (D.Question.id_to_int a.question);
              value := s ((Wire.Question.stored a.kind).encode a.value);
            ]
      |> exec db)
    (List.filter
       (fun (D.Answer.Answer a) -> D.Question.values a.kind a.value <> [])
       xs)

module Repo = struct
  type db = Caqti_lwt.connection

  let of_household ~db questions p =
    read ~db questions
      (Query.where Expr.(in_ r_guest (members p)))
      (Query.where Expr.(in_ a_guest (members p)))

  let all ~db questions = read ~db questions Fun.id Fun.id

  let of_question ~db q =
    let id = D.Question.id_to_int (D.Question.id q) in
    given ~db [ q ] (Query.where Expr.(a_question = i id))

  let revise ~db q ~dropping =
    let question = D.Question.id_to_int (D.Question.id q) in
    transaction db (fun () ->
        let* () =
          each
            (fun (D.Answer.Answer a) ->
              Query.delete ~from:answers_table
              |> Query.where
                   Expr.(
                     a_question = i question
                     && a_guest = i (D.Guest.id_to_int a.guest))
              |> exec db)
            dropping
        in
        Question.Repo.revise ~db q)

  let submit ~db (sub : D.Rsvp.submission) =
    let p = sub.household in
    transaction db (fun () ->
        let* () =
          Query.delete ~from:responses
          |> Query.where Expr.(in_ r_guest (members p))
          |> exec db
        in
        let* () =
          Query.delete ~from:answers_table
          |> Query.where
               Expr.(
                 in_ a_guest (members p)
                 && in_ a_question (in_forms (is_not_null Form.event_id)))
          |> exec db
        in
        let* () =
          each
            (fun (r : D.Rsvp.response) ->
              Query.insert ~table:responses
                ~values:
                  Expr.
                    [
                      r_guest := i (D.Guest.id_to_int r.guest);
                      r_event := i (D.Event.id_to_int r.event);
                      status := s (Wire.Rsvp.status_codec.encode r.status);
                    ]
              |> exec db)
            sub.responses
        in
        insert ~db sub.answers)

  let profile ~db g xs =
    transaction db (fun () ->
        let* () =
          Query.delete ~from:answers_table
          |> Query.where
               Expr.(
                 a_guest = i (D.Guest.id_to_int g)
                 && in_ a_question (in_forms Form.profile))
          |> exec db
        in
        insert ~db xs)
end
