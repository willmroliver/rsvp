open Petrol
open Petrol.Sqlite3
open Sql
module D = Domain
module N = Wire.Question.Name

let table, Expr.[ id; form_id; position; named; prompt; kind; options ] =
  VersionedSchema.declare_table Version.schema ~name:"question"
    Schema.
      [
        field
          ~constraints:[ primary_key ~auto_increment:true () ]
          "id" ~ty:Type.int;
        field "form_id"
          ~constraints:[ not_null (); cascade Form.table Form.id ]
          ~ty:Type.int;
        field "position" ~constraints:[ not_null () ] ~ty:Type.int;
        field "builtin" ~ty:Type.text;
        field N.prompt ~constraints:[ not_null () ] ~ty:Type.text;
        field N.kind ~constraints:[ not_null () ] ~ty:Type.text;
        field N.options ~ty:Type.text;
      ]

let columns =
  [ (N.prompt, Text prompt); (N.kind, Text kind); (N.options, Text options) ]

let select () =
  Query.order_by_ Expr.[ position; id ]
  @@ Query.select
       Expr.[ id; nullable named; prompt; kind; nullable options ]
       ~from:table

let decode (row, (builtin, (prompt, (kind, (options, ()))))) =
  Wire.Question.decode ?builtin
    [ (N.prompt, prompt); (N.kind, kind); (N.options, opt options) ]
  |> Result.map (D.Question.with_id (D.Question.Id row))

let by_id q = Expr.(id = i (D.Question.id_to_int q))
let in_form form = Expr.(form_id = i (D.Form.id_to_int form))

let in_forms forms =
  Query.select Expr.[ id ] ~from:table |> Query.where Expr.(in_ form_id forms)

let content q = assignments columns (Wire.Question.encode q)
let of_form ~db f = select () |> Query.where (in_form f) |> collect db decode
let get ~db q = select () |> Query.where (by_id q) |> find db decode
let all ~db = select () |> collect db decode

let form ~db q =
  Query.select Expr.[ form_id ] ~from:table
  |> Query.where (by_id q)
  |> find db (fun (f, ()) -> Ok (D.Form.Id f))

let builtin ~db form name =
  select ()
  |> Query.where Expr.(in_form form && named = s name)
  |> collect db decode
  |> Lwt_result.map (fun l -> List.nth_opt l 0)

let insert ~db form q =
  transaction db (fun () ->
      let* siblings = of_form ~db form in
      Query.insert ~table
        ~values:
          (Expr.(form_id := i (D.Form.id_to_int form))
           :: Expr.(position := i (List.length siblings))
           :: Option.fold ~none:[]
                ~some:(fun n -> [ Expr.(named := s n) ])
                (D.Question.builtin q)
          @ content q)
      |> Sql.insert db
      |> Lwt_result.map (fun i -> D.Question.Id i))

let reorder ~db questions =
  transaction db (fun () ->
      each
        (fun (n, q) ->
          Query.update ~table ~set:Expr.[ position := i n ]
          |> Query.where (by_id (D.Question.id q))
          |> exec db)
        (List.mapi (fun n q -> (n, q)) questions))

let revise ~db q =
  Query.update ~table ~set:(content q)
  |> Query.where (by_id (D.Question.id q))
  |> exec db

let delete ~db q = Query.delete ~from:table |> Query.where (by_id q) |> exec db
