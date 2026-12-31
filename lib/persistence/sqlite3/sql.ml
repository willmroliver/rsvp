open Petrol
open Petrol.Sqlite3
module Error = Port.Error
include Lwt_result.Syntax

let of_caqti e =
  let show = Caqti_error.show e in
  match e with
  | `Request_failed q | `Response_failed q -> (
      match Caqti_error.cause (`Request_failed q) with
      | #Caqti_error.integrity_constraint_violation -> Error.Conflict show
      | _ -> Error.Backend show)
  | _ -> Error.Backend show

let corrupt r =
  Result.map_error
    (fun es ->
      Error.Backend ("corrupt row: " ^ Encoding.Error.errors_to_string es))
    r

let one_of column ids =
  List.fold_left (fun any n -> Expr.(any || column = i n)) Expr.false_ ids

let under key rows = List.map snd (List.filter (fun (k, _) -> k = key) rows)

let exec db query =
  query |> Request.make_zero |> exec db |> Lwt_result.map_error of_caqti

let value (db : Caqti_lwt.connection) row statement =
  let module Db = (val db) in
  Db.find Caqti_request.Infix.((Caqti_type.unit ->! row) statement) ()
  |> Lwt_result.map_error of_caqti

let ping db = value db Caqti_type.int "SELECT 1" |> Lwt_result.map ignore

let find db decode query =
  query |> Request.make_zero_or_one |> find_opt db
  |> Lwt_result.map_error of_caqti
  |> Lwt.map (fun r ->
      Result.bind r (function
        | Some row -> corrupt (decode row)
        | None -> Error Error.Not_found))

let collect db decode query =
  query |> Request.make_many |> collect_list db
  |> Lwt_result.map_error of_caqti
  |> Lwt.map (fun r ->
      Result.bind r (fun rows ->
          List.fold_right
            (fun row acc ->
              Result.bind acc (fun rows ->
                  Result.map (fun r -> r :: rows) (corrupt (decode row))))
            rows (Ok [])))

let last_insert_id =
  Caqti_request.Infix.(Caqti_type.unit ->! Caqti_type.int)
    "SELECT last_insert_rowid()"

let insert (db : Caqti_lwt.connection) query =
  let module Db = (val db) in
  let* () = exec db query in
  Db.find last_insert_id () |> Lwt_result.map_error of_caqti

let replace db table (column, owner) (other, ids) =
  let* () =
    Query.delete ~from:table |> Query.where Expr.(column = i owner) |> exec db
  in
  Port.each
    (fun n ->
      Query.insert ~table ~values:Expr.[ column := i owner; other := i n ]
      |> exec db)
    (List.sort_uniq Int.compare ids)

let count db table where =
  Query.select Expr.[ count_star ] ~from:table
  |> Query.where where |> Request.make_one |> Petrol.find db
  |> Lwt_result.map_error of_caqti
  |> Lwt_result.map (fun (n, ()) -> n)

let page db table ~where select decode (args : Encoding.Listing.args) =
  let* total = count db table where in
  let* items =
    select |> Query.where where
    |> Query.offset (Expr.i @@ Encoding.Listing.Offset.to_int args.off)
    |> Query.limit (Expr.i @@ Encoding.Listing.Limit.to_int args.lim)
    |> collect db decode
  in
  Lwt_result.return ({ args; total; items } : _ Encoding.Listing.page)

let transaction (db : Caqti_lwt.connection) f =
  let module Db = (val db) in
  Db.with_transaction (fun () ->
      f () |> Lwt_result.map_error (fun e -> `Core e))
  |> Lwt_result.map_error (function
    | `Core e -> e
    | #Caqti_error.transact as e -> of_caqti e)

let opt = Option.value ~default:""

let maybe column value =
  Option.fold ~none:(Expr.unset column)
    ~some:(fun v -> Expr.(column := s v))
    value

let cascade table column =
  Schema.foreign_key ~table
    ~columns:Expr.[ column ]
    ~on_update:`CASCADE ~on_delete:`CASCADE ()
