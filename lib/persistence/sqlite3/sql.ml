open Petrol
open Petrol.Sqlite3
module Error = Platform.Service.Error

let ( let* ) = Lwt_result.bind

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
      Error.Backend
        ("corrupt row: " ^ Platform.Encoding.Error.errors_to_string es))
    r

let one_of column ids =
  List.fold_left (fun any n -> Expr.(any || column = i n)) Expr.false_ ids

let under key rows = List.map snd (List.filter (fun (k, _) -> k = key) rows)

let exec db query =
  query |> Request.make_zero |> exec db |> Lwt_result.map_error of_caqti

let value (db : Caqti_lwt.connection) row statement =
  let module C = (val db) in
  C.find Caqti_request.Infix.((Caqti_type.unit ->! row) statement) ()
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

let count db table =
  Query.select Expr.[ count_star ] ~from:table
  |> Request.make_one |> Petrol.find db
  |> Lwt_result.map_error of_caqti
  |> Lwt_result.map (fun (n, ()) -> n)

let page db table select decode (args : Platform.Service.Listing.args) =
  let module L = Platform.Service.Listing in
  let* total = count db table in
  let* items =
    select
    |> Query.offset (Expr.i @@ L.Offset.to_int args.off)
    |> Query.limit (Expr.i @@ L.Limit.to_int args.lim)
    |> collect db decode
  in
  Lwt_result.return ({ args; total; items } : _ L.page)

let transaction (db : Caqti_lwt.connection) f =
  let module C = (val db) in
  C.with_transaction (fun () -> f () |> Lwt_result.map_error (fun e -> `Core e))
  |> Lwt_result.map_error (function
    | `Core e -> e
    | #Caqti_error.transact as e -> of_caqti e)

let rec map f = function
  | [] -> Lwt_result.return []
  | x :: xs ->
      let* y = f x in
      let* ys = map f xs in
      Lwt_result.return (y :: ys)

let rec each f = function
  | [] -> Lwt_result.return ()
  | x :: xs ->
      let* () = f x in
      each f xs

let opt = Option.value ~default:""

let maybe column value =
  Option.fold ~none:(Expr.unset column)
    ~some:(fun v -> Expr.(column := s v))
    value

let cascade table column =
  Schema.foreign_key ~table
    ~columns:Expr.[ column ]
    ~on_update:`CASCADE ~on_delete:`CASCADE ()
