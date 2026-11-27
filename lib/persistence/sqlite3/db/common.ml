open Petrol
open Petrol.Sqlite3
module Error = Core.Common.Error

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
        ("corrupt row: " ^ Wire.Strings.Common.Error.errors_to_string es))
    r

let exec db query =
  query |> Request.make_zero |> exec db |> Lwt_result.map_error of_caqti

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

let page db table select decode (args : Core.Common.Listing.args) =
  let open Core.Common.Listing in
  let* total = count db table in
  let* items =
    select
    |> Query.offset (Expr.i @@ Offset.to_int args.off)
    |> Query.limit (Expr.i @@ Limit.to_int args.lim)
    |> collect db decode
  in
  Lwt_result.return { args; total; items }

type column = Text of string Expr.t | Int of int Expr.t

let assignments columns fields =
  List.map
    (fun (name, column) ->
      let open Expr in
      match
        ( column,
          String.concat "," @@ Wire.Strings.Common.Decode.values fields name )
      with
      | Text c, "" -> unset c
      | Text c, v -> c := s v
      | Int c, "" -> unset c
      | Int c, v -> c := i (int_of_string v))
    columns

let opt = Option.value ~default:""
let opt_int v = opt @@ Option.map string_of_int v

let expand name = function
  | None | Some "" -> []
  | Some csv -> List.map (fun v -> (name, v)) (String.split_on_char ',' csv)

type 'r reader =
  | Reader :
      (unit -> ('row, [ `SELECT_CORE ]) Query.t)
      * ('row -> ('r, Wire.Strings.Common.Error.errors) result)
      -> 'r reader

module type Table = sig
  type key
  type 'k t

  val table : table_name
  val id : int Expr.t
  val columns : (string * column) list
  val reader : key t reader
  val encode : _ t -> (string * string) list
  val key : int -> key
  val key_to_int : key -> int
  val key_of : key t -> key
end

module Crud (T : Table) = struct
  type db = Caqti_lwt.connection

  let by_key k = Expr.(T.id = i (T.key_to_int k))
  let values r = assignments T.columns (T.encode r)

  let insert ~db r =
    Query.insert ~table:T.table ~values:(values r)
    |> insert db |> Lwt_result.map T.key

  let get ~db k =
    match T.reader with
    | Reader (select, decode) ->
        select () |> Query.where (by_key k) |> find db decode

  let list ~db args =
    match T.reader with
    | Reader (select, decode) -> page db T.table (select ()) decode args

  let update ~db r =
    Query.update ~table:T.table ~set:(values r)
    |> Query.where (by_key (T.key_of r))
    |> exec db

  let delete ~db k =
    Query.delete ~from:T.table |> Query.where (by_key k) |> exec db
end
