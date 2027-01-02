open Sql
module Errors = Encoding.Error

type db = Caqti_lwt.connection

let assemble ~db rows =
  let* translations = Translation.of_texts ~db (List.map fst rows) in
  Port.all
    (fun (id, source) ->
      Lwt.return
        (Option.to_result ~none:(Error.Backend "text without its source")
           (Option.map
              (fun text -> ({ id; text } : (_, _) Domain.Localised.text))
              (Domain.Localised.stored source (under id translations)))))
    rows

let of_ids ~db ids = Lwt_result.bind (Text.of_ids ~db ids) (assemble ~db)
let all ~db = Lwt_result.bind (Text.list ~db) (assemble ~db)

let status : Domain.Localised.status -> bool Petrol.Sqlite3.Expr.t =
  let open Petrol in
  let open Petrol.Sqlite3 in
  let held rows language =
    let tag = Expr.s (Wire.Localised.language_codec.encode language) in
    Expr.(
      Table.Text.source = tag
      || in_ Table.Text.id
           (rows |> Query.where Expr.(Table.Translation.language = tag)))
  in
  let translated =
    Query.select
      Expr.[ Table.Translation.text_id ]
      ~from:Table.Translation.table
  in
  let fresh = translated |> Query.where Expr.(not Table.Translation.stale) in
  let every rows =
    List.fold_left
      (fun e language -> Expr.(e && held rows language))
      Expr.true_ Language.all
  in
  function
  | Untranslated -> Expr.not (every translated)
  | Stale -> Expr.(every translated && not (every fresh))
  | Translated -> every fresh

let of_status ~db s =
  Lwt_result.bind
    (Text.select ()
    |> Petrol.Query.where (status s)
    |> Petrol.Query.order_by Table.Text.id
    |> collect db Text.decode)
    (assemble ~db)

let list ~db s args =
  let* page =
    Sql.page db Table.Text.table ~where:(status s)
      (Text.select () |> Petrol.Query.order_by Table.Text.id)
      Text.decode args
  in
  let+ items = assemble ~db page.items in
  { page with items }

let get ~db t =
  let* texts = of_ids ~db [ t ] in
  Lwt.return (Option.to_result ~none:Error.Not_found (List.nth_opt texts 0))

let use ~db t =
  let open Petrol in
  let open Petrol.Sqlite3 in
  let* found =
    Port.all
      (fun (use, column, table) ->
        Query.select Expr.[ column ] ~from:table
        |> Query.where Expr.(column = i (Domain.Localised.Id.to_int t))
        |> collect db (fun _ -> Ok use))
      Text.references
  in
  Lwt.return
    (match List.concat found with
    | use :: _ -> Ok use
    | [] -> Error Error.Not_found)

let decode texts key =
  Option.to_result
    ~none:(Errors.one "text" Missing)
    (Option.map
       (fun (t : (_, _) Domain.Localised.text) -> t.text)
       (List.find_opt
          (fun (t : (_, _) Domain.Localised.text) ->
            t.id = Domain.Localised.Id.of_int key)
          texts))

let insert ~db (localised : Domain.Text.t Domain.Localised.t) =
  let* t = Text.insert ~db (fst localised.source) in
  let* () = Translation.insert ~db t localised in
  Lwt_result.return t

let update ~db ({ id; text } : Domain.((Localised.id, Text.t) Localised.text)) =
  let* () = Text.update ~db id (fst text.source) in
  Translation.update ~db id text

let save ~db stored text =
  match (stored, text) with
  | Some id, Some text ->
      Lwt_result.map (fun () -> Some id) (update ~db { id; text })
  | None, Some text -> Lwt_result.map Option.some (insert ~db text)
  | _, None -> Lwt_result.return None

let delete_unused = Text.delete_unused
