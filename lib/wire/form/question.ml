open Domain.Form.Question
open Encoding
open Field
module Lists = Proof.Lists
module Choice = Domain.Form.Choice

let id_codec = Encoding.Codec.map id_to_int (fun v -> Id v) int_codec

let choice_codec =
  Encoding.Codec.map Choice.id_to_int (fun v -> Choice.Id v) int_codec

let photo_codec =
  Encoding.Codec.map Domain.Photo.id_to_int
    (fun v -> Domain.Photo.Id v)
    int_codec

module Kind = struct
  type t = One | Many | Free | Photos

  let all = [ One; Many; Free; Photos ]

  let codec =
    Encoding.Codec.enum ~all (function
      | One -> "one"
      | Many -> "many"
      | Free -> "free"
      | Photos -> "photos")

  let tag : type c a. (c, a) kind -> t = function
    | Domain.Form.Question.One _ -> One
    | Domain.Form.Question.Many _ -> Many
    | Domain.Form.Question.Free -> Free
    | Domain.Form.Question.Photos -> Photos
end

module Draft = struct
  type 'k t = { prompt : Domain.Text.t; kind : Kind.t }
  type _ field = Prompt : Domain.Text.t field | Kind : Kind.t field
  type any = Any : _ field -> any

  let all = [ Any Prompt; Any Kind ]

  let get : type a. _ t -> a field -> a =
   fun f -> function Prompt -> f.prompt | Kind -> f.kind
end

module Model =
  GADT.Make
    (Draft)
    (struct
      let name : type a. a Draft.field -> string = function
        | Prompt -> "prompt"
        | Kind -> "kind"

      let wire : type a. a Draft.field -> a GADT.wire = function
        | Prompt -> One Text.codec
        | Kind -> One Kind.codec
    end)

module Name = struct
  let prompt = Model.name Prompt
  let kind = Model.name Kind
  let options = "options"
  let choice = "choice"
  let row = "row"
end

let names = Model.names @ [ Name.options; Name.choice ]

let draft language (Question q) : _ Draft.t =
  { prompt = Domain.Localised.get language q.prompt; kind = Kind.tag q.kind }

let encode language ~key (Question q as question) =
  Model.encode (draft language question)
  @ Rows.write ~key:Name.choice ~value:Name.options
      (List.map
         (fun (c : _ Choice.t) ->
           (key c.id, Domain.Text.local language c.label))
         (choices q.kind))

let options choice fields =
  Result.bind (Rows.read ~key:Name.choice ~value:Name.options fields)
    (fun rows ->
      Decode.all
        (List.map
           (fun (key, label) ->
             choice key
             |> Result.map (fun id -> (id, label))
             |> Result.map_error (fun e -> Error.one Name.choice (Invalid e)))
           (List.fold_left
              (fun kept (key, label) ->
                if List.exists (fun (_, l) -> l = label) kept then kept
                else kept @ [ (key, label) ])
              []
              (List.filter_map
                 (fun (key, label) ->
                   Option.map
                     (fun label -> (key, label))
                     (Domain.Text.parse label))
                 rows))))

let edited fields =
  Result.bind
    (one ~missing:"" (optional Rows.edit_codec) fields Name.row)
    (function
      | None -> Ok None
      | Some change ->
          Result.map Option.some
            (Rows.edit ~key:Name.choice ~value:Name.options change
               (List.remove_assoc Name.row fields)))

let make ?builtin prompt kind choices =
  match (kind, Lists.of_list choices) with
  | Kind.One, Some cs -> Ok (make ?builtin prompt (One cs))
  | Kind.Many, Some cs -> Ok (make ?builtin prompt (Many cs))
  | Kind.Free, _ -> Ok (make ?builtin prompt Free)
  | Kind.Photos, _ -> Ok (make ?builtin prompt Photos)
  | (Kind.One | Kind.Many), None -> Error (Error.one Name.options Missing)

let parse choice language fields =
  Result.join
    (let open Decode in
     let+ prompt = Model.field fields Prompt
     and+ kind = Model.field fields Kind
     and+ options = options choice fields in
     make
       (Domain.Localised.make language prompt)
       kind
       (List.map
          (fun (id, label) ->
            ({ id; key = None; label = Domain.Localised.make language label }
              : _ Choice.t))
          options))

let decode language = strict names (parse (fun _ -> Ok ()) language)
let confirm = "confirm"

let revision language =
  strict (confirm :: names) (fun fields ->
      parse (optional choice_codec).decode language fields
      |> Result.map (fun q -> (q, List.mem_assoc confirm fields)))

let refusal = function
  | Missing -> "missing"
  | Too_many -> "more than one"
  | Unknown c -> "not a choice: " ^ choice_codec.encode c

let answer_codec : type a.
    (Choice.id, a) kind -> (a, string list, string) Codec.t =
 fun kind ->
  match kind with
  | Free ->
      {
        encode = (fun v -> Option.to_list (Option.map Domain.Text.to_string v));
        decode =
          (fun vs ->
            match List.filter_map Domain.Text.parse vs with
            | [] -> Ok None
            | [ v ] -> Ok (Some v)
            | _ -> Error (refusal Too_many));
      }
  | Photos -> many photo_codec
  | One _ | Many _ ->
      {
        encode = (fun v -> List.map choice_codec.encode (chosen kind v));
        decode =
          (fun vs ->
            Result.bind ((many choice_codec).decode vs) (fun ids ->
                accept kind ids |> Result.map_error refusal));
      }
