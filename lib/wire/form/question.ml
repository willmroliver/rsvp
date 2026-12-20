open Domain.Form.Question
open Platform.Encoding
open Field
module Lists = Platform.Proof.Lists
module Choice = Domain.Form.Choice

let id_codec = Platform.Encoding.Codec.map id_to_int (fun v -> Id v) int_codec

let choice_codec =
  Platform.Encoding.Codec.map Choice.id_to_int (fun v -> Choice.Id v) int_codec

module Kind = struct
  type t = One | Many | Free

  let all = [ One; Many; Free ]

  let codec =
    Platform.Encoding.Codec.enum ~all (function
      | One -> "one"
      | Many -> "many"
      | Free -> "free")

  let tag : type c a. (c, a) kind -> t = function
    | Domain.Form.Question.One _ -> One
    | Domain.Form.Question.Many _ -> Many
    | Domain.Form.Question.Free -> Free
end

module Draft = struct
  type 'k t = { prompt : Domain.Text.t; kind : Kind.t; options : string }

  type _ field =
    | Prompt : Domain.Text.t field
    | Kind : Kind.t field
    | Options : string field

  type any = Any : _ field -> any

  let all = [ Any Prompt; Any Kind; Any Options ]

  let get : type a. _ t -> a field -> a =
   fun f -> function
    | Prompt -> f.prompt
    | Kind -> f.kind
    | Options -> f.options
end

module Model =
  GADT.Make
    (Draft)
    (struct
      let name : type a. a Draft.field -> string = function
        | Prompt -> "prompt"
        | Kind -> "kind"
        | Options -> "options"

      let wire : type a. a Draft.field -> a GADT.wire = function
        | Prompt -> One Text.codec
        | Kind -> One Kind.codec
        | Options -> One Platform.Encoding.Codec.identity
    end)

module Name = struct
  let prompt = Model.name Prompt
  let kind = Model.name Kind
  let options = Model.name Options
end

let lines s =
  List.fold_left
    (fun kept line -> if List.mem line kept then kept else kept @ [ line ])
    []
    (List.filter_map Domain.Text.parse (String.split_on_char '\n' s))

let draft language (Question q) : _ Draft.t =
  {
    prompt = Domain.Localised.get language q.prompt;
    kind = Kind.tag q.kind;
    options =
      String.concat "\n"
        (List.map
           (fun (c : _ Choice.t) -> Domain.Text.local language c.label)
           (choices q.kind));
  }

let encode language q = Model.encode (draft language q)

let make ?builtin prompt kind choices =
  match (kind, Lists.of_list choices) with
  | Kind.One, Some cs -> Ok (make ?builtin prompt (One cs))
  | Kind.Many, Some cs -> Ok (make ?builtin prompt (Many cs))
  | Kind.Free, _ -> Ok (make ?builtin prompt Free)
  | (Kind.One | Kind.Many), None -> Error (Error.one Name.options Missing)

let parse language fields =
  Result.join
    (let open Decode in
     let+ prompt = Model.field fields Prompt
     and+ kind = Model.field fields Kind
     and+ options = Model.field fields Options in
     make
       (Domain.Localised.make language prompt)
       kind
       (List.map
          (fun label ->
            ({
               id = ();
               key = None;
               label = Domain.Localised.make language label;
             }
              : _ Choice.t))
          (lines options)))

let decode language = strict Model.names (parse language)
let confirm = "confirm"

let revision language =
  strict (confirm :: Model.names) (fun fields ->
      parse language fields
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
  | _ ->
      {
        encode = (fun v -> List.map choice_codec.encode (chosen kind v));
        decode =
          (fun vs ->
            Result.bind ((many choice_codec).decode vs) (fun ids ->
                accept kind ids |> Result.map_error refusal));
      }
