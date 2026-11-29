open Domain
open Domain.Form.Question
open Platform.Encoding
open Field
module Lists = Platform.Proof.Lists

let id_codec = Platform.Encoding.Codec.map id_to_int (fun v -> Id v) int_codec

module Kind = struct
  type t = One | Many | Free

  let all = [ One; Many; Free ]

  let codec =
    Platform.Encoding.Codec.enum ~all (function
      | One -> "one"
      | Many -> "many"
      | Free -> "free")

  let tag : type a. a kind -> t = function
    | Domain.Form.Question.One _ -> One
    | Domain.Form.Question.Many _ -> Many
    | Domain.Form.Question.Free -> Free
end

module Draft = struct
  type 'k t = { prompt : Text.t; kind : Kind.t; options : string }

  type _ field =
    | Prompt : Text.t field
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
        | Prompt -> One Domain.Text.codec
        | Kind -> One Kind.codec
        | Options -> One Platform.Encoding.Codec.identity
    end)

module Name = struct
  let prompt = Model.name Prompt
  let kind = Model.name Kind
  let options = Model.name Options
end

let lines = function
  | "" -> []
  | s -> String.split_on_char '\n' s |> List.filter_map Text.parse

let draft (Question q) : _ Draft.t =
  {
    prompt = q.prompt;
    kind = Kind.tag q.kind;
    options = String.concat "\n" (List.map Text.to_string (options q.kind));
  }

let encode q = Model.encode (draft q)

let parse ?builtin fields =
  let listed kind os =
    match Lists.of_list (lines os) with
    | Some os -> Ok (kind os)
    | None -> Error (Error.one Name.options Missing)
  in
  Result.bind
    (let open Decode in
     let+ prompt = Model.field fields Prompt
     and+ kind = Model.field fields Kind
     and+ options = Model.field fields Options in
     ({ prompt; kind; options } : _ Draft.t))
    (fun (f : _ Draft.t) ->
      match f.kind with
      | Kind.One -> listed (fun os -> make ?builtin f.prompt (One os)) f.options
      | Kind.Many ->
          listed (fun os -> make ?builtin f.prompt (Many os)) f.options
      | Kind.Free -> Ok (make ?builtin f.prompt Free))

let decode ?builtin = strict Model.names (parse ?builtin)
let confirm = "confirm"

let revision =
  strict (confirm :: Model.names) (fun fields ->
      parse fields |> Result.map (fun q -> (q, List.mem_assoc confirm fields)))

let refusal = function
  | Missing -> "missing"
  | Too_many -> "more than one"
  | Unknown v -> "not an option: " ^ Text.to_string v

let answer_codec kind =
  Platform.Encoding.Codec.
    {
      encode = (fun v -> List.map Text.to_string (values kind v));
      decode =
        (fun vs ->
          accept kind (List.filter_map Text.parse vs)
          |> Result.map_error refusal);
    }

let stored kind =
  let c = answer_codec kind in
  Platform.Encoding.Codec.
    {
      encode = (fun v -> String.concat "\n" (c.encode v));
      decode =
        (function
        | "" -> c.decode []
        | s -> c.decode (String.split_on_char '\n' s));
    }
