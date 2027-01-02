let int_codec =
  Codec.
    {
      encode = string_of_int;
      decode =
        (fun v ->
          int_of_string_opt v |> Option.to_result ~none:("not a number: " ^ v));
    }

let natural s =
  match int_of_string_opt s with
  | Some n when n >= 0 && string_of_int n = s -> Some n
  | Some _ | None -> None

let back = "back"

let optional (c : _ Codec.t) =
  Codec.
    {
      encode = Option.fold ~none:"" ~some:c.encode;
      decode =
        (fun v ->
          if String.trim v = "" then Ok None
          else c.decode v |> Result.map Option.some);
    }

let many c =
  let l = Codec.list c in
  Codec.
    {
      encode = l.encode;
      decode =
        (fun vs ->
          l.decode vs
          |> Result.map_error (fun es ->
              String.concat "; " @@ Proof.Lists.to_list es));
    }

let bounded of_int to_int =
  Codec.
    {
      encode = (fun v -> string_of_int (to_int v));
      decode =
        (fun v ->
          Option.bind (int_of_string_opt v) of_int
          |> Option.to_result ~none:("out of range: " ^ v));
    }

let pair s =
  match String.index_opt s '=' with
  | Some i -> (String.sub s 0 i, String.sub s (i + 1) (String.length s - i - 1))
  | None -> (s, "")

let one ?missing (c : (_, string, string) Codec.t) fields name =
  match (Decode.values fields name, missing) with
  | [ v ], _ | [], Some v ->
      c.decode v |> Result.map_error (fun m -> Error.one name (Invalid m))
  | [], None -> Error (Error.one name Missing)
  | _ -> Error (Error.one name Duplicate)

let values c fields name =
  (many c).decode (Decode.values fields name)
  |> Result.map_error (fun m -> Error.one name (Invalid m))

let strict names parse fields =
  let open Decode in
  let+ () = Decode.only names fields and+ v = parse fields in
  v

module GADT = struct
  type 'a wire =
    | One : ('a, string, string) Codec.t -> 'a wire
    | Many : ('a, string list, string) Codec.t -> 'a wire

  module type Record = sig
    type 'k t
    type _ field
    type any = Any : _ field -> any

    val all : any list
    val get : 'k t -> 'a field -> 'a
  end

  module type Wire = sig
    type _ field

    val name : 'a field -> string
    val wire : 'a field -> 'a wire
  end

  module type S = sig
    type 'k t
    type _ field

    val name : 'a field -> string
    val names : string list
    val encode_field : 'a field -> 'a -> (string * string) list
    val encode : _ t -> (string * string) list
    val field : (string * string) list -> 'a field -> ('a, Error.errors) result
    val known : (string * string) list -> (unit, Error.errors) result
  end

  module Make
      (Record : Record)
      (Wire : Wire with type 'a field := 'a Record.field) :
    S with type 'k t := 'k Record.t and type 'a field := 'a Record.field =
  struct
    let name = Wire.name
    let names = List.map (function Record.Any f -> name f) Record.all

    let encode_field : type a. a Record.field -> a -> (string * string) list =
     fun f v ->
      match Wire.wire f with
      | One c -> [ (name f, c.encode v) ]
      | Many c -> List.map (fun s -> (name f, s)) (c.encode v)

    let encode t =
      List.concat_map
        (function Record.Any f -> encode_field f (Record.get t f))
        Record.all

    let field : type a.
        (string * string) list -> a Record.field -> (a, Error.errors) result =
     fun fields f ->
      let n = name f in
      let invalid r = Result.map_error (fun m -> Error.one n (Invalid m)) r in
      match Wire.wire f with
      | One c -> one c fields n
      | Many c -> invalid @@ c.decode (Decode.values fields n)

    let known fields = Decode.only names fields
  end
end
