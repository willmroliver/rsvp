open Common
open Tool

let int_codec =
  Codec.
    {
      encode = string_of_int;
      decode =
        (fun v ->
          int_of_string_opt v |> Option.to_result ~none:("not a number: " ^ v));
    }

let text_codec =
  Codec.
    {
      encode = Domain.Text.to_string;
      decode = (fun v -> Domain.Text.parse v |> Option.to_result ~none:"empty");
    }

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
      match (Wire.wire f, Decode.values fields n) with
      | One c, [ v ] -> invalid @@ c.decode v
      | One _, [] -> Error (Error.one n Missing)
      | One _, _ -> Error (Error.one n Duplicate)
      | Many c, vs -> invalid @@ c.decode vs

    let known fields = Decode.only names fields
  end
end
