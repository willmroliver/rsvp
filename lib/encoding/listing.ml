module Offset = Proof.Ints.Natural

module Limit =
  Proof.Ints.Bounded
    (struct
      let min = 1
      let max = 100
    end)
    ()

type args = { off : Offset.t; lim : Limit.t }
type 'a page = { args : args; total : int; items : 'a list }

let default = { off = Offset.min; lim = Option.get @@ Limit.of_int 25 }

let of_list args items =
  let first = Offset.to_int args.off in
  {
    args;
    total = List.length items;
    items =
      List.filteri
        (fun n _ -> n >= first && n < first + Limit.to_int args.lim)
        items;
  }

let from = "from"
let size = "size"

let param fields name of_int default =
  match Decode.values fields name with
  | [] -> Ok default
  | [ v ] ->
      Option.bind (int_of_string_opt v) of_int
      |> Option.to_result
           ~none:(Error.one name (Invalid ("out of range: " ^ v)))
  | _ -> Error (Error.one name Duplicate)

let read ?(lim = default.lim) fields =
  let open Decode in
  let+ off = param fields from Offset.of_int default.off
  and+ lim = param fields size Limit.of_int lim in
  { off; lim }

let decode fields =
  let open Decode in
  let+ () = only [ from; size ] fields and+ args = read fields in
  args

let limit n = Option.value ~default:default.lim (Limit.of_int n)

let encode { off; lim } =
  [
    (from, string_of_int @@ Offset.to_int off);
    (size, string_of_int @@ Limit.to_int lim);
  ]
