type ('a, 'b, 'e) t = { encode : 'a -> 'b; decode : 'b -> ('a, 'e) result }

module Syntax = Decode.Make (struct
  type t = string

  let append e f = e ^ ", " ^ f
end)

let maybe ~none t =
  {
    encode = (fun v -> Option.fold ~none ~some:t.encode v);
    decode =
      (fun v ->
        if v = none then Ok None else t.decode v |> Result.map Option.some);
  }

let map f g t =
  {
    encode = (fun v -> t.encode @@ f v);
    decode = (fun v -> t.decode v |> Result.map g);
  }

let bind f g t =
  {
    encode = (fun v -> t.encode @@ f v);
    decode = (fun v -> Result.bind (t.decode v) g);
  }

let product t u =
  {
    encode = (fun (v, w) -> (t.encode v, u.encode w));
    decode = (fun (v, w) -> u.decode w |> Result.product @@ t.decode v);
  }

let list t =
  let open Proof.Lists in
  {
    encode = List.map t.encode;
    decode =
      (fun l ->
        List.fold_right
          (fun v acc ->
            match (t.decode v, acc) with
            | Ok x, Ok xs -> Ok (x :: xs)
            | Ok _, (Error _ as e) -> e
            | Error e, Ok _ -> Error (singleton e)
            | Error e, Error es -> Error (make e (to_list es)))
          l (Ok []));
  }

let const t c err =
  {
    encode = (fun () -> t.encode c);
    decode = (fun v -> if t.decode v = Ok c then Ok () else Error (err v));
  }

let identity = { encode = (fun v -> v); decode = (fun v -> Ok v) }
let tag name n = name ^ "-" ^ string_of_int n

let untag cases v =
  Option.to_result ~none:("unrecognised: " ^ v)
    (match String.split_on_char '-' v with
    | [ name; n ] ->
        Option.bind (List.assoc_opt name cases) (fun make ->
            Option.map make (int_of_string_opt n))
    | _ -> None)

let tagged encode cases =
  {
    encode =
      (fun v ->
        let name, n = encode v in
        tag name n);
    decode = untag cases;
  }

let enum ~all encode =
  {
    encode;
    decode =
      (fun s ->
        List.find_opt (fun v -> encode v = s) all
        |> Option.to_result ~none:("unrecognised: " ^ s));
  }
