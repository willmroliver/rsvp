let block = 128

let hmac key message =
  let key =
    if String.length key > block then Digest.BLAKE256.string key else key
  in
  let pad c =
    String.init block (fun i ->
        let k = if i < String.length key then Char.code key.[i] else 0 in
        Char.chr (k lxor Char.code c))
  in
  Digest.BLAKE256.(string (pad '\x5c' ^ string (pad '\x36' ^ message)))

let mac ~secret ~purpose n =
  let hex =
    Digest.BLAKE256.to_hex (hmac secret (purpose ^ ":" ^ string_of_int n))
  in
  String.sub hex 0 32

let equal a b =
  String.length a = String.length b
  && List.fold_left
       (fun diff i -> diff lor (Char.code a.[i] lxor Char.code b.[i]))
       0
       (List.init (String.length a) Fun.id)
     = 0

let encode ~secret ~purpose n = string_of_int n ^ "-" ^ mac ~secret ~purpose n

let decode ~secret ~purpose token =
  match String.split_on_char '-' token with
  | [ n; given ] ->
      Option.bind (int_of_string_opt n) (fun n ->
          if equal (mac ~secret ~purpose n) given then Some n else None)
  | _ -> None
