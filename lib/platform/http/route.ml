type t = string

let to_string t = t
let absolute origin t = Uri.with_path origin t

let with_query q t =
  match q with
  | [] -> t
  | q -> t ^ "?" ^ Uri.encoded_of_query (List.map (fun (k, v) -> (k, [ v ])) q)

type _ route =
  | Static : string list -> unit route
  | Param : {
      before : string list;
      after : string list;
      codec : ('a, string, string) Encoding.Codec.t;
    }
      -> 'a route

let join segments = "/" ^ String.concat "/" segments

let pattern : type a. a route -> string = function
  | Static s -> join s
  | Param { before; after; _ } -> join (before @ [ ":param" ] @ after)

let link : type a. a route -> a -> t =
 fun route v ->
  match route with
  | Static s -> join s
  | Param { before; after; codec } ->
      join
        (before @ [ Uri.pct_encode ~component:`Path (codec.encode v) ] @ after)

let parse : type a. a route -> (string -> string) -> a option =
 fun route param ->
  match route with
  | Static _ -> Some ()
  | Param { codec; _ } -> Result.to_option (codec.decode (param "param"))

let of_target target =
  match String.index_opt target '?' with
  | Some i -> String.sub target 0 i
  | None -> target

let local s =
  match String.length s with
  | 0 -> None
  | 1 -> if s = "/" then Some s else None
  | _ -> if s.[0] = '/' && s.[1] <> '/' && s.[1] <> '\\' then Some s else None

let contains section path =
  section = path
  || (section <> "/" && String.starts_with ~prefix:(section ^ "/") path)

let param codec before after = Param { before; after; codec }
let with_fragment f t = t ^ "#" ^ f
let under segments t = join segments ^ t

let sprite =
  Param { before = [ "icons" ]; after = []; codec = Encoding.Codec.identity }

let static digest =
  Param
    {
      before = [ "static"; digest ];
      after = [];
      codec = Encoding.Codec.identity;
    }
