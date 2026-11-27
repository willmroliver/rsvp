type t = string

let to_string t = t

let with_query q t =
  match q with
  | [] -> t
  | q -> t ^ "?" ^ Uri.encoded_of_query (List.map (fun (k, v) -> (k, [ v ])) q)

type _ route =
  | Static : string list -> unit route
  | Param : {
      before : string list;
      after : string list;
      print : 'a -> string;
      read : string -> 'a option;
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
  | Param { before; after; print; _ } ->
      join (before @ [ Uri.pct_encode ~component:`Path (print v) ] @ after)

let parse : type a. a route -> (string -> string) -> a option =
 fun route param ->
  match route with
  | Static _ -> Some ()
  | Param { read; _ } -> read (param "param")

let of_target target =
  match String.index_opt target '?' with
  | Some i -> String.sub target 0 i
  | None -> target

let local s =
  match String.length s with
  | 0 -> None
  | 1 -> if s = "/" then Some s else None
  | _ -> if s.[0] = '/' && s.[1] <> '/' && s.[1] <> '\\' then Some s else None

let id_param before after to_int of_int =
  Param
    {
      before;
      after;
      print = (fun v -> string_of_int (to_int v));
      read = (fun s -> Option.map of_int (int_of_string_opt s));
    }

let user_id before after =
  id_param before after Domain.User.id_to_int (fun i -> Domain.User.Id i)

let home = Static []
let rsvp = Static [ "rsvp" ]
let theme = Static [ "theme" ]

let stylesheet =
  Param
    { before = [ "assets" ]; after = []; print = Fun.id; read = Option.some }

let admin_users = Static [ "admin"; "users" ]
let admin_user_new = Static [ "admin"; "users"; "new" ]
let admin_user = user_id [ "admin"; "users" ] []
let admin_user_delete = user_id [ "admin"; "users" ] [ "delete" ]
let admin_rsvps = Static [ "admin"; "rsvps" ]
