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

let sub : type a. a route -> string -> a route =
 fun route name ->
  match route with
  | Static s -> Static (s @ [ name ])
  | Param p -> Param { p with after = p.after @ [ name ] }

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

let within section path =
  section = path
  || (section <> "/" && String.starts_with ~prefix:(section ^ "/") path)

let id_param ~to_int ~of_int before after =
  Param
    {
      before;
      after;
      print = (fun v -> string_of_int (to_int v));
      read = (fun s -> Option.map of_int (int_of_string_opt s));
    }

let with_fragment f t = t ^ "#" ^ f

let household =
  id_param ~to_int:Domain.Household.id_to_int ~of_int:(fun i ->
      Domain.Household.Id i)

let guest =
  id_param ~to_int:Domain.Guest.id_to_int ~of_int:(fun i -> Domain.Guest.Id i)

let event =
  id_param ~to_int:Domain.Event.id_to_int ~of_int:(fun i -> Domain.Event.Id i)

let question =
  id_param ~to_int:Domain.Question.id_to_int ~of_int:(fun i ->
      Domain.Question.Id i)

let form =
  id_param ~to_int:Domain.Form.id_to_int ~of_int:(fun i -> Domain.Form.Id i)

let home = Static []
let rsvp = Static [ "rsvp" ]
let profile = Static [ "details" ]
let profile_address = Static [ "details"; "address" ]
let profile_guest = guest [ "details"; "guests" ] []
let theme = Static [ "theme" ]

let stylesheet =
  Param
    { before = [ "assets" ]; after = []; print = Fun.id; read = Option.some }

let households = [ "admin"; "households" ]
let events = [ "admin"; "events" ]
let admin_households = Static households
let admin_household_new = Static (households @ [ "new" ])
let admin_household = household households []
let admin_household_delete = household households [ "delete" ]
let admin_household_guests = household households [ "guests" ]
let admin_household_invitations = household households [ "invitations" ]
let admin_guest = guest [ "admin"; "guests" ] []
let admin_guest_delete = guest [ "admin"; "guests" ] [ "delete" ]
let admin_events = Static events
let admin_event_new = Static (events @ [ "new" ])
let admin_event = event events []
let forms = [ "admin"; "forms" ]
let admin_forms = Static forms
let admin_form = form forms []
let admin_form_delete = form forms [ "delete" ]
let admin_form_questions = form forms [ "questions" ]
let admin_question = question [ "admin"; "questions" ] []
let admin_question_delete = question [ "admin"; "questions" ] [ "delete" ]
let admin_question_move = question [ "admin"; "questions" ] [ "move" ]
let admin_responses = Static [ "admin"; "responses" ]
let admin_answers = Static [ "admin"; "answers" ]
