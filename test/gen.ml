module S = Rsvp.Proof.Strings
open QCheck2.Gen
open Rsvp.Domain

let lower = char_range 'a' 'z'
let digit = char_range '0' '9'
let alpha = oneof [ lower; char_range 'A' 'Z' ]
let alnum = oneof [ lower; digit ]
let visible = char_range '!' '~'
let between lo hi c = string_size ~gen:c (int_range lo hi)

let non_empty =
  let+ s = between 1 30 printable in
  Option.get @@ S.non_empty @@ S.of_string s

let text_string =
  let+ words = list_size (int_range 1 4) (between 1 8 visible) in
  String.concat " " words

let text = map (fun s -> Option.get @@ Text.parse s) text_string
let is_leap y = (y mod 4 = 0 && y mod 100 <> 0) || y mod 400 = 0

let days_in_month y = function
  | 2 -> if is_leap y then 29 else 28
  | 4 | 6 | 9 | 11 -> 30
  | _ -> 31

let date_ints =
  let* year = int_range 1 9999 and* month = int_range 1 12 in
  let+ day = int_range 1 (days_in_month year month) in
  (year, month, day)

let datetime =
  let+ year, month, day = date_ints
  and+ hour = int_range 0 23
  and+ minute = int_range 0 59 in
  Result.get_ok @@ Calendar.make_datetime ~year ~month ~day ~hour ~minute

let span =
  let+ a = datetime and+ b = datetime in
  Calendar.make_span a b

let email_string =
  let+ local = between 1 20 alnum
  and+ domain = between 1 15 alnum
  and+ tld = between 2 6 lower in
  local ^ "@" ^ domain ^ "." ^ tld

let mobile_string =
  let+ digits = between 7 14 digit and+ intl = bool in
  if intl then "+" ^ digits else "0" ^ digits

let email = map (fun s -> Result.get_ok @@ Contact.parse_email s) email_string

let mobile =
  map (fun s -> Result.get_ok @@ Contact.parse_mobile s) mobile_string

let id = int_range 1 1_000_000

let user =
  let+ first_name = text
  and+ last_name = text
  and+ email = option email
  and+ mobile = option mobile
  and+ address_id = option (map (fun i -> Location.Id i) id) in
  ({ id = (); first_name; last_name; email; mobile; address_id }
    : User.draft User.user)

let status = oneof_list Rsvp.statuses
let transport = oneof_list Requirement.transports
let diet = oneof_list Requirement.diets

let allergens =
  map Requirement.allergens
    (list_size (int_range 0 5) (oneof_list Requirement.all_allergens))

let rsvp =
  let+ status = status
  and+ arriving_from = option text
  and+ returning_to = option text
  and+ transport = transport
  and+ diet = diet
  and+ allergens = allergens
  and+ notes = option text
  and+ plus_one = option text in
  ({
     user_id = ();
     status;
     arriving_from;
     returning_to;
     transport;
     diet;
     allergens;
     notes;
     plus_one;
   }
    : unit Rsvp.rsvp)

let address =
  let+ line_1 = text
  and+ line_2 = option text
  and+ city = option text
  and+ country = option text
  and+ post_code = text in
  ({ id = (); line_1; line_2; city; country; post_code }
    : Location.draft Location.address)

let event =
  let+ venue_id = id
  and+ times = span
  and+ title = text
  and+ body = string_printable in
  ({ id = (); venue_id = Location.Id venue_id; times; title; body }
    : Event.draft Event.event)
