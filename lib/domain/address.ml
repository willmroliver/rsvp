type complete
type partial

type 'c t = {
  line_1 : Text.t option;
  line_2 : Text.t option;
  city : Text.t option;
  country : Text.t option;
  post_code : Text.t option;
}

type _ field =
  | Line1 : Text.t option field
  | Line2 : Text.t option field
  | City : Text.t option field
  | Country : Text.t option field
  | PostCode : Text.t option field

type any = Any : _ field -> any

let all = [ Any Line1; Any Line2; Any City; Any Country; Any PostCode ]
let required = [ Any Line1; Any PostCode ]

let get : type a. _ t -> a field -> a =
 fun address -> function
  | Line1 -> address.line_1
  | Line2 -> address.line_2
  | City -> address.city
  | Country -> address.country
  | PostCode -> address.post_code

let partial ~line_1 ~line_2 ~city ~country ~post_code =
  { line_1; line_2; city; country; post_code }

let retag a = { a with line_1 = a.line_1 }

let complete a =
  match
    List.filter_map
      (fun (f, v) -> Option.fold ~none:(Some f) ~some:(Fun.const None) v)
      [ (Any Line1, a.line_1); (Any PostCode, a.post_code) ]
    |> Platform.Proof.Lists.of_list
  with
  | None -> Ok (retag a)
  | Some missing -> Error missing

let all_or_nothing a =
  if
    List.for_all Option.is_none
      [ a.line_1; a.line_2; a.city; a.country; a.post_code ]
  then Ok None
  else Result.map Option.some (complete a)

let lines a =
  List.filter_map Fun.id [ a.line_1; a.line_2; a.city; a.post_code; a.country ]
