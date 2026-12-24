module Lists = Proof.Lists

type 'line t = {
  line_1 : 'line;
  line_2 : Text.t option;
  city : Text.t option;
  country : Text.t option;
  post_code : 'line;
}

type complete = Text.t t
type partial = Text.t option t

type _ field =
  | Line1 : Text.t option field
  | Line2 : Text.t option field
  | City : Text.t option field
  | Country : Text.t option field
  | PostCode : Text.t option field

type any = Any : _ field -> any

let all = [ Any Line1; Any Line2; Any City; Any Country; Any PostCode ]

let get : type a. partial -> a field -> a =
 fun address -> function
  | Line1 -> address.line_1
  | Line2 -> address.line_2
  | City -> address.city
  | Country -> address.country
  | PostCode -> address.post_code

let partial (a : complete) : partial =
  { a with line_1 = Some a.line_1; post_code = Some a.post_code }

let complete (a : partial) =
  match (a.line_1, a.post_code) with
  | Some line_1, Some post_code -> Ok { a with line_1; post_code }
  | None, Some _ -> Error (Lists.singleton (Any Line1))
  | Some _, None -> Error (Lists.singleton (Any PostCode))
  | None, None -> Error (Lists.make (Any Line1) [ Any PostCode ])

let all_or_nothing (a : partial) =
  match a with
  | {
   line_1 = None;
   line_2 = None;
   city = None;
   country = None;
   post_code = None;
  } ->
      Ok None
  | _ -> Result.map Option.some (complete a)

let lines (a : complete) =
  List.filter_map Fun.id
    [ Some a.line_1; a.line_2; a.city; Some a.post_code; a.country ]
