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

val all : any list
val get : partial -> 'a field -> 'a
val partial : complete -> partial
val complete : partial -> (complete, any Proof.Lists.non_empty) result

val all_or_nothing :
  partial -> (complete option, any Proof.Lists.non_empty) result

val lines : complete -> Text.t list
