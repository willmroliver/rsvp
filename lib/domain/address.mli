type complete
type partial

type 'c t = private {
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

val all : any list
val required : any list
val get : _ t -> 'a field -> 'a

val partial :
  line_1:Text.t option ->
  line_2:Text.t option ->
  city:Text.t option ->
  country:Text.t option ->
  post_code:Text.t option ->
  partial t

val complete :
  partial t -> (complete t, any Platform.Proof.Lists.non_empty) result

val all_or_nothing :
  partial t -> (complete t option, any Platform.Proof.Lists.non_empty) result

val lines : _ t -> Text.t list
