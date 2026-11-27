type input = Text | Email | Tel

type _ t =
  | Input : { kind : input; placeholder : string } -> 'a t
  | Area : { placeholder : string } -> 'a t
  | Choice : ('a * string) list -> 'a t
  | Checks : ('e * string) list * ('e list -> 'a) -> 'a t
  | Reveal : { prompt : string; placeholder : string } -> 'a option t
  | Hidden : 'a t
