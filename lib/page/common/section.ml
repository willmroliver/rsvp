type 'v t = {
  display : 'v -> (string * string) list;
  prefill : 'v -> (string * string) list;
  inputs :
    'v ->
    scope:string ->
    Entry.t ->
    Html_types.div_content_fun Tyxml.Html.elt list;
}

let ( ++ ) a b =
  {
    display = (fun v -> a.display v @ b.display v);
    prefill = (fun v -> a.prefill v @ b.prefill v);
    inputs = (fun v ~scope e -> a.inputs v ~scope e @ b.inputs v ~scope e);
  }

let map f s =
  {
    display = (fun v -> s.display (f v));
    prefill = (fun v -> s.prefill (f v));
    inputs = (fun v ~scope e -> s.inputs (f v) ~scope e);
  }
