open Tyxml.Html

let style = Css.quotes

let view ~empty quotes =
  match quotes with
  | [] -> p [ txt empty ]
  | quotes ->
      ul
        ~a:[ Style.cls style ]
        (List.map
           (fun (who, said) ->
             li [ blockquote [ txt said ]; small [ txt who ] ])
           quotes)
