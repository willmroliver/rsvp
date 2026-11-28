open Tyxml.Html

let style = Css.ornament

let view () = div ~a:[ Style.cls style; a_aria "hidden" [ "true" ] ] [ txt "❦" ]
