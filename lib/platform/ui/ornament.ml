open Tyxml.Html

let style = Css.ornament
let view () = div ~a:[ Css.cls style; a_aria "hidden" [ "true" ] ] [ txt "❦" ]
