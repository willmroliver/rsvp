open Tyxml.Html

let style = Css.ornament
let glyph = "❦"
let view () = div ~a:[ Css.cls style; a_aria "hidden" [ "true" ] ] [ txt glyph ]
