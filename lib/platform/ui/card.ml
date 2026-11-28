open Tyxml.Html

let style = Css.card
let view ?(a = []) content = div ~a:(Css.cls style :: a) content
