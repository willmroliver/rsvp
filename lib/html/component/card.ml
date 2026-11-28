open Tyxml.Html

let style = Css.card
let view ?(a = []) content = div ~a:(Style.cls style :: a) content
