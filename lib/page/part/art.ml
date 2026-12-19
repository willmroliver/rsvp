open Tyxml.Html

type t = House | Poster | Signature | Wisteria | Wisteria_drop

let all = [ House; Poster; Signature; Wisteria; Wisteria_drop ]
let style = Css.art

let file = function
  | House -> "house.png"
  | Poster -> "poster.jpg"
  | Signature -> "signature.png"
  | Wisteria -> "wisteria.png"
  | Wisteria_drop -> "wisteria-drop.png"

let size = function
  | House -> (667, 851)
  | Poster -> (1299, 1600)
  | Signature -> (480, 298)
  | Wisteria -> (1323, 860)
  | Wisteria_drop -> (277, 632)

let path t = Path.link Path.static (file t)

let view ?(a = []) ~alt t =
  let width, height = size t in
  img
    ~src:(Path.to_string (path t))
    ~alt
    ~a:
      ([
         Css.cls style;
         a_user_data "piece" (Filename.remove_extension (file t));
         a_width width;
         a_height height;
       ]
      @ a)
    ()
