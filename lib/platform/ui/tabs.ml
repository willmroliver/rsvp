open Tyxml.Html

let style = Css.tabs

let view ~label items =
  nav
    ~a:[ Css.cls style; a_aria "label" [ label ] ]
    (List.map
       (fun (text, href, current) ->
         a
           ~a:
             (a_href (Http.Route.to_string href)
             :: (if current then [ a_aria "current" [ "true" ] ] else []))
           [ txt text ])
       items)
