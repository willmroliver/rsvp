open Tyxml.Html

let style = Css.bars

let view ~out_of bars =
  ul
    ~a:[ Css.cls style ]
    (List.map
       (fun (text, n, href, current) ->
         li
           [
             a
               ~a:
                 (a_href (Http.Route.to_string href)
                 :: (if current then [ a_aria "current" [ "true" ] ] else []))
               [
                 span [ txt text ];
                 meter
                   ~a:
                     [
                       a_float_value (float_of_int n);
                       a_max (float_of_int (max 1 out_of));
                     ]
                   [ txt (string_of_int n) ];
                 span ~a:[ a_user_data "count" "" ] [ txt (string_of_int n) ];
               ];
           ])
       bars)
