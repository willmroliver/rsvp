open Tyxml.Html

let style = Css.search

let view ~label ~action ?(keep = []) ~name ~results value =
  form
    ~a:
      [
        Css.cls style;
        a_action (Http.Route.to_string action);
        a_method `Get;
        a_role [ "search" ];
        a_user_data "search" results;
      ]
    (List.map Forms.hidden keep
    @ [
        Icon.view Magnify;
        input
          ~a:
            [
              a_input_type `Search;
              a_name name;
              a_value value;
              a_aria "label" [ label ];
              a_placeholder label;
              a_autocomplete `Off;
            ]
          ();
      ])
