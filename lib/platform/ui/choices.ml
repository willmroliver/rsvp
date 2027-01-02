open Tyxml.Html

let style = Css.choices

type look = Tiles | Segments | Switches

let options ~kind ~name ~id ~selected options =
  List.map
    (fun (v, text) ->
      label
        [
          input
            ~a:
              ([
                 a_input_type kind; a_name name; a_value v; a_id (id ^ "-" ^ v);
               ]
              @ (match kind with
                | `Radio -> [ a_required () ]
                | `Checkbox -> [])
              @ if List.mem v selected then [ a_checked () ] else [])
            ();
          txt text;
        ])
    options

let view ?(look = Tiles) ~kind ~name ~id ~legend ?error ~selected choices =
  let options = options ~kind ~name ~id ~selected choices in
  let styled look =
    [ div ~a:[ Css.cls style; a_user_data "look" look ] options ]
  in
  Field.fieldset ~legend ~id ?error
    (match look with
    | Tiles -> options
    | Segments -> styled "segments"
    | Switches -> styled "switches")
