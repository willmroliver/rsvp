open Tyxml.Html

let options ~kind ~name ~id ~chosen options =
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
              @ if List.mem v chosen then [ a_checked () ] else [])
            ();
          txt text;
        ])
    options

let view ~kind ~name ~id ~legend ?error ~chosen choices =
  Field.fieldset ~legend ~id ?error (options ~kind ~name ~id ~chosen choices)
