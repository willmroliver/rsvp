open Tyxml.Html

let view ~kind ~name ~id ~legend ?error ~chosen options =
  Field.fieldset ~legend ~id ?error
    (List.map
       (fun (v, text) ->
         label
           [
             input
               ~a:
                 ([
                    a_input_type kind;
                    a_name name;
                    a_value v;
                    a_id (id ^ "-" ^ v);
                  ]
                 @ (match kind with
                   | `Radio -> [ a_required () ]
                   | `Checkbox -> [])
                 @ if List.mem v chosen then [ a_checked () ] else [])
               ();
             txt text;
           ])
       options)
