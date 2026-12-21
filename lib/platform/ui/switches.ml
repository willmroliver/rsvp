open Tyxml.Html

let style = Css.switches

let view ~name ~id ~legend ?error ~chosen options =
  Field.fieldset ~legend ~id ?error
    [
      div
        ~a:[ Css.cls style ]
        (Choices.options ~kind:`Checkbox ~name ~id ~chosen options);
    ]
