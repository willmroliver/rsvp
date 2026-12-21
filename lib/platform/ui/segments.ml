open Tyxml.Html

let style = Css.segments

let view ~name ~id ~legend ?error ~chosen options =
  Field.fieldset ~legend ~id ?error
    [
      div
        ~a:[ Css.cls style ]
        (Choices.options ~kind:`Radio ~name ~id ~chosen options);
    ]
