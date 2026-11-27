let styles =
  [
    Html.Icon.style;
    Html.Component.Card.style;
    Html.Component.Stack.style;
    Html.Component.Table.style;
    Html.Component.Toggle.style;
    Html.Component.Details.style;
    Html.Component.Field.style;
    Layout.style;
    Rsvp.style;
  ]

let css = Html.Style.sheet styles
let file = "app-" ^ Digest.to_hex (Digest.string css) ^ ".css"
