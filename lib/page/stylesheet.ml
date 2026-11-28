let styles = Css.all
let css = Style.sheet styles
let file = "app-" ^ Digest.to_hex (Digest.string css) ^ ".css"
