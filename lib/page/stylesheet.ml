let styles = Css.all
let css = Css.sheet styles
let file = "app-" ^ Digest.to_hex (Digest.string css) ^ ".css"
