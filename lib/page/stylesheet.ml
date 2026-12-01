let css = Css.sheet Css.all
let file = "app-" ^ Digest.to_hex (Digest.string css) ^ ".css"
