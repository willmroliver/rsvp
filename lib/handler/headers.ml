let cache value = ("Cache-Control", value)
let immutable = cache "public, max-age=31536000, immutable"
let daily = cache "public, max-age=86400"
let stylesheet = Path.link Path.stylesheet Page.Stylesheet.file

let preload =
  let link rel p = "<" ^ Path.to_string p ^ ">; rel=preload; " ^ rel in
  ( "Link",
    String.concat ", "
      (List.map (link "as=style") (Page.Layout.stylesheets @ [ stylesheet ])
      @ List.map
          (link "as=font; type=\"font/woff2\"; crossorigin")
          Page.Layout.fonts) )

let frames = [ "https://www.google.com" ]

let security extra =
  ( "Content-Security-Policy",
    String.concat "; "
      (List.map
         (fun (directive, sources) -> String.concat " " (directive :: sources))
         ([
            ("default-src", [ "'self'" ]);
            ("frame-src", frames);
            ("object-src", [ "'none'" ]);
            ("base-uri", [ "'none'" ]);
            ("form-action", [ "'self'" ]);
            ("frame-ancestors", [ "'none'" ]);
          ]
         @ extra)) )

let protect inner req =
  let%lwt res = inner req in
  List.iter
    (fun (name, value) ->
      match Dream.header res name with
      | Some _ -> ()
      | None -> Dream.set_header res name value)
    [
      security [];
      ("Referrer-Policy", "strict-origin-when-cross-origin");
      ( "Permissions-Policy",
        "camera=(), microphone=(), geolocation=(), payment=()" );
    ];
  Lwt.return res
