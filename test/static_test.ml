open Harness
open Rsvp

let embedded p =
  List.mem_assoc (Filename.basename (Path.to_string p)) Static.files

let suite =
  suite "Static"
    [
      case "every asset the layout links to is embedded" (fun () ->
          Check.all
            (List.map
               (fun p ->
                 Check.holds
                   (Path.to_string p ^ " is not embedded")
                   (embedded p))
               Page.Layout.(stylesheets @ fonts @ scripts)));
      case "every font fonts.css names is embedded" (fun () ->
          Check.all
            (List.map
               (fun name ->
                 Check.holds
                   (name ^ " is not embedded")
                   (List.mem_assoc name Static.files))
               (List.filter
                  (fun s -> Filename.check_suffix s ".woff2")
                  (String.split_on_char '"'
                     (List.assoc "fonts.css" Static.files)))));
      case "assets are served under their digest" (fun () ->
          Check.equal ~pp:Fun.id
            ~expected:("/static/" ^ Static.digest ^ "/copy.js")
            (Path.to_string (Path.link Path.static "copy.js")));
    ]
