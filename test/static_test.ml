open Harness
open Rsvp

let embedded p =
  List.mem_assoc (Filename.basename (Path.to_string p)) Static.files

let suite =
  suite "Static"
    [
      case "every asset the pages link to is embedded" (fun () ->
          Check.all
            (List.map
               (fun p ->
                 Check.holds
                   (Path.to_string p ^ " is not embedded")
                   (embedded p))
               (Page.Layout.(stylesheets @ fonts @ (transition :: scripts))
               @ List.map (fun (_, p, _) -> p) Page.Layout.favicons
               @ List.map Page.Layout.flag Language.all
               @ List.map Page.Part.Art.path Page.Part.Art.all
               @ [ Path.link Path.static Page.Mail.signature ])));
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
      case "every icon has a symbol in the sprite" (fun () ->
          let symbols =
            String.split_on_char '"'
              (Option.value ~default:""
                 (List.assoc_opt
                    (Filename.basename (Path.to_string Platform.Ui.Icon.sprite))
                    Static.files))
          in
          Check.all
            (List.map
               (fun icon ->
                 let id = Platform.Ui.Icon.id icon in
                 Check.holds
                   (id ^ " is not in the sprite")
                   (List.mem id symbols))
               Platform.Ui.Icon.all));
      case "assets are served under their digest" (fun () ->
          Check.equal ~pp:Fun.id
            ~expected:("/static/" ^ Static.digest ^ "/copy.js")
            (Path.to_string (Path.link Path.static "copy.js")));
    ]
