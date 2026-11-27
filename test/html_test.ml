open Harness
open Rsvp
module G = QCheck2.Gen

let render el = Format.asprintf "%a" (Tyxml.Html.pp_elt ()) el
let user_id = G.map (fun i -> Domain.User.Id i) Gen.id

let suite =
  suite "Html and Path"
    [
      case "rendering is deterministic" (fun () ->
          let form () =
            String.concat ""
            @@ List.map render (Page.Model.Rsvp.form Page.Common.Record.blank)
          in
          Check.equal ~pp:Show.string ~expected:(form ()) (form ()));
      case "stylesheet class names are unique" (fun () ->
          let names = List.map Html.Style.name Page.Stylesheet.styles in
          Check.equal ~pp:string_of_int ~expected:(List.length names)
            (List.length @@ List.sort_uniq String.compare names));
      case "query parameters are joined with & and encoded" (fun () ->
          Check.equal ~pp:Show.string
            ~expected:"/admin/users?from=25&q=a%20b%26c"
            (Path.to_string
            @@ Path.with_query
                 [ ("from", "25"); ("q", "a b&c") ]
                 (Path.link Path.admin_users ())));
      property "id routes parse what they link" user_id (fun id ->
          let path = Path.to_string (Path.link Path.admin_user id) in
          let param = List.nth (String.split_on_char '/' path) 3 in
          Path.parse Path.admin_user (fun _ -> param) = Some id);
      case "of_target drops the query string" (fun () ->
          Check.equal ~pp:Show.string ~expected:"/admin/users"
            (Path.to_string (Path.of_target "/admin/users?from=25")));
      case "local accepts only same-site paths" (fun () ->
          let local s = Option.map Path.to_string (Path.local s) in
          Check.all
            [
              Check.equal ~expected:(Some "/") (local "/");
              Check.equal ~expected:(Some "/rsvp") (local "/rsvp");
              Check.equal ~expected:None (local "");
              Check.equal ~expected:None (local "//evil.example");
              Check.equal ~expected:None (local "/\\evil.example");
              Check.equal ~expected:None (local "https://evil.example");
            ]);
    ]
