open Harness
module G = QCheck2.Gen

let render el = Format.asprintf "%a" (Tyxml.Html.pp_elt ()) el
let household_id = G.map (fun i -> Domain.Household.Id i) Gen.id

let mentions css parts =
  Check.all (List.map (fun part -> Check.holds part (contains css part)) parts)

let suite =
  suite "Html and Path"
    [
      case "the edge rate-limits /auth/email, as deploy/infra/site.ts says"
        (fun () ->
          Check.equal ~pp:Show.string ~expected:"/auth/email"
            (Path.to_string (Path.link Path.auth_email ())));
      case "the question form's styles name what the form renders" (fun () ->
          let module Q = Wire.Form.Question in
          mentions
            (Page.Css.sheet [ Page.Css.forms_question ])
            [
              Printf.sprintf "[name=%S]" Q.Name.kind;
              Printf.sprintf "[value=%S]" (Q.Kind.codec.encode One);
              Printf.sprintf "[value=%S]" (Q.Kind.codec.encode Many);
              "." ^ Page.Css.name Platform.Ui.Field.style;
              Printf.sprintf "[name=%S]" Q.Name.options;
            ]);
      case "the rsvp page's styles name the reply that shows its questions"
        (fun () ->
          mentions
            (Page.Css.sheet [ Page.Css.responses ])
            [
              Printf.sprintf "[value=%S]"
                (Wire.Event.response_codec.encode Domain.Event.Accepted);
            ]);
      case "every class is defined once, the platform's and the pages'"
        (fun () ->
          let names = List.map Page.Css.name Page.Css.all in
          Check.equal ~pp:(Show.list Fun.id)
            ~expected:(List.sort_uniq String.compare names)
            (List.sort String.compare names));
      case "the form styles define every class Forms names" (fun () ->
          mentions
            (List.assoc "form.css" Static.files)
            (List.map
               (fun c -> "." ^ c)
               Platform.Ui.Forms.Class.[ button; quiet; danger ]));
      case "a sign-in link encodes to a QR code with a download" (fun () ->
          match
            Platform.Ui.Qr.view ~words:Lang.en_gb.words ~label:"QR"
              ~file:"link.svg"
              "https://example.com/auth/12-0123456789abcdef0123456789abcdef"
          with
          | None -> Fail "not encoded"
          | Some qr ->
              mentions (render qr)
                [ "<svg"; "download=\"link.svg\""; "data:image/svg+xml" ]);
      case "query parameters are joined with & and encoded" (fun () ->
          Check.equal ~pp:Show.string
            ~expected:"/admin/households?from=25&q=a%20b%26c"
            (Path.to_string
            @@ Path.with_query
                 [ ("from", "25"); ("q", "a b&c") ]
                 (Path.link Path.admin_households ())));
      property "id routes parse what they link" household_id (fun id ->
          let path = Path.to_string (Path.link Path.admin_household id) in
          let param = List.nth (String.split_on_char '/' path) 3 in
          Path.parse Path.admin_household (fun _ -> param) = Some id);
      property "the security policy admits every frame an event shows" Gen.event
        (fun e ->
          let rec src = function
            | key :: value :: _ when String.ends_with ~suffix:" src=" key ->
                Some value
            | _ :: _ :: rest -> src rest
            | _ -> None
          in
          let sources =
            List.filter_map
              (fun tag ->
                match String.split_on_char '"' tag with
                | name :: _ as parts
                  when String.starts_with ~prefix:"iframe " name ->
                    src parts
                | _ -> None)
              (String.split_on_char '<'
                 (String.concat ""
                    (List.map render
                       (Page.Part.Event.view Lang.en_gb (Some "key")
                          { e with id = Domain.Event.Id 1 }))))
          in
          sources <> []
          && List.for_all
               (fun source ->
                 let u = Uri.of_string source in
                 List.mem
                   (Uri.to_string
                      (Uri.make ?scheme:(Uri.scheme u) ?host:(Uri.host u) ()))
                   Handler.Common.frames)
               sources);
      case "of_target drops the query string" (fun () ->
          Check.equal ~pp:Show.string ~expected:"/admin/households"
            (Path.to_string (Path.of_target "/admin/households?from=25")));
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
