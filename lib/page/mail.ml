open Tyxml.Html
module D = Domain
module Lists = Platform.Proof.Lists

type block =
  | Heading of string
  | Paragraph of string list
  | Rows of (string * string) list
  | Button of string * string

let style declarations = a_style (String.concat ";" declarations)
let ink = "color:#2a1924"

let block = function
  | Heading s ->
      h2 ~a:[ style [ "font-size:20px"; "margin:24px 0 4px" ] ] [ txt s ]
  | Paragraph [] -> p []
  | Paragraph (first :: rest) ->
      p (txt first :: List.concat_map (fun line -> [ br (); txt line ]) rest)
  | Rows rows ->
      table
        ~a:[ style [ "border-collapse:collapse"; "margin:8px 0" ] ]
        (List.map
           (fun (label, value) ->
             tr
               [
                 td
                   ~a:
                     [
                       style [ "padding:2px 16px 2px 0"; "vertical-align:top" ];
                     ]
                   [ txt label ];
                 td
                   ~a:[ style [ "padding:2px 0"; "vertical-align:top" ] ]
                   [ txt value ];
               ])
           rows)
  | Button (label, url) ->
      div
        [
          p
            [
              a
                ~a:
                  [
                    a_href url;
                    style
                      [
                        "display:inline-block";
                        "padding:12px 20px";
                        "background:#3e64b9";
                        "color:#fafcff";
                        "text-decoration:none";
                        "border-radius:4px";
                      ];
                  ]
                [ txt label ];
            ];
          p
            ~a:[ style [ "font-size:13px"; "word-break:break-all" ] ]
            [ a ~a:[ a_href url; style [ ink ] ] [ txt url ] ];
        ]

let html (l : Lang.t) subject blocks =
  Format.asprintf "%a" (pp ())
    (html
       ~a:[ a_lang (Language.tag l.language) ]
       (head
          (title (txt subject))
          [
            meta ~a:[ a_charset "utf-8" ] ();
            meta
              ~a:
                [
                  a_name "viewport";
                  a_content "width=device-width, initial-scale=1";
                ]
              ();
          ])
       (body
          ~a:[ style [ "margin:0"; "padding:24px 16px"; "background:#f1f5fe" ] ]
          [
            div
              ~a:
                [
                  style
                    [
                      "max-width:560px";
                      "margin:0 auto";
                      "font-family:Georgia,serif";
                      "font-size:16px";
                      "line-height:1.5";
                      ink;
                    ];
                ]
              (p
                 ~a:
                   [
                     style [ "font-size:26px"; "font-style:italic"; "margin:0" ];
                   ]
                 [ txt Common.Site.title ]
              :: List.map block blocks);
          ]))

let text blocks =
  String.concat "\n\n"
    (List.map
       (function
         | Heading s -> s
         | Paragraph lines -> String.concat "\n" lines
         | Rows rows ->
             String.concat "\n"
               (List.map (fun (label, value) -> label ^ ": " ^ value) rows)
         | Button (label, url) -> label ^ ":\n" ^ url)
       blocks)
  ^ "\n"

let message (l : Lang.t) ~subject ?(attachments = []) email (user : _ D.User.t)
    blocks : Platform.Mail.t =
  let blocks =
    Paragraph [ l.welcome.hello ~name:(D.Text.to_string user.first_name) ]
    :: blocks
    @ [ Paragraph [ l.mail.sign_off; Common.Site.title ] ]
  in
  {
    to_ = D.Contact.email_to_string email;
    subject;
    html = html l subject blocks;
    text = text blocks;
    attachments;
  }

let sign_in (l : Lang.t) ~url (link : _ D.Auth.link) user email =
  message l ~subject:l.mail.sign_in_subject email user
    ([ Paragraph [ l.mail.sign_in ]; Button (l.mail.enter, url) ]
    @ (match link.users with
      | { tail = []; _ } -> []
      | users ->
          [ Paragraph [ l.mail.shared ~names:(Record.Household.names users) ] ])
    @ [ Paragraph [ l.mail.keep ] ])

let event (l : Lang.t) answers (rows : D.Event.user Lists.non_empty) =
  let e = rows.head.event in
  Heading (D.Text.to_string (D.Localised.get l.language e.title))
  :: Paragraph [ Record.Event.schedule l e.schedule; Record.Event.location e ]
  :: List.map
       (fun (r : D.Event.user) ->
         Rows
           ((D.User.full_name r.user, Part.Response.label l r.response)
           :: Part.Question.display l
                (D.Form.questions (D.Event.forms [ r ]))
                answers r.user.id))
       (Lists.to_list rows)

let rsvp (l : Lang.t) ~url ~origin ~now user email (v : Core.Responses.view)
    events =
  let attachments, attached =
    match events with
    | [] -> ([], [])
    | events ->
        ( [
            Platform.Mail.
              {
                name = l.mail.calendar_file;
                kind = Calendar.media;
                content = Calendar.file l Calendar.london ~origin ~now events;
              };
          ],
          [ Paragraph [ l.mail.calendar ] ] )
  in
  message l ~subject:l.mail.rsvp_subject ~attachments email user
    ((Paragraph [ l.mail.rsvp ] :: List.concat_map (event l v.answers) v.events)
    @ attached
    @ [ Button (l.mail.enter, url) ])
