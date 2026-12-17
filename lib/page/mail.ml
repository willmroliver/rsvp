open Tyxml.Html
module D = Domain
module Lists = Platform.Proof.Lists

type block =
  | Heading of string * string list
  | Paragraph of string list
  | Rows of (string * string) Lists.non_empty
  | Button of string * string

module Colour = struct
  let bg = "#f1f5fe"
  let surface = "#fcfdff"
  let border = "#e1dfe3"
  let text = "#2a1924"
  let text_muted = "#64525d"
  let accent = "#3e64b9"
  let on_accent = "#fafcff"
  let ornament = "#bd6700"
  let rule = "#daab73"
end

module Space = struct
  let xs = 4
  let sm = 8
  let md = 12
  let lg = 16
  let xl = 24
  let xxl = 40
end

let column = 560
let signature = "signature-mail.png"

let px sizes =
  String.concat " " (List.map (fun n -> string_of_int n ^ "px") sizes)

module Font = struct
  let family = "font-family:Lora,Georgia,serif"

  let display size =
    [
      "font-family:'Cormorant Garamond',Lora,Georgia,serif";
      "font-size:" ^ px [ size ];
      "font-style:italic";
      "font-weight:500";
      "line-height:1.2";
      "color:" ^ Colour.text;
    ]

  let title = display 40
  let heading = display 26

  let body =
    [ family; "font-size:16px"; "line-height:1.6"; "color:" ^ Colour.text ]

  let small =
    [
      family; "font-size:14px"; "line-height:1.5"; "color:" ^ Colour.text_muted;
    ]
end

let style declarations = a_style (String.concat ";" declarations)
let margin sides = "margin:" ^ px sides
let padding sides = "padding:" ^ px sides
let hairline colour = "1px solid " ^ colour
let outlook html = tot (Tyxml.Xml.comment ("[if mso]>" ^ html ^ "<![endif]"))

let cell ?(a = []) declarations content =
  td ~a:(style declarations :: a) content

let presentation ?(a = []) declarations rows =
  table
    ~a:
      (a_role [ "presentation" ]
      :: style ("border-collapse:collapse" :: declarations)
      :: a)
    rows

let lines = function
  | [] -> []
  | first :: rest ->
      txt first :: List.concat_map (fun line -> [ br (); txt line ]) rest

let ornament =
  let rule =
    cell
      [ "width:50%"; "vertical-align:middle" ]
      [ div ~a:[ style [ "border-top:" ^ hairline Colour.rule ] ] [] ]
  in
  presentation
    ~a:[ Unsafe.string_attrib "align" "center"; a_aria "hidden" [ "true" ] ]
    [ "width:288px"; "max-width:100%"; "margin:0 auto" ]
    [
      tr
        [
          rule;
          cell
            [
              padding Space.[ 0; md ];
              "font-size:24px";
              "line-height:1";
              "color:" ^ Colour.ornament;
            ]
            [ txt Platform.Ui.Ornament.glyph ];
          rule;
        ];
    ]

let block = function
  | Heading (title, details) ->
      [
        h2
          ~a:
            [
              style
                (margin Space.[ lg; 0; xs ]
                :: padding Space.[ xl; 0; 0 ]
                :: ("border-top:" ^ hairline Colour.rule)
                :: "text-align:center" :: Font.heading);
            ]
          [ txt title ];
        p
          ~a:
            [
              style
                (margin Space.[ 0; 0; lg ] :: "text-align:center" :: Font.small);
            ]
          (lines details);
      ]
  | Paragraph content ->
      [ p ~a:[ style (margin Space.[ lg; 0 ] :: Font.body) ] (lines content) ]
  | Rows { head = name, response; tail } ->
      let top declarations =
        cell
          (padding Space.[ md; 0 ]
          :: ("border-top:" ^ hairline Colour.border)
          :: (declarations @ Font.body))
      in
      [
        presentation [ "width:100%" ]
          (tr
             [
               top [ "font-weight:600" ] [ txt name ];
               top
                 [
                   "padding-left:" ^ px [ Space.lg ];
                   "text-align:right";
                   "font-style:italic";
                 ]
                 [ txt response ];
             ]
          :: List.map
               (fun (prompt, answer) ->
                 tr
                   [
                     cell
                       ~a:[ a_colspan 2 ]
                       [
                         padding Space.[ 0; 0; sm; lg ];
                         "border-left:" ^ hairline Colour.rule;
                       ]
                       [
                         p
                           ~a:[ style ("margin:0" :: Font.small) ]
                           [ txt prompt ];
                         p ~a:[ style ("margin:0" :: Font.body) ] [ txt answer ];
                       ];
                   ])
               tail);
      ]
  | Button (label, url) ->
      [
        presentation
          [ margin Space.[ lg; 0; sm ] ]
          [
            tr
              [
                cell
                  [
                    "background-color:" ^ Colour.accent;
                    "border-radius:2px";
                    "mso-padding-alt:" ^ px Space.[ md; xl ];
                  ]
                  [
                    a
                      ~a:
                        [
                          a_href url;
                          style
                            [
                              "display:inline-block";
                              padding Space.[ md; xl ];
                              "color:" ^ Colour.on_accent;
                              Font.family;
                              "font-size:13px";
                              "font-weight:600";
                              "letter-spacing:0.12em";
                              "text-transform:uppercase";
                              "text-decoration:none";
                            ];
                        ]
                      [ txt label ];
                  ];
              ];
          ];
        p
          ~a:
            [
              style
                (margin Space.[ 0; 0; lg ]
                :: "word-break:break-all" :: Font.small);
            ]
          [
            a ~a:[ a_href url; style [ "color:" ^ Colour.accent ] ] [ txt url ];
          ];
      ]

let html (l : Lang.t) ~origin ~subject ~preview blocks =
  let language = [ a_lang (Language.tag l.language); a_dir `Ltr ] in
  let rows =
    [
      cell
        [ padding Space.[ 0; 0; md ] ]
        [
          h1
            ~a:[ style ("margin:0" :: "text-align:center" :: Font.title) ]
            [ txt Common.Site.title ];
        ];
      cell [ padding Space.[ 0; 0; xl ] ] [ ornament ];
      cell
        [
          padding [ Space.xl ];
          "border:" ^ hairline Colour.border;
          "border-radius:4px";
          "background-color:" ^ Colour.surface;
        ]
        (List.concat_map block blocks);
      cell
        [ padding Space.[ xl; 0; 0 ]; "text-align:center" ]
        [
          p
            ~a:[ style ("margin:0" :: "font-style:italic" :: Font.small) ]
            [ txt l.mail.sign_off ];
          p
            ~a:[ style [ margin Space.[ md; 0; 0 ]; "line-height:0" ] ]
            [
              img
                ~src:
                  (Uri.to_string
                     (Path.absolute origin (Path.link Path.mail_signature ())))
                ~alt:l.home.signature
                ~a:
                  [
                    a_width 200;
                    a_height 135;
                    style
                      ([
                         "width:200px";
                         "max-width:100%";
                         "height:auto";
                         "border:" ^ hairline Colour.rule;
                         "border-radius:2px";
                       ]
                      @ Font.heading);
                  ]
                ();
            ];
        ];
    ]
  in
  Format.asprintf "%a" (pp ())
    (html ~a:language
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
            meta ~a:[ a_name "color-scheme"; a_content "light only" ] ();
            meta
              ~a:[ a_name "supported-color-schemes"; a_content "light only" ]
              ();
            meta ~a:[ a_name "x-apple-disable-message-reformatting" ] ();
          ])
       (body
          ~a:[ style [ "margin:0"; "background-color:" ^ Colour.bg ] ]
          [
            div
              ~a:
                [
                  style
                    [
                      "display:none";
                      "max-height:0";
                      "overflow:hidden";
                      "mso-hide:all";
                    ];
                ]
              [
                txt
                  (preview
                  ^ String.concat ""
                      (List.init 64 (Fun.const "\u{200C}\u{00A0}")));
              ];
            presentation ~a:language
              [ "width:100%"; "background-color:" ^ Colour.bg ]
              [
                tr
                  [
                    cell
                      [ padding Space.[ xxl; lg ] ]
                      [
                        outlook
                          (Printf.sprintf
                             {|<table role="presentation" align="center" width="%d"><tr><td>|}
                             column);
                        presentation
                          [
                            "width:100%";
                            "max-width:" ^ px [ column ];
                            "margin:0 auto";
                          ]
                          (List.map (fun row -> tr [ row ]) rows);
                        outlook "</td></tr></table>";
                      ];
                  ];
              ];
          ]))

let text (l : Lang.t) blocks =
  String.concat "\n\n"
    (List.map
       (function
         | Heading (title, details) -> String.concat "\n" (title :: details)
         | Paragraph lines -> String.concat "\n" lines
         | Rows { head; tail } ->
             let row (label, value) = label ^ ": " ^ value in
             String.concat "\n"
               (row head :: List.map (fun r -> "  " ^ row r) tail)
         | Button (label, url) -> label ^ ":\n" ^ url)
       blocks
    @ [ Platform.Ui.Ornament.glyph; l.mail.sign_off ^ "\n" ^ Common.Site.title ]
    )
  ^ "\n"

let message (l : Lang.t) ~origin ~subject ~preview ?(attachments = []) email
    (user : _ D.User.t) blocks : Platform.Mail.t =
  let blocks =
    Paragraph [ l.welcome.hello ~name:(D.Text.to_string user.first_name) ]
    :: Paragraph [ preview ] :: blocks
  in
  {
    to_ = D.Contact.email_to_string email;
    subject;
    html = html l ~origin ~subject ~preview blocks;
    text = text l blocks;
    attachments;
  }

let sign_in (l : Lang.t) ~origin ~url (link : _ D.Auth.link) user email =
  message l ~origin ~subject:l.mail.sign_in_subject ~preview:l.mail.sign_in
    email user
    (Button (l.mail.enter, url)
     ::
     (match link.users with
     | { tail = []; _ } -> []
     | users ->
         [ Paragraph [ l.mail.shared ~names:(Record.Household.names users) ] ])
    @ [ Paragraph [ l.mail.keep ] ])

let event (l : Lang.t) answers (rows : D.Event.user Lists.non_empty) =
  let e = rows.head.event in
  Heading
    ( D.Text.local l.language e.title,
      [
        Record.Event.schedule l e.schedule;
        D.Text.to_string e.venue;
        Record.Address.lines e.address;
      ] )
  :: List.map
       (fun (r : D.Event.user) ->
         Rows
           (Lists.make
              (D.User.full_name r.user, Part.Response.label l r.response)
              (Part.Question.display l
                 (D.Form.questions (D.Event.forms [ r ]))
                 answers r.user.id)))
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
  message l ~origin ~subject:l.mail.rsvp_subject ~preview:l.mail.rsvp
    ~attachments email user
    (List.concat_map (event l v.answers) v.events
    @ attached
    @ [ Button (l.mail.enter, url) ])
