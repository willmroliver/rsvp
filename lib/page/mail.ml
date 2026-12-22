open Tyxml.Html
module D = Domain
module Lists = Proof.Lists

type block =
  | Heading of string * string list
  | Header of D.Mail.level * string
  | Paragraph of string list
  | Rows of (string * string) Lists.non_empty
  | Button of string * string
  | Image of { src : string; alt : string; dims : D.Photo.dims }
  | Divider
  | Columns of block list Lists.non_empty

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

  let header = function
    | D.Mail.H1 -> display 32
    | H2 -> heading
    | H3 -> display 22
    | H4 -> display 19
    | H5 -> display 17
    | H6 -> display 16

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

let rec block = function
  | Header (level, title) ->
      let a = [ style (margin Space.[ lg; 0; sm ] :: Font.header level) ] in
      [
        (match level with
        | D.Mail.H1 -> h1 ~a [ txt title ]
        | H2 -> h2 ~a [ txt title ]
        | H3 -> h3 ~a [ txt title ]
        | H4 -> h4 ~a [ txt title ]
        | H5 -> h5 ~a [ txt title ]
        | H6 -> h6 ~a [ txt title ]);
      ]
  | Divider -> [ div ~a:[ style [ margin Space.[ lg; 0 ] ] ] [ ornament ] ]
  | Columns columns ->
      let width = "width:" ^ string_of_int (100 / Lists.length columns) ^ "%" in
      [
        presentation [ "width:100%" ]
          [
            tr
              (List.map
                 (fun column ->
                   cell
                     [ width; "vertical-align:top"; padding Space.[ 0; sm ] ]
                     (List.concat_map block column))
                 (Lists.to_list columns));
          ];
      ]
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
  | Image { src; alt; dims } ->
      let width = min column dims.width in
      [
        img ~src ~alt
          ~a:
            [
              a_width width;
              a_height (dims.height * width / max 1 dims.width);
              style
                [
                  "display:block";
                  "width:100%";
                  "max-width:" ^ px [ width ];
                  "height:auto";
                  "border-radius:4px";
                  margin Space.[ lg; 0 ];
                ];
            ]
          ();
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
                      ([ "width:200px"; "max-width:100%"; "height:auto" ]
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

let rec plain = function
  | Heading (title, details) -> [ String.concat "\n" (title :: details) ]
  | Header (_, title) -> [ title ]
  | Paragraph lines -> [ String.concat "\n" lines ]
  | Rows { head; tail } ->
      let row (label, value) = label ^ ": " ^ value in
      [ String.concat "\n" (row head :: List.map (fun r -> "  " ^ row r) tail) ]
  | Button (label, url) -> [ label ^ ":\n" ^ url ]
  | Image { alt; _ } -> [ "[" ^ alt ^ "]" ]
  | Divider -> [ Platform.Ui.Ornament.glyph ]
  | Columns columns ->
      List.concat_map (List.concat_map plain) (Lists.to_list columns)

let text (l : Lang.t) blocks =
  String.concat "\n\n"
    (List.concat_map plain blocks
    @ [ Platform.Ui.Ornament.glyph; l.mail.sign_off ^ "\n" ^ Common.Site.title ]
    )
  ^ "\n"

let shared (l : Lang.t) (link : _ D.Auth.link) =
  match link.users with
  | { tail = []; _ } -> []
  | users ->
      [
        Paragraph
          [ l.mail.invitation_is_for ~names:(Record.Household.names users) ];
      ]

let card (l : Lang.t) (e : _ D.Event.t) =
  Heading
    ( D.Text.local l.language e.title,
      [
        Record.Event.schedule l e.schedule;
        D.Text.to_string e.venue;
        Record.Address.lines e.address;
      ] )

let event (l : Lang.t) answers (rows : D.Event.user Lists.non_empty) =
  card l rows.head.event
  :: List.map
       (fun (r : D.Event.user) ->
         Rows
           (Lists.make
              (D.User.full_name r.user, Part.Response.label l r.response)
              (Part.Question.display l
                 (D.Form.questions (D.Event.forms [ r ]))
                 answers r.user.id)))
       (Lists.to_list rows)

let cid (p : _ D.Photo.t) = "photo-" ^ string_of_int (D.Photo.id_to_int p.id)
let size = D.Photo.Sm
let attached = D.Photo.Lg

let photo_alt (l : Lang.t) (p : _ D.Photo.t) =
  Option.fold ~none:l.photos.photo ~some:D.Text.to_string p.caption

let album (l : Lang.t) ~url (a : _ D.Photo.Album.t) =
  let title = D.Text.local l.language a.title
  and link = url (Some (Path.link Path.album_view a.id)) in
  match a.access with
  | Hidden -> []
  | Viewing -> [ Button (l.mail.see_the_photos ~title, link) ]
  | Sharing -> [ Button (l.mail.add_your_photos ~title, link) ]

let rec content (l : Lang.t) ~url ~image ~events ~forms ~photos ~albums
    (r : Core.Mails.recipient) = function
  | D.Mail.Divider -> ([ Divider ], [])
  | Text (t : (_, D.Text.t) D.Localised.text) ->
      ( [
          Paragraph (String.split_on_char '\n' (D.Text.local l.language t.text));
        ],
        [] )
  | Header (level, (t : (_, D.Text.t) D.Localised.text)) ->
      ([ Header (level, D.Text.local l.language t.text) ], [])
  | Event id -> (
      match List.find_opt (fun (e : _ D.Event.t) -> e.id = id) events with
      | Some e -> ([ card l e ], [ e ])
      | None -> ([], []))
  | Form id -> (
      match List.find_opt (fun (f : _ D.Form.t) -> f.id = id) forms with
      | Some f ->
          ( [
              Button
                ( l.mail.fill_in ~title:(D.Text.local l.language f.title),
                  url (Some (Path.link Path.answers id)) );
            ],
            [] )
      | None -> ([], []))
  | Photo id -> (
      match List.find_opt (fun (p : _ D.Photo.t) -> p.id = id) photos with
      | Some p ->
          ( [
              Image
                {
                  src = image p;
                  alt = photo_alt l p;
                  dims = D.Photo.fit size p.dims;
                };
            ],
            [] )
      | None -> ([], []))
  | Attachment _ -> ([], [])
  | Album id ->
      ( Option.fold ~none:[] ~some:(album l ~url)
          (List.find_opt (fun (a : _ D.Photo.Album.t) -> a.id = id) albums),
        [] )
  | Invite ->
      (Button (l.mail.open_your_invitation, url None) :: shared l r.link, [])
  | Replies ->
      (List.concat_map (event l r.replies.answers) r.replies.events, r.joined)
  | Row children ->
      let parts =
        Lists.map
          (content l ~url ~image ~events ~forms ~photos ~albums r)
          children
      in
      ( [ Columns (Lists.map fst parts) ],
        List.concat_map snd (Lists.to_list parts) )
  | Col children ->
      let parts =
        List.map
          (content l ~url ~image ~events ~forms ~photos ~albums r)
          (Lists.to_list children)
      in
      (List.concat_map fst parts, List.concat_map snd parts)

let code (l : Lang.t) ~origin email codes : Platform.Mail.t =
  let subject = l.sign_in.code_email_subject in
  let blocks =
    Paragraph [ l.sign_in.code_email_intro ]
    ::
    (match codes with
    | [ (_, code) ] -> [ Header (D.Mail.H1, code) ]
    | people ->
        Option.fold ~none:[]
          ~some:(fun rows -> [ Rows rows ])
          (Lists.of_list people))
    @ [
        Paragraph
          [
            l.sign_in.code_expires
              ~minutes:(string_of_int (D.Code.lifetime / 60));
          ];
      ]
  in
  {
    to_ = D.Contact.email_to_string email;
    subject;
    html = html l ~origin ~subject ~preview:l.sign_in.code_email_intro blocks;
    text = text l blocks;
    attachments = [];
  }

let files (l : Lang.t) ~files (m : (_, _) D.Mail.t) =
  List.filter_map
    (fun node ->
      match node with
      | D.Mail.Photo id ->
          Option.map
            (fun ((p : _ D.Photo.t), content) ->
              Platform.Mail.
                {
                  name = cid p ^ ".jpeg";
                  kind = Wire.Photo.kind Jpeg;
                  content;
                  disposition = Inline (cid p);
                })
            (List.find_opt
               (fun ((p : _ D.Photo.t), _) -> p.id = id)
               (fst files))
      | Attachment id ->
          Option.map
            (fun ((p : _ D.Photo.t), content) ->
              Platform.Mail.
                {
                  name =
                    l.mail.photo_file
                      ~number:(string_of_int (D.Photo.id_to_int p.id));
                  kind = Wire.Photo.kind Jpeg;
                  content;
                  disposition = Attached;
                })
            (List.find_opt
               (fun ((p : _ D.Photo.t), _) -> p.id = id)
               (snd files))
      | Divider | Text _ | Header _ | Event _ | Form _ | Album _ | Invite
      | Replies | Row _ | Col _ ->
          None)
    (D.Mail.nodes m.content)

let compose (l : Lang.t) ~origin ~now ~url ~image ~events ~forms ~photos ~albums
    ~files:fetched (r : Core.Mails.recipient) (m : (_, _) D.Mail.t) :
    Platform.Mail.t =
  let blocks, attached =
    content l ~url ~image ~events ~forms ~photos ~albums r m.content
  in
  let attachments, note =
    match
      List.sort_uniq (fun (a : _ D.Event.t) b -> compare a.id b.id) attached
    with
    | [] -> ([], [])
    | events ->
        ( [
            Platform.Mail.
              {
                name = l.mail.calendar_file;
                kind = Calendar.media;
                content = Calendar.file l Calendar.london ~origin ~now events;
                disposition = Attached;
              };
          ],
          [ Paragraph [ l.mail.events_attached ] ] )
  in
  let subject = D.Text.local l.language m.subject in
  let preview =
    match D.Mail.texts m.content with
    | (t : (_, D.Text.t) D.Localised.text) :: _ ->
        D.Text.local l.language t.text
    | [] -> subject
  in
  let blocks =
    Paragraph [ l.welcome.hello ~name:(D.Text.to_string r.user.first_name) ]
    :: blocks
    @ note
  in
  {
    to_ = D.Contact.email_to_string r.email;
    subject;
    html = html l ~origin ~subject ~preview blocks;
    text = text l blocks;
    attachments = attachments @ files l ~files:fetched m;
  }
