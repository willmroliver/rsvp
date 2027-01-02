open Tyxml.Html
open Platform.Ui
open Common

type area = Guest | Journey | Admin

let style = Css.layout

let stylesheets =
  List.map (Path.link Path.static)
    [
      "fonts.css";
      "vars.css";
      "colour.css";
      "style.css";
      "form.css";
      "animation.css";
    ]

let fonts =
  List.map (Path.link Path.static)
    [
      "lora-normal-latin.woff2";
      "cormorant-garamond-normal-latin.woff2";
      "cormorant-garamond-italic-latin.woff2";
    ]

let transition = Path.link Path.static "transition.js"

let scripts =
  List.map (Path.link Path.static)
    [ "copy.js"; "passkey.js"; "search.js"; "upload.js" ]

let favicon = "favicon.ico"

let favicons =
  List.map
    (fun (rel, file, a) -> (rel, Path.link Path.static file, a))
    [
      (`Icon, favicon, [ a_sizes (Some [ (32, 32) ]) ]);
      (`Icon, "favicon.svg", [ a_mime_type "image/svg+xml" ]);
      (`Other "apple-touch-icon", "apple-touch-icon.png", []);
    ]

let theme = "theme"
let language = "language"
let sidebar = "sidebar"

let guest_links (l : Lang.t) =
  [
    (l.nav.home, Path.link Path.home ());
    (l.nav.rsvp, Path.link Path.responses ());
    (l.nav.your_details, Path.link Path.profile ());
    (l.nav.photos, Path.link Path.albums ());
  ]

let admin_links (l : Lang.t) =
  [
    ( l.nav.people,
      [
        ( l.nav.guests,
          Icon.AccountGroupOutline,
          Path.link Path.admin_households () );
        (l.nav.responses, AccountCheckOutline, Path.link Path.admin_responses ());
        (l.nav.tags, TagOutline, Path.link Path.admin_tags ());
      ] );
    ( l.nav.plans,
      [
        (l.nav.events, CalendarOutline, Path.link Path.admin_events ());
        (l.nav.forms, ClipboardTextOutline, Path.link Path.admin_forms ());
      ] );
    ( l.nav.messages,
      [
        (l.nav.mails, EmailOutline, Path.link Path.admin_mails ());
        ( l.nav.preview_invitation,
          EmailOpenOutline,
          Path.link Path.admin_preview () );
        (l.nav.translations, Translate, Path.link Path.admin_translations ());
      ] );
    ( l.nav.gallery,
      [
        (l.nav.albums, ImageMultipleOutline, Path.link Path.admin_albums ());
        (l.nav.photos, ImageOutline, Path.link Path.admin_photos ());
      ] );
  ]

let theme_switch (ctx : Context.t) =
  let next, icon =
    match ctx.theme with
    | Light -> (Theme.Dark, Icon.WeatherNight)
    | Dark | Default -> (Theme.Light, Icon.WeatherSunny)
  in
  Forms.button_form ~csrf:ctx.csrf ~action:(Path.link Path.theme ())
    ~fields:
      [
        (theme, Theme.to_string next);
        (Encoding.Field.back, Path.to_string ctx.path);
      ]
    ~a:[ a_aria "label" [ ctx.lang.nav.switch_theme ] ]
    [ Icon.view icon ]

let flag language =
  Path.link Path.static
    (match (language : Language.t) with En_gb -> "gb.svg" | It -> "it.svg")

let flag_image language =
  img
    ~a:[ a_user_data "flag" "" ]
    ~src:(Path.to_string (flag language))
    ~alt:"" ()

let languages ?(a = []) (ctx : Context.t) =
  List.map
    (fun l ->
      Forms.button_form ~csrf:ctx.csrf
        ~action:(Path.link Path.language ())
        ~fields:
          [
            (language, Language.tag l);
            (Encoding.Field.back, Path.to_string ctx.path);
          ]
        ~a:
          ((a_lang (Language.tag l) :: a)
          @
          if l = ctx.lang.language then [ a_aria "current" [ "true" ] ] else []
          )
        [ flag_image l; txt (Language.name l) ])
    Language.all

let language_switch (ctx : Context.t) =
  [
    button
      ~a:
        [
          a_button_type `Button;
          a_popovertarget language;
          a_aria "label" [ ctx.lang.nav.language ];
        ]
      [ flag_image ctx.lang.language; Icon.view ChevronDown ];
    div ~a:[ a_id language; a_popover `Auto ] (languages ctx);
  ]

let theme_marker = function
  | Theme.Default -> []
  | theme ->
      [
        input
          ~a:
            [
              a_input_type `Checkbox;
              a_hidden `Hidden;
              a_id ("theme-" ^ Theme.to_string theme);
              a_checked ();
            ]
          ();
      ]

let current (ctx : Context.t) path =
  if Path.contains path ctx.path then [ a_aria "current" [ "page" ] ] else []

let links ctx items =
  ul
    (List.map
       (fun (text, path) ->
         li
           [
             a
               ~a:(a_href (Path.to_string path) :: current ctx path)
               [ txt text ];
           ])
       items)

let groups ctx groups =
  List.map
    (fun (group, items) ->
      section
        [
          h2 [ txt group ];
          ul
            (List.map
               (fun (text, icon, path) ->
                 li
                   [
                     a
                       ~a:(a_href (Path.to_string path) :: current ctx path)
                       [ Icon.view icon; txt text ];
                   ])
               items);
        ])
    groups

let account (ctx : Context.t) =
  let path = Path.link Path.choose () in
  Option.fold ~none:[]
    ~some:(fun _ ->
      [
        a
          ~a:
            (a_href (Path.to_string path)
            :: a_aria "label" [ ctx.lang.nav.switch_person ]
            :: current ctx path)
          [ Icon.view Account ];
      ])
    ctx.user

let admin_sidebar (ctx : Context.t) =
  let toggle action icon label =
    button
      ~a:
        [
          a_button_type `Button;
          a_popovertarget sidebar;
          a_popovertargetaction action;
          a_aria "label" [ label ];
        ]
      [ Icon.view icon ]
  in
  match ctx.user with
  | Some { role = Admin; _ } ->
      [
        div
          ~a:[ a_user_data "admin" "" ]
          [
            toggle `Toggle Menu ctx.lang.nav.admin;
            div
              ~a:[ a_id sidebar; a_popover `Auto ]
              (div
                 [
                   toggle `Hide Close ctx.lang.nav.close;
                   span [ txt ctx.lang.nav.admin ];
                 ]
              :: groups ctx (admin_links ctx.lang));
          ];
      ]
  | Some _ | None -> []

let nav (ctx : Context.t) =
  Tyxml.Html.nav
    (admin_sidebar ctx
    @ [
        a
          ~a:
            [
              a_href (Path.to_string (Path.link Path.home ()));
              a_user_data "brand" "";
            ]
          [ Part.Art.view ~alt:Site.title Signature ];
        links ctx (guest_links ctx.lang);
        div
          ~a:[ a_user_data "controls" "" ]
          (language_switch ctx @ [ theme_switch ctx ] @ account ctx);
      ])

let trail (ctx : Context.t) ?current crumbs =
  Tyxml.Html.nav
    ~a:[ a_user_data "trail" ""; a_aria "label" [ ctx.lang.nav.breadcrumb ] ]
    [
      ol
        (List.map
           (fun (text, path) ->
             li [ a ~a:[ a_href (Path.to_string path) ] [ txt text ] ])
           crumbs
        @ Option.fold ~none:[]
            ~some:(fun heading ->
              [ li ~a:[ a_aria "current" [ "page" ] ] [ heading ] ])
            current);
    ]

let headline ~area ~actions ~intro ~crumbs ctx title =
  let actions =
    match actions with
    | [] -> []
    | actions -> [ div ~a:[ a_user_data "actions" "" ] actions ]
  in
  match (area, crumbs) with
  | Admin, _ :: _ ->
      [
        div
          ~a:[ a_user_data "title" "" ]
          ((trail ctx ~current:(h1 [ txt title ]) crumbs :: actions) @ intro);
      ]
  | (Guest | Journey | Admin), _ ->
      (match crumbs with [] -> [] | crumbs -> [ trail ctx crumbs ])
      @ [
          div
            ~a:[ a_user_data "title" "" ]
            ((h1 [ txt title ] :: actions) @ intro);
        ]

let page ?(area = Guest) ?(actions = []) ?(intro = []) ?(crumbs = [])
    ~title:heading (ctx : Context.t) content =
  html
    ~a:[ a_lang (Language.tag ctx.lang.language) ]
    (head
       (title (txt (heading ^ " · " ^ Site.title)))
       (meta ~a:[ a_charset "utf-8" ] ()
        :: meta
             ~a:
               [
                 a_name "viewport";
                 a_content "width=device-width, initial-scale=1";
               ]
             ()
        :: meta ~a:[ a_name "color-scheme"; a_content "light dark" ] ()
        :: List.map
             (fun p -> link ~rel:[ `Stylesheet ] ~href:(Path.to_string p) ())
             (stylesheets @ [ ctx.stylesheet ])
       @ List.map
           (fun (rel, p, a) -> link ~rel:[ rel ] ~href:(Path.to_string p) ~a ())
           favicons
       @ script ~a:[ a_src (Path.to_string transition) ] (txt "")
         :: List.map
              (fun p ->
                script ~a:[ a_src (Path.to_string p); a_defer () ] (txt ""))
              scripts))
    (body
       ~a:
         [
           Css.cls style;
           a_user_data "area"
             (match area with Guest | Journey -> "guest" | Admin -> "admin");
         ]
       (theme_marker ctx.theme
       @ (match area with
         | Journey -> []
         | Guest | Admin -> [ header [ nav ctx ] ])
       @ (match area with
         | Guest | Journey ->
             List.map (Part.Art.view ~alt:"") [ Wisteria; Wisteria_drop ]
         | Admin -> [])
       @ [
           main
             (headline ~area ~actions ~intro ~crumbs ctx heading
             @ (match area with
               | Guest | Journey -> [ Ornament.view () ]
               | Admin -> [])
             @ List.map (Notice.view Success) ctx.notices
             @ content);
         ]))

let admin ?actions ?crumbs = page ?actions ?crumbs ~area:Admin
