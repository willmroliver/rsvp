open Tyxml.Html
open Platform.Ui
open Common

type area = Guest | Admin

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

let scripts = List.map (Path.link Path.static) [ "copy.js" ]
let back = "back"
let theme = "theme"
let language = "language"

let guest_links (l : Lang.t) =
  [
    (l.nav.home, Path.link Path.home ());
    (l.nav.rsvp, Path.link Path.responses ());
    (l.nav.details, Path.link Path.profile ());
  ]

let admin_links (l : Lang.t) =
  [
    (l.nav.guests, Path.link Path.admin_households ());
    (l.nav.events, Path.link Path.admin_events ());
    (l.nav.forms, Path.link Path.admin_forms ());
    (l.nav.responses, Path.link Path.admin_responses ());
    (l.nav.translations, Path.link Path.admin_translations ());
  ]

let theme_switch (ctx : Context.t) =
  let next, icon =
    match ctx.theme with
    | Light -> (Theme.Dark, Icon.WeatherNight)
    | Dark | Default -> (Theme.Light, Icon.WeatherSunny)
  in
  Forms.button_form ~csrf:ctx.csrf ~action:(Path.link Path.theme ())
    ~fields:[ (theme, Theme.to_string next); (back, Path.to_string ctx.path) ]
    ~a:[ a_aria "label" [ ctx.lang.nav.theme ] ]
    [ Icon.view icon ]

let language_switch (ctx : Context.t) =
  List.filter_map
    (fun other ->
      if other = ctx.lang.language then None
      else
        let l = Lang.get other in
        Some
          (Forms.button_form ~csrf:ctx.csrf
             ~action:(Path.link Path.language ())
             ~fields:
               [
                 (language, Language.tag other); (back, Path.to_string ctx.path);
               ]
             ~a:[ a_lang (Language.tag other); a_class [ "quiet" ] ]
             [ txt l.this_language ]))
    Language.all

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

let links ?(a = []) (ctx : Context.t) items =
  ul ~a
    (List.map
       (fun (text, path) ->
         li
           [
             Tyxml.Html.a
               ~a:
                 (a_href (Path.to_string path)
                 ::
                 (if Path.within path ctx.path then
                    [ a_aria "current" [ "page" ] ]
                  else []))
               [ txt text ];
           ])
       items)

let nav (ctx : Context.t) =
  Tyxml.Html.nav
    ([
       a
         ~a:
           [
             a_href (Path.to_string (Path.link Path.home ()));
             a_user_data "brand" "";
           ]
         [ txt Site.title ];
       links ctx (guest_links ctx.lang);
     ]
    @ (match ctx.user with
      | Some { admin = true; _ } ->
          [
            links
              ~a:
                [
                  a_user_data "admin" ""; a_aria "label" [ ctx.lang.nav.admin ];
                ]
              ctx (admin_links ctx.lang);
          ]
      | Some _ | None -> [])
    @ Option.fold ~none:[]
        ~some:(fun (u : _ Domain.User.t) ->
          [
            links
              ~a:[ a_aria "label" [ ctx.lang.nav.person ] ]
              ctx
              [ (Domain.Text.to_string u.first_name, Path.link Path.choose ()) ];
          ])
        ctx.user
    @ language_switch ctx
    @ [ theme_switch ctx ])

let page ?(area = Guest) ?(wide = false) ?(actions = []) ~title:heading
    (ctx : Context.t) content =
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
           (fun p ->
             script ~a:[ a_src (Path.to_string p); a_defer () ] (txt ""))
           scripts))
    (body
       ~a:
         (Css.cls style
         :: a_user_data "area"
              (match area with Guest -> "guest" | Admin -> "admin")
         :: (if wide then [ a_user_data "wide" "" ] else []))
       (theme_marker ctx.theme
       @ [
           header [ nav ctx ];
           main
             (div ~a:[ a_user_data "title" "" ] (h1 [ txt heading ] :: actions)
              :: (match area with Guest -> [ Ornament.view () ] | Admin -> [])
             @ List.map (Notice.view Success) ctx.notices
             @ content);
         ]))

let admin ?wide ?actions = page ?wide ?actions ~area:Admin
