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

let guest_links =
  [
    ("Home", Path.link Path.home ());
    ("RSVP", Path.link Path.responses ());
    ("Your details", Path.link Path.profile ());
  ]

let admin_links =
  [
    ("Guests", Path.link Path.admin_households ());
    ("Events", Path.link Path.admin_events ());
    ("Forms", Path.link Path.admin_forms ());
    ("Responses", Path.link Path.admin_responses ());
  ]

let theme_switch (ctx : Context.t) =
  let next, icon =
    match ctx.theme with
    | Light -> (Theme.Dark, Icon.WeatherNight)
    | Dark | Default -> (Theme.Light, Icon.WeatherSunny)
  in
  Forms.button_form ~csrf:ctx.csrf ~action:(Path.link Path.theme ())
    ~fields:
      [ ("theme", Theme.to_string next); ("back", Path.to_string ctx.path) ]
    ~a:[ a_aria "label" [ "Switch theme" ] ]
    [ Icon.view icon ]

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
       links ctx guest_links;
     ]
    @ (match ctx.user with
      | Some { admin = true; _ } ->
          [
            links
              ~a:[ a_user_data "admin" ""; a_aria "label" [ "Admin" ] ]
              ctx admin_links;
          ]
      | Some _ | None -> [])
    @ Option.fold ~none:[]
        ~some:(fun (u : _ Domain.User.t) ->
          [
            links
              ~a:[ a_aria "label" [ "Not you? Switch person" ] ]
              ctx
              [ (Domain.Text.to_string u.first_name, Path.link Path.choose ()) ];
          ])
        ctx.user
    @ [ theme_switch ctx ])

let page ?(area = Guest) ?(wide = false) ?(actions = []) ~title:heading
    (ctx : Context.t) content =
  html
    ~a:[ a_lang "en-GB" ]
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
