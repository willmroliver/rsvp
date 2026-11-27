open Tyxml.Html
open Html
open Common

let style =
  Style.make "layout"
    {css|
      & > header {
        position: sticky;
        inset-block-start: 0;
        z-index: 100;
        padding: var(--p-md) var(--p-lg);
        border-block-end: var(--bw) solid var(--border);
        background: color-mix(in oklch, var(--surface) 20%, transparent);
        backdrop-filter: blur(8px);
      }

      & > header nav {
        display: flex;
        align-items: center;
        gap: var(--gap-lg);
      }

      & > header nav > form { margin-inline-start: auto; }

      & > main {
        display: flex;
        flex-direction: column;
        gap: var(--gap-xl);
        inline-size: min(100%, var(--content-w));
        margin-inline: auto;
        padding: var(--p-2xl) var(--p-lg);
      }

      &[data-wide] > main { inline-size: 100%; }
    |css}

let stylesheets =
  [
    "/static/fonts.css";
    "/static/vars.css";
    "/static/colour.css";
    "/static/style.css";
    "/static/form.css";
    "/static/animation.css";
  ]

let links =
  [
    ("Home", Path.link Path.home ());
    ("RSVP", Path.link Path.rsvp ());
    ("Guests", Path.link Path.admin_users ());
    ("Responses", Path.link Path.admin_rsvps ());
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

let nav (ctx : Context.t) =
  Tyxml.Html.nav
    [
      ul
        (List.map
           (fun (text, path) ->
             li
               [
                 a
                   ~a:
                     (a_href (Path.to_string path)
                     ::
                     (if path = ctx.path then [ a_aria "current" [ "page" ] ]
                      else []))
                   [ txt text ];
               ])
           links);
      theme_switch ctx;
    ]

let page ?(wide = false) ~title:heading (ctx : Context.t) content =
  html
    ~a:[ a_lang "en-GB" ]
    (head
       (title (txt (heading ^ " · RSVP")))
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
            (fun href -> link ~rel:[ `Stylesheet ] ~href ())
            (stylesheets @ [ Path.to_string ctx.stylesheet ])))
    (body
       ~a:(Style.cls style :: (if wide then [ a_user_data "wide" "" ] else []))
       (theme_marker ctx.theme
       @ [ header [ nav ctx ]; main (h1 [ txt heading ] :: content) ]))
