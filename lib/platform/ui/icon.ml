type t =
  | Account
  | Pencil
  | TrashCanOutline
  | WeatherSunny
  | WeatherNight
  | Plus
  | Check
  | Close
  | ChevronUp
  | ChevronDown
  | ArrowRight
  | ContentCopy
  | Download
  | AlertCircleOutline
  | HomeOutline
  | Apple
  | GoogleMaps
  | Google
  | CalendarPlusOutline
  | MapOutline
  | Menu

let all =
  [
    Account;
    Pencil;
    TrashCanOutline;
    WeatherSunny;
    WeatherNight;
    Plus;
    Check;
    Close;
    ChevronUp;
    ChevronDown;
    ArrowRight;
    ContentCopy;
    Download;
    AlertCircleOutline;
    HomeOutline;
    Apple;
    GoogleMaps;
    Google;
    CalendarPlusOutline;
    MapOutline;
    Menu;
  ]

let id = function
  | Account -> "icon-account"
  | Pencil -> "icon-pencil"
  | TrashCanOutline -> "icon-trash-can-outline"
  | WeatherSunny -> "icon-weather-sunny"
  | WeatherNight -> "icon-weather-night"
  | Plus -> "icon-plus"
  | Check -> "icon-check"
  | Close -> "icon-close"
  | ChevronUp -> "icon-chevron-up"
  | ChevronDown -> "icon-chevron-down"
  | ArrowRight -> "icon-arrow-right"
  | ContentCopy -> "icon-content-copy"
  | Download -> "icon-download"
  | AlertCircleOutline -> "icon-alert-circle-outline"
  | HomeOutline -> "icon-home-outline"
  | Apple -> "icon-apple"
  | GoogleMaps -> "icon-google-maps"
  | Google -> "icon-google"
  | CalendarPlusOutline -> "icon-calendar-plus-outline"
  | MapOutline -> "icon-map-outline"
  | Menu -> "icon-menu"

let style = Css.icon
let sprite = Http.Route.link Http.Route.static "icons.svg"

let view ?(large = false) t =
  let class_name = Css.name style
  and href = Http.Route.(to_string (with_fragment (id t) sprite)) in
  let open Tyxml.Svg in
  Tyxml.Html.svg
    ~a:
      ([ a_class [ class_name ]; Unsafe.string_attrib "aria-hidden" "true" ]
      @ if large then [ Unsafe.string_attrib "data-size" "lg" ] else [])
    [ use ~a:[ a_href href ] [] ]
