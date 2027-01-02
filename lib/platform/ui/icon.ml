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
  | Text
  | FormatHeaderPound
  | CalendarOutline
  | EmailOpenOutline
  | AccountCheckOutline
  | Minus
  | ViewColumnOutline
  | RectangleOutline
  | SendOutline
  | ClipboardTextOutline
  | EmailOutline
  | FilterRemoveOutline
  | AutoFix
  | ChevronLeft
  | ChevronRight
  | ArrowLeft
  | ShieldAccountOutline
  | ShieldOffOutline
  | KeyRemove
  | ImageMultipleOutline
  | Upload
  | ImageOutline
  | Paperclip
  | AccountGroupOutline
  | Translate
  | ClockOutline
  | TagOutline
  | CheckboxMultipleMarkedOutline
  | CheckboxMultipleBlankOutline
  | Magnify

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
    Text;
    FormatHeaderPound;
    CalendarOutline;
    EmailOpenOutline;
    AccountCheckOutline;
    Minus;
    ViewColumnOutline;
    RectangleOutline;
    SendOutline;
    ClipboardTextOutline;
    EmailOutline;
    FilterRemoveOutline;
    AutoFix;
    ChevronLeft;
    ChevronRight;
    ArrowLeft;
    ShieldAccountOutline;
    ShieldOffOutline;
    KeyRemove;
    ImageMultipleOutline;
    Upload;
    ImageOutline;
    Paperclip;
    AccountGroupOutline;
    Translate;
    ClockOutline;
    TagOutline;
    CheckboxMultipleMarkedOutline;
    CheckboxMultipleBlankOutline;
    Magnify;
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
  | Text -> "icon-text"
  | FormatHeaderPound -> "icon-format-header-pound"
  | CalendarOutline -> "icon-calendar-outline"
  | EmailOpenOutline -> "icon-email-open-outline"
  | AccountCheckOutline -> "icon-account-check-outline"
  | Minus -> "icon-minus"
  | ViewColumnOutline -> "icon-view-column-outline"
  | RectangleOutline -> "icon-rectangle-outline"
  | SendOutline -> "icon-send-outline"
  | ClipboardTextOutline -> "icon-clipboard-text-outline"
  | EmailOutline -> "icon-email-outline"
  | FilterRemoveOutline -> "icon-filter-remove-outline"
  | AutoFix -> "icon-auto-fix"
  | ChevronLeft -> "icon-chevron-left"
  | ChevronRight -> "icon-chevron-right"
  | ArrowLeft -> "icon-arrow-left"
  | ShieldAccountOutline -> "icon-shield-account-outline"
  | ShieldOffOutline -> "icon-shield-off-outline"
  | KeyRemove -> "icon-key-remove"
  | ImageMultipleOutline -> "icon-image-multiple-outline"
  | Upload -> "icon-upload"
  | ImageOutline -> "icon-image-outline"
  | Paperclip -> "icon-paperclip"
  | AccountGroupOutline -> "icon-account-group-outline"
  | Translate -> "icon-translate"
  | ClockOutline -> "icon-clock-outline"
  | TagOutline -> "icon-tag-outline"
  | CheckboxMultipleMarkedOutline -> "icon-checkbox-multiple-marked-outline"
  | CheckboxMultipleBlankOutline -> "icon-checkbox-multiple-blank-outline"
  | Magnify -> "icon-magnify"

let style = Css.icon
let file = Digest.to_hex (Digest.string Sprite.svg) ^ ".svg"
let sprite = Http.Route.link Http.Route.sprite file

let view t =
  let class_name = Css.name style
  and href = Http.Route.to_string (Http.Route.with_fragment (id t) sprite) in
  let open Tyxml.Svg in
  Tyxml.Html.svg
    ~a:[ a_class [ class_name ]; Unsafe.string_attrib "aria-hidden" "true" ]
    [ use ~a:[ a_href href ] [] ]
