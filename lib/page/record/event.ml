open Platform.Ui
open Domain.Event
module Calendar = Domain.Calendar

let weekday : Calendar.weekday -> string = function
  | Monday -> "Monday"
  | Tuesday -> "Tuesday"
  | Wednesday -> "Wednesday"
  | Thursday -> "Thursday"
  | Friday -> "Friday"
  | Saturday -> "Saturday"
  | Sunday -> "Sunday"

let months =
  "January February March April May June July August September October \
   November December" |> String.split_on_char ' '

let date (d : Calendar.date) =
  Printf.sprintf "%s %d %s %d"
    (weekday (Calendar.weekday d))
    (d.day :> int)
    (List.nth months (Calendar.Month.to_int d.month - 1))
    (Calendar.Year.to_int d.year)

let time (t : Calendar.time) =
  Printf.sprintf "%02d:%02d"
    (Calendar.Hour.to_int t.hour)
    (Calendar.Minute.to_int t.minute)

let schedule ({ from; until } : Calendar.span) =
  if from.date = until.date then
    Printf.sprintf "%s, %s – %s" (date from.date) (time from.time)
      (time until.time)
  else
    Printf.sprintf "%s, %s – %s, %s" (date from.date) (time from.time)
      (date until.date) (time until.time)

let label : type a. a field -> string = function
  | Title -> "Title"
  | Schedule -> "When"
  | Venue -> "Venue"
  | Description -> "Details"

let widget : type a. a field -> a Widget.t = function
  | Title -> Input { kind = Text; placeholder = "e.g. Ceremony" }
  | Schedule -> Span { from = "Starts"; until = "Ends" }
  | Venue -> Input { kind = Text; placeholder = "e.g. St Mary's Church" }
  | Description -> Area { placeholder = "Anything guests should know" }

let show : type a. a field -> a -> string = function
  | Title -> Domain.Text.to_string
  | Schedule -> schedule
  | Venue -> Domain.Text.to_string
  | Description -> Platform.Ui.Spec.optional Domain.Text.to_string

include Platform.Ui.Spec.Make (struct
  include Domain.Event
  include Wire.Event.Model

  let label = label
  let widget = widget
  let show = show
end)
