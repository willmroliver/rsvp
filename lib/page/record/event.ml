open Platform.Ui
open Domain.Event
module Calendar = Domain.Calendar

let weekday (l : Lang.t) : Calendar.weekday -> string = function
  | Monday -> l.day.monday
  | Tuesday -> l.day.tuesday
  | Wednesday -> l.day.wednesday
  | Thursday -> l.day.thursday
  | Friday -> l.day.friday
  | Saturday -> l.day.saturday
  | Sunday -> l.day.sunday

let months (l : Lang.t) =
  [
    l.month.january;
    l.month.february;
    l.month.march;
    l.month.april;
    l.month.may;
    l.month.june;
    l.month.july;
    l.month.august;
    l.month.september;
    l.month.october;
    l.month.november;
    l.month.december;
  ]

let date (l : Lang.t) (d : Calendar.date) =
  l.date
    ~weekday:(weekday l (Calendar.weekday d))
    ~day:(d.day :> int)
    ~month:(List.nth (months l) (Calendar.Month.to_int d.month - 1))
    ~year:(Calendar.Year.to_int d.year)

let time (t : Calendar.time) =
  Printf.sprintf "%02d:%02d"
    (Calendar.Hour.to_int t.hour)
    (Calendar.Minute.to_int t.minute)

let schedule (l : Lang.t) ({ from; until } : Calendar.span) =
  if from.date = until.date then
    l.schedule.day ~date:(date l from.date) ~from:(time from.time)
      ~until:(time until.time)
  else
    l.schedule.days ~from_date:(date l from.date) ~from:(time from.time)
      ~until_date:(date l until.date) ~until:(time until.time)

let location (e : _ t) =
  Domain.Text.to_string e.venue ^ ", " ^ Address.lines e.address

let label : type a. Lang.t -> a field -> string =
 fun l -> function
  | Title -> l.event.title
  | Schedule -> l.event.schedule
  | Venue -> l.event.venue
  | Description -> l.event.description

let widget : type a. Lang.t -> a field -> a Widget.t =
 fun l -> function
  | Title -> Input { kind = Text; placeholder = l.event.title_example }
  | Schedule -> Span { from = l.event.starts; until = l.event.ends }
  | Venue -> Input { kind = Text; placeholder = l.event.venue_example }
  | Description -> Area { placeholder = l.event.description_example }

let show : type a. Lang.t -> a field -> a -> string =
 fun l -> function
  | Title -> Domain.Text.to_string
  | Schedule -> schedule l
  | Venue -> Domain.Text.to_string
  | Description -> Platform.Ui.Spec.optional Domain.Text.to_string

include Platform.Ui.Spec.Make (struct
  include Domain.Event
  include Wire.Event.Model

  type 'id t = Language.t * 'id Domain.Event.t
  type lang = Lang.t

  let words (l : Lang.t) = l.words
  let label = label
  let widget = widget
  let show = show
end)
