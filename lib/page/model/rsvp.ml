open Common
open Domain.Rsvp
open Domain.Requirement

let status = function
  | Coming -> "Joyfully accepts"
  | NotComing -> "Regretfully declines"

let transport = function
  | NoTransport -> "No, thanks"
  | Arriving -> "Getting there"
  | Leaving -> "Getting home"
  | BothWays -> "Both ways"

let diet = function
  | Omnivore -> "No restrictions"
  | Pescatarian -> "Pescatarian"
  | Vegetarian -> "Vegetarian"
  | Vegan -> "Vegan"

let allergen = function
  | Celery -> "Celery"
  | Gluten -> "Gluten"
  | Crustaceans -> "Crustaceans"
  | Eggs -> "Eggs"
  | Fish -> "Fish"
  | Lupin -> "Lupin"
  | Milk -> "Milk"
  | Molluscs -> "Molluscs"
  | Mustard -> "Mustard"
  | TreeNuts -> "Tree nuts"
  | Peanuts -> "Peanuts"
  | Sesame -> "Sesame"
  | Soya -> "Soya"
  | Sulphites -> "Sulphites"

let label : type a. a field -> string = function
  | Status -> "Will you be joining us?"
  | ArrivingFrom -> "Travelling from"
  | ReturningTo -> "Returning to"
  | Transport -> "Would you like help with transport?"
  | Diet -> "Diet"
  | Allergens -> "Allergies"
  | Notes -> "Anything else we should know?"
  | PlusOne -> "Plus one"

let options show values = List.map (fun v -> (v, show v)) values

let widget : type a. a field -> a Widget.t = function
  | Status -> Choice (options status statuses)
  | ArrivingFrom -> Input { kind = Text; placeholder = "E.g. London, Milano" }
  | ReturningTo -> Input { kind = Text; placeholder = "E.g. London, Milano" }
  | Transport -> Choice (options transport transports)
  | Diet -> Choice (options diet diets)
  | Allergens -> Checks (options allergen all_allergens, allergens)
  | Notes -> Area { placeholder = "" }
  | PlusOne ->
      Reveal
        { prompt = "I'm bringing someone"; placeholder = "Their full name" }

let optional = Record.optional Domain.Text.to_string

let show : type a. a field -> a -> string = function
  | Status -> status
  | ArrivingFrom -> optional
  | ReturningTo -> optional
  | Transport -> transport
  | Diet -> diet
  | Allergens ->
      fun a -> String.concat ", " @@ List.map allergen (a :> allergen list)
  | Notes -> optional
  | PlusOne -> optional

include Record.Make (struct
  include Domain.Rsvp
  include Wire.Strings.Rsvp.Model

  type 'k t = 'k rsvp

  let label = label
  let widget = widget
  let show = show
end)
