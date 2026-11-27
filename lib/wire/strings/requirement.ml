open Domain.Requirement
open Tool

let transport_codec =
  Codec.enum ~all:transports (function
    | NoTransport -> "none"
    | Arriving -> "arriving"
    | Leaving -> "leaving"
    | BothWays -> "both")

let diet_codec =
  Codec.enum ~all:diets (function
    | Omnivore -> "omnivore"
    | Pescatarian -> "pescatarian"
    | Vegetarian -> "vegetarian"
    | Vegan -> "vegan")

let allergen_codec =
  Codec.enum ~all:all_allergens (function
    | Celery -> "celery"
    | Gluten -> "gluten"
    | Crustaceans -> "crustaceans"
    | Eggs -> "eggs"
    | Fish -> "fish"
    | Lupin -> "lupin"
    | Milk -> "milk"
    | Molluscs -> "molluscs"
    | Mustard -> "mustard"
    | TreeNuts -> "tree_nuts"
    | Peanuts -> "peanuts"
    | Sesame -> "sesame"
    | Soya -> "soya"
    | Sulphites -> "sulphites")

let allergens_codec : (allergens, string list, string) Codec.t =
  Codec.map
    (fun (a : allergens) -> (a :> allergen list))
    allergens
    (Basic.many allergen_codec)
