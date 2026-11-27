type transport = NoTransport | Arriving | Leaving | BothWays

val transports : transport list

type diet = Omnivore | Pescatarian | Vegetarian | Vegan

val diets : diet list

type allergen =
  | Celery
  | Gluten
  | Crustaceans
  | Eggs
  | Fish
  | Lupin
  | Milk
  | Molluscs
  | Mustard
  | TreeNuts
  | Peanuts
  | Sesame
  | Soya
  | Sulphites

val all_allergens : allergen list

type allergens = private allergen list

val allergens : allergen list -> allergens
