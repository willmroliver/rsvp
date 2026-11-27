type transport = NoTransport | Arriving | Leaving | BothWays

let transports = [ NoTransport; Arriving; Leaving; BothWays ]

type diet = Omnivore | Pescatarian | Vegetarian | Vegan

let diets = [ Omnivore; Pescatarian; Vegetarian; Vegan ]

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

let all_allergens =
  [
    Celery;
    Gluten;
    Crustaceans;
    Eggs;
    Fish;
    Lupin;
    Milk;
    Molluscs;
    Mustard;
    TreeNuts;
    Peanuts;
    Sesame;
    Soya;
    Sulphites;
  ]

type allergens = allergen list

let allergens = List.sort_uniq Stdlib.compare
