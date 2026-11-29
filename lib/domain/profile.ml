let ( let* ) = Result.bind
let text s = Option.to_result ~none:("not text: " ^ s) (Text.parse s)

let options l =
  Option.to_result ~none:"no options"
    (Platform.Proof.Lists.of_list (List.filter_map Text.parse l))

let form = "profile"
let title = text "About you"

let ask builtin prompt kind =
  Result.map (fun p -> Form.Question.make ~builtin p kind) (text prompt)

let diets = [ "No restrictions"; "Pescatarian"; "Vegetarian"; "Vegan" ]

let allergens =
  [
    "Celery";
    "Gluten";
    "Crustaceans";
    "Eggs";
    "Fish";
    "Lupin";
    "Milk";
    "Molluscs";
    "Mustard";
    "Tree nuts";
    "Peanuts";
    "Sesame";
    "Soya";
    "Sulphites";
  ]

let questions =
  let* diets = options diets in
  let* allergens = options allergens in
  let* diet = ask "diet" "Diet" (One diets) in
  let* allergies = ask "allergies" "Allergies" (Many allergens) in
  let* notes = ask "notes" "Anything else we should know?" Free in
  Ok [ diet; allergies; notes ]
