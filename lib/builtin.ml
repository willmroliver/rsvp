open Domain
module Lists = Platform.Proof.Lists

let text (message : Lang.t -> string) =
  let open Platform.Encoding.Codec.Syntax in
  let parse language =
    let m = message (Lang.get language) in
    Option.to_result ~none:("not text: " ^ m) (Text.parse m)
  in
  let+ source = parse Language.En_gb
  and+ translations =
    all
      (List.map
         (fun language ->
           let+ text = parse language in
           (language, text))
         Language.all)
  in
  List.fold_left
    (fun t (language, text) -> Localised.translate language text t)
    (Localised.make Language.En_gb source)
    translations

module Profile = struct
  open Platform.Encoding.Codec.Syntax

  let choices keyed =
    Result.bind
      (all
         (List.map
            (fun (key, message) ->
              let+ label = text message in
              ({ id = (); key = Some key; label } : _ Form.Choice.t))
            keyed))
      (fun cs -> Option.to_result ~none:"no choices" (Lists.of_list cs))

  let title = text (fun l -> l.profile.title)

  let questions =
    let+ diet = text (fun l -> l.profile.diet)
    and+ diets =
      choices
        [
          ("none", fun l -> l.diet.none);
          ("pescatarian", fun l -> l.diet.pescatarian);
          ("vegetarian", fun l -> l.diet.vegetarian);
          ("vegan", fun l -> l.diet.vegan);
        ]
    and+ allergies = text (fun l -> l.profile.allergies)
    and+ allergens =
      choices
        [
          ("celery", fun l -> l.allergen.celery);
          ("gluten", fun l -> l.allergen.gluten);
          ("crustaceans", fun l -> l.allergen.crustaceans);
          ("eggs", fun l -> l.allergen.eggs);
          ("fish", fun l -> l.allergen.fish);
          ("lupin", fun l -> l.allergen.lupin);
          ("milk", fun l -> l.allergen.milk);
          ("molluscs", fun l -> l.allergen.molluscs);
          ("mustard", fun l -> l.allergen.mustard);
          ("tree-nuts", fun l -> l.allergen.tree_nuts);
          ("peanuts", fun l -> l.allergen.peanuts);
          ("sesame", fun l -> l.allergen.sesame);
          ("soya", fun l -> l.allergen.soya);
          ("sulphites", fun l -> l.allergen.sulphites);
        ]
    and+ notes = text (fun l -> l.profile.notes) in
    [
      Form.Question.make ~builtin:"diet" diet (One diets);
      Form.Question.make ~builtin:"allergies" allergies (Many allergens);
      Form.Question.make ~builtin:"notes" notes Free;
    ]
end

module Mails = struct
  open Platform.Encoding.Codec.Syntax

  let paragraph text = Mail.Text ({ id = (); text } : (unit, _) Localised.text)

  let invited =
    let+ subject = text (fun l -> l.mail.sign_in_subject)
    and+ welcome = text (fun l -> l.mail.sign_in)
    and+ keep = text (fun l -> l.mail.keep) in
    ({
       id = ();
       subject;
       content = Col (Lists.make (paragraph welcome) [ Invite; paragraph keep ]);
     }
      : (Mail.draft, unit) Mail.t)

  let replied =
    let+ subject = text (fun l -> l.mail.rsvp_subject)
    and+ thanks = text (fun l -> l.mail.rsvp) in
    ({
       id = ();
       subject;
       content = Col (Lists.make (paragraph thanks) [ Replies; Invite ]);
     }
      : (Mail.draft, unit) Mail.t)
end

let content =
  let open Platform.Encoding.Codec.Syntax in
  let+ title = Profile.title
  and+ questions = Profile.questions
  and+ invited = Mails.invited
  and+ replied = Mails.replied in
  ({ title; questions; mails = [ (Mail.Invited, invited); (Replied, replied) ] }
    : Core.Builtin.content)

module Service =
  Core.Builtin.Make
    (Persistence.Sqlite3.Migrate.Context)
    (Persistence.Sqlite3.Stores)

let ensure db =
  match content with
  | Ok c -> Service.ensure (Persistence.Sqlite3.Migrate.context db) c
  | Error e -> Lwt_result.fail (Platform.Service.Error.Backend e)
