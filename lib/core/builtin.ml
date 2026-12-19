open Platform.Service
open Port
open Domain

let ( let* ) = Lwt_result.bind

module Lists = Platform.Proof.Lists

let text (message : Lang.t -> string) =
  let open Platform.Encoding.Decode in
  let parse language =
    let m = message (Lang.get language) in
    Option.to_result ~none:(Lists.singleton ("not text: " ^ m)) (Text.parse m)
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
  open Platform.Encoding.Decode

  let choices keyed =
    Result.bind
      (all
         (List.map
            (fun (key, message) ->
              let+ label = text message in
              ({ id = (); key = Some key; label } : _ Form.Choice.t))
            keyed))
      (fun cs ->
        Option.to_result ~none:(Lists.singleton "no choices") (Lists.of_list cs))

  let form = "profile"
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
  open Platform.Encoding.Decode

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

  let all = [ (Mail.Invited, invited); (Replied, replied) ]
end

module Make
    (Context : Context)
    (S : sig
      module Forms : Stores.Forms with type db = Context.db
      module Questions : Stores.Questions with type db = Context.db
      module Answers : Stores.Answers with type db = Context.db
      module Mails : Stores.Mails with type db = Context.db
      module Hooks : Stores.Hooks with type db = Context.db
    end) =
struct
  open Context

  let lift = function
    | Ok v -> Lwt_result.return v
    | Error e ->
        Lwt_result.fail
          (Error.Backend (String.concat ", " (Platform.Proof.Lists.to_list e)))

  let form ctx =
    let* title = lift Profile.title in
    let* found = S.Forms.builtin ~db:ctx.db Profile.form in
    match found with
    | Some (f : _ Form.t) ->
        let* () = S.Forms.rename ~db:ctx.db f.id title in
        Lwt_result.return f.id
    | None ->
        S.Forms.insert ~db:ctx.db None
          { id = (); builtin = Some Profile.form; title; questions = [] }

  let question ctx form (Form.Question.Question d as draft) =
    let name = Option.value ~default:"" d.builtin in
    let* found = S.Questions.builtin ~db:ctx.db form name in
    match found with
    | None -> Lwt_result.map ignore (S.Questions.insert ~db:ctx.db form draft)
    | Some old -> (
        let revised = Form.Question.revise old draft in
        let* answers = S.Answers.of_question ~db:ctx.db old in
        match Form.Answer.revise answers revised ~confirmed:false with
        | Save dropping -> S.Answers.revise ~db:ctx.db revised ~dropping
        | Lossy lost ->
            Lwt_result.fail
              (Error.Conflict
                 (Printf.sprintf
                    "built-in question %S changed in a way that would drop %d \
                     answers; keep the old choices or migrate those answers \
                     first"
                    name (List.length lost))))

  let rec each f = function
    | [] -> Lwt_result.return ()
    | x :: xs ->
        let* () = f x in
        each f xs

  let mail ctx (hook, draft) =
    let* draft = lift draft in
    let* id = S.Mails.insert ~db:ctx.db draft in
    S.Hooks.insert ~db:ctx.db hook id

  let ensure ctx =
    let* form = form ctx in
    let* questions = lift Profile.questions in
    let* () = each (question ctx form) questions in
    let* hooked = S.Hooks.list ~db:ctx.db in
    each (mail ctx)
      (List.filter_map
         (fun (hook, draft) ->
           match List.assoc_opt hook hooked with
           | Some _ -> None
           | None -> Some (hook, draft))
         Mails.all)
end
