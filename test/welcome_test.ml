open Harness
module Lists = Rsvp.Platform.Proof.Lists
open Rsvp.Domain
module G = QCheck2.Gen

let event = Event.Id 1

let form questions : Form.id Form.form =
  {
    id = Form.Id 1;
    owner = Event event;
    builtin = None;
    title = Option.get (Text.parse "Dinner");
    questions;
  }

let person =
  let open G in
  let* user = Gen.user in
  let* asks = bool in
  let* q = Gen.question (Question.Id 1) in
  let+ status = oneof_list Rsvp.statuses in
  let user = Gen.with_id 1 user in
  ( user,
    [ form (if asks then [ q ] else []) ],
    ({ user = user.id; event; status } : Rsvp.response) )

let through forms user reply =
  let first = Option.get (Welcome.start user [ event ] []) in
  let replied = Option.get (Welcome.attend forms first [ reply ]) in
  let profiled =
    match replied with
    | Event_forms _ -> Option.get (Welcome.answer forms replied [])
    | _ -> replied
  in
  let addressed = Option.get (Welcome.profile profiled []) in
  [ first; replied; profiled; addressed ]
  @ [ Option.get (Welcome.address addressed None) ]
  |> List.sort_uniq compare

let suite =
  suite "Domain.Welcome"
    [
      property "the welcome starts only for someone invited who hasn't replied"
        person (fun (user, _, reply) ->
          Option.is_some (Welcome.start user [ event ] [])
          && Option.is_none (Welcome.start user [] [])
          && Option.is_none (Welcome.start user [ event ] [ reply ]));
      property "replies must cover exactly the events invited to" person
        (fun (user, forms, reply) ->
          let first = Option.get (Welcome.start user [ event ] []) in
          Option.is_none (Welcome.attend forms first [])
          && Option.is_none
               (Welcome.attend forms first
                  [ reply; { reply with event = Event.Id 2 } ])
          && Option.is_some (Welcome.attend forms first [ reply ]));
      property "event questions are asked exactly of someone coming to them"
        person (fun (user, forms, reply) ->
          let first = Option.get (Welcome.start user [ event ] []) in
          (match Welcome.attend forms first [ reply ] with
            | Some (Event_forms _) -> true
            | _ -> false)
          = (reply.status = Coming && Form.asked_at event forms <> []));
      property
        "each stage is numbered one after the last, out of the same total"
        person (fun (user, forms, reply) ->
          let stages =
            List.filter_map
              (fun t ->
                match t with
                | Welcome.Attending _ -> None
                | _ -> Some (Welcome.progress forms t))
              (through forms user reply)
          in
          let total = snd (List.hd stages) in
          List.for_all (fun (_, t) -> t = total) stages
          && List.map fst stages
             = List.init (List.length stages) (fun i -> i + 2)
          && fst (List.hd (List.rev stages)) = total);
      property "going back from a stage returns the stage before it" person
        (fun (user, forms, reply) ->
          let stages =
            List.sort
              (fun a b ->
                compare
                  (fst (Welcome.progress forms a))
                  (fst (Welcome.progress forms b)))
              (through forms user reply)
          in
          List.for_all2
            (fun earlier later -> Welcome.back forms later = Some earlier)
            (List.rev (List.tl (List.rev stages)))
            (List.tl stages));
    ]
