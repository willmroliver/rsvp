open Domain

let max_tokens = 1024

let guest =
  "Its reader is one guest: wherever it speaks to them, address them as one \
   person."

let household =
  "Its readers are everyone in the household invited: wherever it speaks to \
   them, address them together, as a group."

let instructions (use : Localised.use) ~source ~target =
  let named language =
    Printf.sprintf "%s (%s)" (Language.name language) (Language.tag language)
  in
  let text, readers =
    match use with
    | Event_title ->
        ( "the title of an event, such as the ceremony or the dinner: a short \
           heading",
          household )
    | Event_description ->
        ("the description of an event, telling guests what to expect", household)
    | Form_title -> ("the title of a group of questions: a short heading", guest)
    | Question_prompt -> ("a question a guest answers about themselves", guest)
    | Choice_label ->
        ( "one of the answers a guest can choose to a question: a short phrase",
          guest )
    | Mail_subject -> ("the subject of an email to a guest: a short line", guest)
    | Mail_text -> ("a heading or a paragraph of an email to a guest", guest)
    | Album_title ->
        ( "the title of an album of photos from the wedding: a short heading",
          household )
    | Album_description ->
        ( "the description of an album of photos, inviting guests to look and \
           add their own",
          household )
  in
  String.concat "\n"
    [
      Printf.sprintf "Translate a text from a wedding website from %s into %s."
        (named source) (named target);
      "The couple wrote it for their guests: translate it as they would say \
       it, in warm, friendly language, neither too formal nor too casual, not \
       word for word, and keep it about as long.";
      "The text is " ^ text ^ ". " ^ readers;
      "Keep names, places, dates, times, numbers and emoji exactly as they \
       are, and keep the punctuation and line breaks of the original.";
      "Reply with the translation alone, without quotation marks, notes or \
       alternatives.";
    ]

let suggest run use (t : Text.t Localised.t) =
  let source, text = t.source in
  let wanted =
    List.filter_map
      (fun language ->
        match List.assoc_opt language t.translations with
        | _ when language = source -> None
        | Some { Localised.stale = false; _ } -> None
        | Some { stale = true; _ } | None -> Some language)
      Language.all
  in
  let%lwt replies =
    Lwt_list.map_p
      (fun target ->
        Lwt.map
          (fun reply ->
            Result.bind reply (fun reply ->
                Option.to_result ~none:"an empty response"
                  (Option.map (fun s -> (target, s)) (Text.parse reply))))
          (run ~max_tokens
             ~system:(instructions use ~source ~target)
             (Text.to_string text)))
      wanted
  in
  Lwt.return
    (match
       List.partition_map
         (function Ok s -> Either.Left s | Error e -> Either.Right e)
         replies
     with
    | suggested, [] -> Ok suggested
    | _, reasons -> Error (String.concat "; " reasons))
