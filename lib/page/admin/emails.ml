open Tyxml.Html
open Platform.Ui

let style = Css.emails

let message (l : Lang.t) (hook, (m : Platform.Mail.t)) =
  let title =
    match hook with
    | Domain.Mail.Invited -> l.emails.sign_in
    | Replied -> l.emails.rsvp
  in
  section
    ~a:[ Css.cls style ]
    [
      h2 [ txt title ];
      Details.view
        ([ (l.emails.subject, m.subject); (l.emails.recipient, m.to_) ]
        @
        match m.attachments with
        | [] -> []
        | attachments ->
            [
              ( l.emails.attachments,
                String.concat ", "
                  (List.map
                     (fun (a : Platform.Mail.attachment) -> a.name)
                     attachments) );
            ]);
      iframe
        ~a:[ a_srcdoc m.html; a_sandbox [ `Allow_same_origin ]; a_title title ]
        [];
      details (summary [ txt l.emails.text ]) [ pre [ txt m.text ] ];
    ]

let view mails (ctx : Common.Context.t) =
  let l = ctx.lang in
  Layout.admin ~title:l.nav.emails ctx
    (p [ txt l.emails.prompt ]
    ::
    (match mails with
    | [] -> [ Notice.view Warning l.emails.no_email ]
    | mails -> List.map (message l) mails))
