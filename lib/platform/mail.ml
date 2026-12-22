type disposition = Attached | Inline of string

type attachment = {
  name : string;
  kind : string;
  content : string;
  disposition : disposition;
}

type t = {
  to_ : string;
  subject : string;
  html : string;
  text : string;
  attachments : attachment list;
}

let log m =
  Dream.log "mail to %s: %s\n%s\n%s%s" m.to_ m.subject m.text m.html
    (String.concat ""
       (List.map
          (fun (a : attachment) ->
            Printf.sprintf "\nattached %s (%s, %d bytes)" a.name a.kind
              (String.length a.content))
          m.attachments))
