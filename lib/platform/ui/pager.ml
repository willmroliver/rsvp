open Tyxml.Html
open Encoding.Listing

let shift (args : args) by =
  Option.map
    (fun off -> { args with off })
    (Offset.of_int (Offset.to_int args.off + (by * Limit.to_int args.lim)))

let link ~keep path (args : args) content =
  Forms.button_link (Http.Route.with_query (keep @ encode args) path) content

let view ?(keep = []) ~(words : Words.t) path (page : _ page) =
  let prev = shift page.args (-1) in
  let next =
    Option.bind (shift page.args 1) (fun a ->
        if Offset.to_int a.off < page.total then Some a else None)
  in
  Stack.view ~dir:Row ~end_:true
    (List.filter_map Fun.id
       [
         Option.map
           (fun a ->
             link ~keep path a [ Icon.view ChevronLeft; txt words.previous ])
           prev;
         Some
           (span
              [
                txt
                  (words.range
                     ~first:(min page.total (Offset.to_int page.args.off + 1))
                     ~last:(Offset.to_int page.args.off + List.length page.items)
                     ~total:page.total);
              ]);
         Option.map
           (fun a ->
             link ~keep path a [ txt words.next; Icon.view ChevronRight ])
           next;
       ])
