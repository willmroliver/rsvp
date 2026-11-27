open Tyxml.Html
open Html
open Core.Common.Listing

let shift (args : args) by =
  Option.map
    (fun off -> { args with off })
    (Offset.of_int (Offset.to_int args.off + (by * Limit.to_int args.lim)))

let link path (args : args) text =
  Forms.link
    (Path.with_query (Wire.Strings.Common.Listing.encode args) path)
    [ txt text ]

let view path (page : _ page) =
  let prev = shift page.args (-1) in
  let next =
    Option.bind (shift page.args 1) (fun a ->
        if Offset.to_int a.off < page.total then Some a else None)
  in
  Html.Component.Stack.view ~dir:Row ~end_:true
    (List.filter_map Fun.id
       [
         Option.map (fun a -> link path a "Previous") prev;
         Some
           (span
              [
                txt
                  (Printf.sprintf "%d–%d of %d"
                     (min page.total (Offset.to_int page.args.off + 1))
                     (Offset.to_int page.args.off + List.length page.items)
                     page.total);
              ]);
         Option.map (fun a -> link path a "Next") next;
       ])
