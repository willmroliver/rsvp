open Tyxml.Html
open Platform.Ui

type key = New | Tag of Domain.Tag.id
type focus = key Panel.focus

let tagged t =
  Path.with_query
    (Wire.Household.selection_query
       { Domain.Household.everyone with tagged = [ t ] })
    (Path.link Path.admin_households ())

let tag focus (ctx : Common.Context.t) (t : _ Domain.Tag.t) =
  let id = "tag-" ^ Wire.Tag.id_codec.encode t.id in
  Editable.view ~id
    ~editing:(Panel.editing (Tag t.id) focus)
    ~values:(Wire.Tag.encode t)
    (p [ Forms.link (tagged t.id) [ txt (Domain.Text.to_string t.name) ] ])
    (fun entry ->
      Editor.view ~words:ctx.lang.words ~csrf:ctx.csrf
        ~action:(Path.link Path.admin_tag t.id)
        ~delete:(Delete.make ~id (Path.link Path.admin_tag_delete t.id))
        entry
        (Record.Tag.inputs ctx.lang ~scope:id entry))

let list focus tags (ctx : Common.Context.t) =
  let l = ctx.lang in
  Layout.admin ~title:l.nav.tags
    ~crumbs:[ (l.nav.guests, Path.link Path.admin_households ()) ]
    ctx
    [
      Card.view
        ((match tags with
           | [] -> [ p [ txt l.tags.no_tags_yet ] ]
           | tags -> List.map (tag focus ctx) tags)
        @ [
            hr ();
            h3 [ txt l.tags.new_tag ];
            (let entry = Panel.entry New focus in
             Editor.view ~words:l.words ~submit:l.tags.create_tag
               ~action:(Path.link Path.admin_tags ())
               entry
               (Record.Tag.inputs l ~scope:"new-tag" entry)
               ~csrf:ctx.csrf);
          ]);
    ]
