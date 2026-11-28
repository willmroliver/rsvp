open Tyxml.Html
open Html
open Component
open Common
module Panel = Page.Part.Panel

type fields = (string * string) list
type 'a decoded = ('a, Wire.Common.Error.errors) result

type ('id, 'v) action =
  | Link : { label : string; href : 'id -> Path.t } -> ('id, 'v) action
  | Delete : {
      name : string;
      label : string;
      drops : 'v -> int;
      run : Context.t -> 'id -> unit Core.Common.io;
      next : Path.t;
      notice : string;
    }
      -> ('id, 'v) action

type ('id, 'v) block =
  | Edit : {
      name : string;
      section : 'x Page.Common.Section.t;
      get : 'v -> 'x;
      decode : 'id -> fields -> 'a decoded;
      save : Context.t -> 'id -> 'a -> unit Core.Common.io;
      notice : string;
    }
      -> ('id, 'v) block
  | Create : {
      name : string;
      heading : string;
      submit : string;
      inputs : Entry.t -> Html_types.flow5 elt list;
      decode : 'id -> fields -> 'a decoded;
      save : Context.t -> 'a -> 'r Core.Common.io;
      next : 'r -> Path.t;
      notice : string;
    }
      -> ('id, 'v) block
  | View : ('v -> Html_types.flow5 elt list) -> ('id, 'v) block
  | Group : string * ('id, 'v) block list -> ('id, 'v) block

type ('id, 'v) t = {
  route : 'id Path.route;
  title : 'v -> string;
  load : Context.t -> 'id -> 'v Core.Common.io;
  actions : ('id, 'v) action list;
  blocks : ('id, 'v) block list;
}

let at r name id = Path.link (Path.sub r.route name) id

let action r id v ctx = function
  | Link l -> Forms.button_link (l.href id) [ txt l.label ]
  | Delete d ->
      Page.Part.Delete.standalone ~label:d.label
        (Page.Part.Delete.make ~drops:(d.drops v) ~id:d.name (at r d.name id))
        ctx

let rec block r id focus v ctx = function
  | Edit e ->
      [
        Panel.view ~id:e.name ~key:e.name ~focus ~action:(at r e.name id)
          e.section (e.get v) ctx;
      ]
  | Create c ->
      let entry = Panel.entry c.name focus in
      [
        h3 [ txt c.heading ];
        Page.Part.Editor.view ~submit:c.submit ~action:(at r c.name id) entry
          (c.inputs entry) ctx;
      ]
  | View f -> f v
  | Group (heading, blocks) ->
      [
        Card.view
          (h2 [ txt heading ]
          :: List.concat
               (List.mapi
                  (fun n b ->
                    (if n = 0 then [] else [ hr () ]) @ block r id focus v ctx b)
                  blocks));
      ]

let page r id focus v ctx =
  Page.Layout.admin ~title:(r.title v)
    ~actions:(List.map (action r id v ctx) r.actions)
    ctx
    (List.concat_map
       (function
         | Group _ as g -> block r id focus v ctx g
         | b -> [ Card.view (block r id focus v ctx b) ])
       r.blocks)

let reopen r id name fields errors ctx =
  r.load ctx id
  |> Lwt_result.map (fun v ->
      page r id (Panel.Open (name, Entry.invalid fields errors)) v)

let rec posts r = function
  | Edit e ->
      [
        ( e.name,
          In.param (Path.sub r.route e.name) @@ fun id ->
          In.form
          @@ pipe ~invalid:(reopen r id e.name) (e.decode id) (fun ctx a ->
              e.save ctx id a)
          @@ Out.to_path ~notice:e.notice (Path.link r.route id) );
      ]
  | Create c ->
      [
        ( c.name,
          In.param (Path.sub r.route c.name) @@ fun id ->
          In.form
          @@ pipe ~invalid:(reopen r id c.name) (c.decode id) c.save
          @@ Out.redirect ~notice:c.notice c.next );
      ]
  | View _ -> []
  | Group (_, blocks) -> List.concat_map (posts r) blocks

let deletes r = function
  | Link _ -> []
  | Delete d ->
      [
        ( d.name,
          In.param (Path.sub r.route d.name) @@ fun id ->
          In.form
          @@ pipe (fun _ -> Ok id) d.run
          @@ Out.to_path ~notice:d.notice d.next );
      ]

let show r =
  In.param r.route @@ fun id ->
  In.unit
  @@ pipe Result.ok (fun ctx () -> r.load ctx id)
  @@ Out.html (page r id Panel.Viewing)

let routes r =
  Dream.get (Path.pattern r.route) (show r)
  :: List.map
       (fun (name, handler) ->
         Dream.post (Path.pattern (Path.sub r.route name)) handler)
       (List.concat_map (posts r) r.blocks
       @ List.concat_map (deletes r) r.actions)
