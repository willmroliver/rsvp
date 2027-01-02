open Harness
module G = QCheck2.Gen

let render el = Format.asprintf "%a" (Tyxml.Html.pp_elt ()) el
let household_id = G.map Domain.Household.Id.of_int Gen.id

let mentions css parts =
  Check.all (List.map (fun part -> Check.holds part (contains css part)) parts)

let suite =
  suite "Html and Path"
    [
      case "the edge rate-limits /auth/email, as deploy/infra/site.ts says"
        (fun () ->
          Check.equal ~pp:Show.string ~expected:"/auth/email"
            (Path.to_string (Path.link Path.auth_email ())));
      case "the question form's styles name what the form renders" (fun () ->
          let module Q = Wire.Form.Question in
          mentions
            (Page.Css.sheet [ Page.Css.forms_question ])
            [
              Printf.sprintf "[name=%S]" Q.Name.kind;
              Printf.sprintf "[value=%S]" (Q.Kind.codec.encode One);
              Printf.sprintf "[value=%S]" (Q.Kind.codec.encode Many);
              "." ^ Page.Css.name Platform.Ui.Field.style;
              Printf.sprintf "[name=%S]" Q.Name.options;
            ]);
      case "the rsvp page's styles name the reply that shows its questions"
        (fun () ->
          mentions
            (Page.Css.sheet [ Page.Css.responses ])
            [
              Printf.sprintf "[value=%S]"
                (Wire.Event.response_codec.encode Domain.Event.Accepted);
            ]);
      case "every class is defined once, the platform's and the pages'"
        (fun () ->
          let names = List.map Page.Css.name Page.Css.all in
          Check.equal ~pp:(Show.list Fun.id)
            ~expected:(List.sort_uniq String.compare names)
            (List.sort String.compare names));
      case "the form styles define every class Forms names" (fun () ->
          mentions
            (List.assoc "form.css" Static.files)
            (List.map
               (fun c -> "." ^ c)
               Platform.Ui.Forms.Class.[ button; quiet; danger ]));
      case "a sign-in link encodes to a QR code with a download" (fun () ->
          match
            Platform.Ui.Qr.view ~words:Lang.en_gb.words ~label:"QR"
              ~file:"link.svg"
              "https://example.com/auth/12-0123456789abcdef0123456789abcdef"
          with
          | None -> Fail "not encoded"
          | Some qr ->
              mentions (render qr)
                [ "<svg"; "download=\"link.svg\""; "data:image/svg+xml" ]);
      case "query parameters are joined with & and encoded" (fun () ->
          Check.equal ~pp:Show.string
            ~expected:"/admin/households?from=25&q=a%20b%26c"
            (Path.to_string
            @@ Path.with_query
                 [ ("from", "25"); ("q", "a b&c") ]
                 (Path.link Path.admin_households ())));
      property "id routes parse what they link" household_id (fun id ->
          let path = Path.to_string (Path.link Path.admin_household id) in
          let param = List.nth (String.split_on_char '/' path) 3 in
          Path.parse Path.admin_household (fun _ -> param) = Some id);
      property "the security policy admits every frame an event shows" Gen.event
        (fun e ->
          let rec src = function
            | key :: value :: _ when String.ends_with ~suffix:" src=" key ->
                Some value
            | _ :: _ :: rest -> src rest
            | _ -> None
          in
          let sources =
            List.filter_map
              (fun tag ->
                match String.split_on_char '"' tag with
                | name :: _ as parts
                  when String.starts_with ~prefix:"iframe " name ->
                    src parts
                | _ -> None)
              (String.split_on_char '<'
                 (String.concat ""
                    (List.map render
                       (Page.Part.Event.view Lang.en_gb (Some "key")
                          { e with id = Domain.Event.Id.of_int 1 }))))
          in
          sources <> []
          && List.for_all
               (fun source ->
                 let u = Uri.of_string source in
                 List.mem
                   (Uri.to_string
                      (Uri.make ?scheme:(Uri.scheme u) ?host:(Uri.host u) ()))
                   Handler.Headers.frames)
               sources);
      case "of_target drops the query string" (fun () ->
          Check.equal ~pp:Show.string ~expected:"/admin/households"
            (Path.to_string (Path.of_target "/admin/households?from=25")));
      case "local accepts only same-site paths" (fun () ->
          let local s = Option.map Path.to_string (Path.local s) in
          Check.all
            [
              Check.equal ~expected:(Some "/") (local "/");
              Check.equal ~expected:(Some "/rsvp") (local "/rsvp");
              Check.equal ~expected:None (local "");
              Check.equal ~expected:None (local "//evil.example");
              Check.equal ~expected:None (local "/\\evil.example");
              Check.equal ~expected:None (local "https://evil.example");
            ]);
    ]

let page html (ctx : Page.Common.Context.t) =
  Format.asprintf "%a" (Tyxml.Html.pp ()) (html ctx)

let tags html =
  List.filter_map
    (fun chunk ->
      match String.index_opt chunk '>' with
      | Some i -> Some (String.sub chunk 0 i)
      | None -> None)
    (List.tl (String.split_on_char '<' html))

let classes tag =
  List.length
    (List.filter
       (String.starts_with ~prefix:"class=\"")
       (String.split_on_char ' ' tag))

let context : Page.Common.Context.t =
  {
    csrf = "token";
    path = Path.link Path.home ();
    theme = Default;
    stylesheet = Path.link Path.home ();
    notices = [];
    user = None;
    lang = Lang.en_gb;
    maps = None;
    images = Transformed;
  }

let photos = G.list_size (G.int_range 1 4) (Gen.photo None)

let numbered drafts =
  List.mapi
    (fun i (p : _ Domain.Photo.t) -> { p with id = Domain.Photo.Id.of_int i })
    drafts

let album =
  G.map
    (fun (a : _ Domain.Photo.Album.t) ->
      { a with id = Domain.Photo.Album.Id.of_int 1 })
    (Gen.album (G.return []))

let pages =
  Harness.suite "Pages"
    [
      property ~count:50
        "no element on a gallery page carries two class attributes"
        G.(pair photos album)
        (fun (drafts, a) ->
          let shown = numbered drafts in
          let p = List.hd shown in
          let view from : _ Core.Photos.view =
            {
              from;
              photo = p;
              uploader = None;
              before = None;
              after = List.nth_opt shown 1;
            }
          in
          let paged = Gen.page Encoding.Listing.default shown in
          let listed : Core.Albums.item =
            { album = a; photos = paged; audience = [] }
          in
          let choices : Core.Albums.choices =
            { households = []; events = []; forms = [] }
          in
          let overview : Core.Photos.overview =
            {
              filter = Album a.id;
              photos = paged;
              uploads = [];
              events = [];
              albums = [ a ];
              forms = [];
            }
          in
          List.for_all
            (fun html ->
              List.for_all
                (fun tag -> classes tag <= 1)
                (tags (page html context)))
            [
              Page.Albums.list [ (a, paged) ];
              Page.Albums.view (a, paged);
              Page.Admin.Albums.choose (a, paged);
              Page.Photos.view Viewing (view (Some a));
              Page.Admin.Photos.list overview;
              Page.Admin.Photos.view Viewing
                ( view
                    {
                      Core.Photos.filter = Album a.id;
                      about = Some (Album a);
                      albums = [ a ];
                      selected = [ a.id ];
                    },
                  {
                    Core.Admin.Photo_users.term = Domain.Text.parse "ada";
                    users =
                      {
                        args = Encoding.Listing.default;
                        total = 2;
                        items =
                          [
                            Domain.Photo.Tagged
                              (Gen.with_id 1 (G.generate1 Gen.profile));
                            Untagged (Gen.with_id 2 (G.generate1 Gen.profile));
                          ];
                      };
                  } );
              Page.Admin.Albums.list [ listed ];
              Page.Admin.Albums.view Viewing
                { album = a; audience = []; photos = paged; choices };
              Page.Admin.Mails.create
                ~available:
                  { events = []; forms = []; photos = shown; albums = [ a ] }
                ~grouped:[ (Some a, shown); (None, shown) ]
                (Domain.Mail.Col
                   (Proof.Lists.singleton (Domain.Mail.Photo (Attached, p.id))))
                Platform.Ui.Entry.blank;
            ]);
      case "a page of photos links to the next, keeping what it shows"
        (fun () ->
          let shown = numbered (G.generate ~n:70 (Gen.photo None)) in
          let a = G.generate1 album in
          let html =
            page
              (Page.Admin.Photos.list
                 {
                   filter = Album a.id;
                   photos =
                     Gen.page
                       (Encoding.Listing.read ~lim:Page.Part.Photo.limit []
                       |> Result.get_ok)
                       shown;
                   uploads = [];
                   events = [];
                   albums = [ a ];
                   forms = [];
                 })
              context
          in
          Check.all
            [
              Check.holds "no link to the next page, within the album"
                (contains html "filter=album-1&amp;from=60&amp;size=60");
              Check.holds "more than a page of photos shown"
                (List.length
                   (List.filter
                      (fun tag ->
                        String.starts_with ~prefix:"a href=\"/admin/photos/" tag)
                      (tags html))
                = 60);
            ]);
    ]
