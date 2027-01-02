open Harness
open Wire
module G = QCheck2.Gen

let round_trips (c : (_, _, _) Encoding.Codec.t) v =
  c.decode (c.encode v) = Ok v

let decodes decode encode v = decode (encode v) = Ok v

let injective name (c : (_, string, _) Encoding.Codec.t) all =
  case (name ^ " is injective and round-trips") (fun () ->
      let encoded = List.map c.encode all in
      Check.all
        [
          Check.equal ~pp:string_of_int ~expected:(List.length all)
            (List.length @@ List.sort_uniq String.compare encoded);
          Check.holds "some value fails to round-trip"
            (List.for_all (round_trips c) all);
        ])

let errors_for fields decode =
  match decode fields with
  | Ok _ -> []
  | Error es ->
      List.map (fun (e : Encoding.Error.t) -> e.field) (Proof.Lists.to_list es)

let listing = Encoding.Listing.decode
let line_1 = Address.Model.name Line1
let post_code = Address.Model.name PostCode
let email = User.Model.name Email
let first_name = User.Model.name FirstName
let user_fields = User.encode (QCheck2.Gen.generate1 Gen.profile)

let query =
  let open G in
  let+ off = int_range 0 50
  and+ lim = int_range 1 100
  and+ selection =
    oneof
      [
        pure Domain.Household.Everyone;
        map (fun n -> Domain.Household.Tagged (Domain.Tag.Id.of_int n)) Gen.id;
        map (fun e -> Domain.Household.Invited e) Gen.event_id;
        map (fun e -> Domain.Household.Uninvited e) Gen.event_id;
      ]
  and+ selected =
    list_size (int_range 0 4) (map Domain.Household.Id.of_int Gen.id)
  and+ event = option Gen.event_id
  and+ tag = option (map Domain.Tag.Id.of_int Gen.id) in
  ({
     args =
       {
         off = Encoding.Listing.Offset.clamp off;
         lim = Encoding.Listing.Limit.clamp lim;
       };
     selection;
     selected;
     event;
     tag;
   }
    : Household.query)

let suite =
  suite "Wire"
    [
      property "a pinned language wins over the request's, and leaves the form"
        G.(pair Gen.language Gen.language)
        (fun (pinned, current) ->
          let fields =
            [
              (Localised.language, Localised.language_codec.encode pinned);
              ("x", "y");
            ]
          in
          Localised.pinned current fields = Ok (pinned, [ ("x", "y") ])
          && Localised.pinned current [ ("x", "y") ]
             = Ok (current, [ ("x", "y") ]));
      property "int round-trips" G.int (round_trips Encoding.Field.int_codec);
      property "int rejects non-numerals" ~print:Show.string
        (Gen.between 1 8 Gen.lower) (fun s ->
          Result.is_error (Encoding.Field.int_codec.decode s));
      injective "response" Event.response_codec Domain.Event.responses;
      injective "question kind" Form.Question.Kind.codec Form.Question.Kind.all;
      property "optional text treats blank as absent" ~print:Show.string
        G.(map (fun n -> String.make n ' ') (int_range 0 5))
        (fun s -> (Encoding.Field.optional Text.codec).decode s = Ok None);
      property "guest round-trips" ~print:Show.user Gen.profile
        (decodes User.decode User.encode);
      property
        "an admin may leave a guest's questions unanswered, though the guest \
         must answer any that takes one choice"
        G.(
          pair Gen.profile
            (let* n = int_range 1 4 in
             flatten_list
               (List.init n (fun i ->
                    Gen.question (Domain.Form.Question.Id.of_int (i + 1))))))
        (fun (p, questions) ->
          let u = Domain.User.Id.of_int 1 in
          let fields = User.encode p in
          let one =
            List.exists
              (fun (Domain.Form.Question.Question q) ->
                match q.kind with
                | One _ -> true
                | Many _ | Free | Photos -> false)
              questions
          in
          Form.Answer.profile u questions fields = Ok (p, [])
          && Result.is_ok
               (Form.Answer.changes Domain.User.all u questions fields)
             = not one);
      property "a household's tags card reads back the tags its guests have"
        G.(list_size (int_range 0 8) (pair (int_range 1 3) (int_range 1 4)))
        (fun pairs ->
          let pairs = List.sort_uniq compare pairs in
          let users = List.map Domain.User.Id.of_int [ 1; 2; 3 ] in
          let tagged =
            List.map
              (fun (g : _ Proof.Lists.non_empty) ->
                ( ({
                     id = Domain.Tag.Id.of_int (snd g.head);
                     name = Option.get (Domain.Text.parse "tag");
                   }
                    : _ Domain.Tag.t),
                  Proof.Lists.map (fun (u, _) -> Domain.User.Id.of_int u) g ))
              (Proof.Lists.group snd pairs)
          in
          Result.map
            (List.map (fun (u, tags) -> (u, List.sort compare tags)))
            (Tag.decode_user_tags users (Tag.encode_user_tags tagged))
          = Ok
              (List.map
                 (fun u ->
                   ( u,
                     List.filter_map
                       (fun (x, t) ->
                         if Domain.User.Id.of_int x = u then
                           Some (Domain.Tag.Id.of_int t)
                         else None)
                       pairs ))
                 users));
      property "the guests list's address reads back as written" query (fun q ->
          Household.decode_query (Household.encode_query q) = Ok q);
      property
        "a change to households reads back its households, its event or tag, \
         the list it came from and the page to go back to, and needs a \
         household"
        G.(
          quad query Gen.event_id
            (map Domain.Tag.Id.of_int Gen.id)
            (option (oneof_list [ "/admin/households/1"; "/admin/tags" ])))
        (fun (q, e, t, back) ->
          let rest = { q with selected = []; event = None; tag = None } in
          let fields =
            Household.encode_query { q with event = None; tag = None }
            @ [
                (Household.event, Event.id_codec.encode e);
                (Household.tag, Tag.id_codec.encode t);
              ]
            @ Option.fold ~none:[]
                ~some:(fun b -> [ (Encoding.Field.back, b) ])
                back
          in
          match
            ( Household.decode_change Household.event Event.id_codec fields,
              Household.decode_change Household.tag Tag.id_codec fields,
              q.selected )
          with
          | Ok (r, hs, event, b), Ok (r', hs', tag, b'), _ :: _ ->
              r = rest && r' = rest
              && Proof.Lists.to_list hs = q.selected
              && hs = hs' && event = e && tag = t && b = back && b' = back
          | Error _, Error _, [] ->
              errors_for fields
                (Household.decode_change Household.event Event.id_codec)
              = [ Household.selected ]
          | _ -> false);
      property
        "selecting all or none on the guests list keeps its event and tag, and \
         the list it came from"
        G.(pair query (oneof_list [ `All; `None ]))
        (fun (q, extent) ->
          Household.decode_select
            ((Household.select, Household.select_codec.encode extent)
            :: Household.encode_query q)
          = Ok (q, extent));
      property "household settings round-trip with their address"
        ~print:Show.settings Gen.settings
        (decodes Household.decode Household.encode);
      property "event round-trips with its venue" ~print:Show.event Gen.event
        (decodes (Event.decode Language.En_gb) (Event.encode Language.En_gb));
      property "question round-trips, whatever its kind" ~print:Show.question
        Gen.draft_question
        (decodes
           (Form.Question.decode Language.En_gb)
           (Form.Question.encode Language.En_gb ~key:(Fun.const "")));
      property "a question's options come back with the choices they name"
        ~print:Show.question
        (Gen.question (Domain.Form.Question.Id.of_int 1))
        (fun (Domain.Form.Question.Question q as question) ->
          match
            Form.Question.revision Language.En_gb
              (Form.Question.encode Language.En_gb
                 ~key:Form.Question.choice_codec.encode question)
          with
          | Ok (Domain.Form.Question.Question read, false) ->
              List.map
                (fun (c : _ Domain.Form.Choice.t) ->
                  (Some c.id, Domain.Localised.get Language.En_gb c.label))
                (Domain.Form.Question.choices q.kind)
              = List.map
                  (fun (c : _ Domain.Form.Choice.t) ->
                    (c.id, Domain.Localised.get Language.En_gb c.label))
                  (Domain.Form.Question.choices read.kind)
          | _ -> false);
      property "rows read back as written"
        G.(list_size (int_range 0 5) (pair Gen.lower Gen.lower))
        (fun rows ->
          Encoding.Rows.(
            read ~key:"k" ~value:"v" (write ~key:"k" ~value:"v" rows))
          = Ok rows);
      property "a row moved down and back up gives the rows back"
        G.(pair (list_size (int_range 2 5) (pair Gen.lower Gen.lower)) nat)
        (fun (rows, n) ->
          let i = n mod (List.length rows - 1) in
          Encoding.Rows.(apply (Up (i + 1)) (apply (Down i) rows)) = rows);
      property "every edit of a row round-trips through its button"
        G.(
          oneof
            [
              map (fun i -> Encoding.Rows.Remove i) nat;
              map (fun i -> Encoding.Rows.Up i) nat;
              map (fun i -> Encoding.Rows.Down i) nat;
            ])
        (round_trips Encoding.Rows.edit_codec);
      property "mail content round-trips, however deeply nested"
        ~print:(Show.expr Text.codec)
        (Gen.expr ~photo:Gen.photo_id ~album:Gen.album_id ~event:Gen.event_id
           ~form:Gen.form_id Gen.text)
        (round_trips (Mail.expr_codec Text.codec));
      case "a mail's encoding is a tag, a length and a payload for each part"
        (fun () ->
          let text s = Option.get (Domain.Text.parse s) in
          Check.equal ~pp:Show.string
            ~expected:"c36:h3:2Hit6:a: <b>r11:e1:3d0:f1:4i0:a0:"
            ((Mail.expr_codec Text.codec).encode
               (Col
                  (Proof.Lists.make
                     (Domain.Mail.Header (H2, text "Hi"))
                     [
                       Text (text "a: <b>");
                       Row
                         (Proof.Lists.make
                            (Domain.Mail.Event (Domain.Event.Id.of_int 3))
                            [ Divider; Form (Domain.Form.Id.of_int 4) ]);
                       Invite;
                       Replies;
                     ]))));
      property "no part of a mail's encoding cut short decodes"
        ~print:(fun (tree, _) -> Show.expr Text.codec tree)
        G.(
          pair
            (Gen.expr ~photo:Gen.photo_id ~album:Gen.album_id
               ~event:Gen.event_id ~form:Gen.form_id Gen.text)
            nat)
        (fun (tree, n) ->
          let codec = Mail.expr_codec Text.codec in
          let s = codec.encode tree in
          Result.is_error
            (codec.decode (String.sub s 0 (n mod String.length s))));
      property "mail content round-trips with its texts' ids, new or stored"
        ~print:Mail.content_codec.encode
        (Gen.expr ~photo:Gen.photo_id ~album:Gen.album_id ~event:Gen.event_id
           ~form:Gen.form_id
           (G.option (G.map Domain.Localised.Id.of_int Gen.id)))
        (round_trips Mail.content_codec);
      property "a mail editor's fields decode to the tree they encode"
        ~print:(fun tree -> Show.fields (Mail.encode "" tree))
        (Gen.expr ~photo:Gen.photo_id ~album:Gen.album_id ~event:Gen.event_id
           ~form:Gen.form_id
           (G.pair
              (G.option (G.map Domain.Localised.Id.of_int Gen.id))
              G.string))
        (fun tree -> Mail.draft (Mail.encode "Hello" tree) = Ok tree);
      property "a mail's audience round-trips through its query"
        G.(
          map Gen.group
            (list_size (int_range 0 3)
               (oneof
                  [
                    map (fun e -> Domain.Mail.Invitees e) Gen.event_id;
                    map2
                      (fun e r -> Domain.Mail.Replied (e, r))
                      Gen.event_id
                      (oneof_list Domain.Event.responses);
                    map (fun e -> Domain.Mail.Unreplied e) Gen.event_id;
                    map (fun f -> Domain.Mail.Unanswered f) Gen.form_id;
                  ])))
        (fun a -> Mail.decode_audience (Mail.audience_query a) = Ok a);
      property "every edit of a mail round-trips through its button"
        (let events = [ Domain.Event.Id.of_int 1; Domain.Event.Id.of_int 2 ]
         and forms = [ Domain.Form.Id.of_int 3 ]
         and photos = [ Domain.Photo.Id.of_int 4 ]
         and albums = [ Domain.Photo.Album.Id.of_int 5 ] in
         let path = G.(list_size (int_range 0 3) (int_range 0 5)) in
         G.oneof
           [
             G.map2
               (fun p node -> Domain.Mail.Add (p, node))
               path
               (G.oneof_list (Mail.blanks { events; forms; photos; albums }));
             G.map (fun p -> Domain.Mail.Remove p) path;
             G.map (fun p -> Domain.Mail.Up p) path;
             G.map (fun p -> Domain.Mail.Down p) path;
           ])
        (round_trips
           (Mail.edit_codec
              {
                events = [ Domain.Event.Id.of_int 1; Domain.Event.Id.of_int 2 ];
                forms = [ Domain.Form.Id.of_int 3 ];
                photos = [ Domain.Photo.Id.of_int 4 ];
                albums = [ Domain.Photo.Album.Id.of_int 5 ];
              }));
      case "an event needs a complete address" (fun () ->
          let fields =
            Event.encode Language.En_gb (QCheck2.Gen.generate1 Gen.event)
            |> List.map (fun (k, v) ->
                if k = line_1 || k = post_code then (k, "") else (k, v))
          in
          Check.equal ~pp:(Show.list Fun.id) ~expected:[ line_1; post_code ]
            (errors_for fields (Event.decode Language.En_gb)));
      case "a choice question needs options" (fun () ->
          Check.equal ~pp:(Show.list Fun.id)
            ~expected:[ Form.Question.Name.options ]
            (errors_for
               [
                 (Form.Question.Name.prompt, "Main?");
                 (Form.Question.Name.kind, Form.Question.Kind.codec.encode One);
                 (Form.Question.Name.choice, "");
                 (Form.Question.Name.options, " ");
               ]
               (Form.Question.decode Language.En_gb)));
      case "decode errors name only the offending fields" (fun () ->
          let replace k v = (k, v) :: List.remove_assoc k user_fields in
          Check.all
            [
              Check.equal ~pp:(Show.list Fun.id) ~expected:[ email ]
                (errors_for (replace email "not-an-email") User.decode);
              Check.equal ~pp:(Show.list Fun.id) ~expected:[ first_name ]
                (errors_for (replace first_name "   ") User.decode);
              Check.equal ~pp:(Show.list Fun.id) ~expected:[ "surprise" ]
                (errors_for (("surprise", "!") :: user_fields) User.decode);
            ]);
      property "listing decodes bounded offset and limit"
        G.(pair (int_range 0 10_000) (int_range 1 100))
        (fun (off, lim) ->
          let fields =
            [ ("from", string_of_int off); ("size", string_of_int lim) ]
          in
          Result.map Encoding.Listing.encode (listing fields) = Ok fields);
      case "listing defaults when absent" (fun () ->
          Check.equal ~expected:(Ok Encoding.Listing.default) (listing []));
      case "listing rejects out-of-range and unknown parameters" (fun () ->
          Check.all
            [
              Check.error (listing [ ("size", "0") ]);
              Check.error (listing [ ("size", "101") ]);
              Check.error (listing [ ("from", "-1") ]);
              Check.error (listing [ ("page", "2") ]);
            ]);
    ]
