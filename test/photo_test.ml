open Harness
module G = QCheck2.Gen

let dims =
  G.map
    (fun (width, height) -> ({ width; height } : Domain.Photo.dims))
    G.(pair (int_range 1 12000) (int_range 1 12000))

let size = G.oneof_list Domain.Photo.sizes
let format = G.oneof_list Domain.Photo.formats
let digest = Gen.digest

let headers : (Domain.Photo.format * string) list =
  [
    (Jpeg, "\xFF\xD8\xFF\xE0");
    (Png, "\x89PNG\r\n\x1a\n");
    (Webp, "RIFF\x00\x00\x00\x00WEBPVP8 ");
    (Heic, "\x00\x00\x00\x18ftypheic\x00\x00\x00\x00mif1heic");
    (Avif, "\x00\x00\x00\x1cftypavif\x00\x00\x00\x00avifmif1miaf");
    (Heic, "\x00\x00\x00\x18ftypmif1\x00\x00\x00\x00mif1heic");
  ]

let suite =
  suite "Photo"
    [
      property
        "a size never enlarges, stays within its edge and keeps the ratio"
        G.(pair size dims)
        (fun (size, d) ->
          let f = Domain.Photo.fit size d in
          let long = max d.width d.height in
          f.width <= d.width && f.height <= d.height
          && Option.fold ~none:(f = d)
               ~some:(fun e -> max f.width f.height <= max e (min e long))
               (Domain.Photo.edge size)
          && abs ((f.width * d.height) - (f.height * d.width)) <= long);
      property "sizes are ordered from smallest to largest" dims (fun d ->
          let widths =
            List.map (fun s -> (Domain.Photo.fit s d).width) Domain.Photo.sizes
          in
          List.sort compare widths = widths);
      property "a file's name round-trips"
        G.(pair digest format)
        (fun file -> Wire.Photo.of_name (Wire.Photo.name file) = Some file);
      property "a name that isn't a digest and format is refused"
        G.(string_size (int_range 0 80))
        (fun s ->
          match Wire.Photo.of_name s with
          | Some file -> Wire.Photo.name file = s
          | None -> true);
      property
        "each format is recognised from its first bytes, whatever follows"
        G.(pair (oneof_list headers) (string_size (int_range 0 64)))
        (fun ((format, header), rest) ->
          Wire.Photo.sniff (header ^ rest) = Some format);
      property "anything without a known signature is refused"
        G.(string_size (int_range 0 64))
        (fun s ->
          match Wire.Photo.sniff s with
          | None -> true
          | Some f -> List.mem f Domain.Photo.formats && String.length s >= 3);
      case "metadata gives the upright size and when it was taken" (fun () ->
          Check.all
            [
              Check.equal
                ~expected:
                  (Ok
                     ( ({ width = 3024; height = 4032 } : Domain.Photo.dims),
                       Result.to_option
                         (Domain.Calendar.make_datetime ~year:2026 ~month:6
                            ~day:20 ~hour:18 ~minute:32) ))
                (Wire.Photo.exif "4032\t3024\t6\t-\t2026:06:20 18:32:11\t-\n");
              Check.equal
                ~expected:
                  (Ok (({ width = 800; height = 600 } : Domain.Photo.dims), None))
                (Wire.Photo.exif "800\t600\t-\t-\t-\t-");
              Check.error (Wire.Photo.exif "-\t-\t-\t-\t-\t-");
              Check.error (Wire.Photo.exif "800\t600");
            ]);
      property
        "an object's path keeps the slashes in its key, encoding the rest"
        G.(
          list_size (int_range 1 4)
            (string_size ~gen:(char_range 'a' 'z') (int_range 1 8)))
        (fun segments ->
          let key = String.concat "/" segments in
          Platform.Cloudflare.R2.path "bucket" key = "/bucket/" ^ key);
      case "requests are signed as in AWS's own example" (fun () ->
          Check.equal ~pp:Fun.id
            ~expected:
              "AWS4-HMAC-SHA256 \
               Credential=AKIAIOSFODNN7EXAMPLE/20130524/us-east-1/s3/aws4_request, \
               SignedHeaders=host;range;x-amz-content-sha256;x-amz-date, \
               Signature=f0e8bdb87c964420e857bd35b5d6ed310bd44f0170aba48dd91039c6036bdb41"
            (Platform.Cloudflare.R2.authorization
               ~access_key:"AKIAIOSFODNN7EXAMPLE"
               ~secret_key:"wJalrXUtnFEMI/K7MDENG/bPxRfiCYEXAMPLEKEY"
               ~region:"us-east-1" ~service:"s3" ~now:1369353600. ~meth:"GET"
               ~path:"/test.txt"
               [
                 ("Host", "examplebucket.s3.amazonaws.com");
                 ("Range", "bytes=0-9");
                 ( "x-amz-content-sha256",
                   "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"
                 );
                 ("x-amz-date", "20130524T000000Z");
               ]
               ~payload:
                 "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"));
    ]

let person = G.list_size (G.int_range 0 6) Gen.key
let album = Gen.album (G.list_size (G.int_range 0 4) Gen.key)

let albums =
  Harness.suite "Photo.Album"
    [
      property
        "an album reaches its audience, or everyone, with its own access, and \
         is hidden from anyone else"
        G.(pair person album)
        (fun (person, a) ->
          let reach = Domain.Photo.Album.reach person a in
          match a.audience with
          | Everyone -> reach = a.access
          | Only keys ->
              reach
              =
              if
                List.exists
                  (fun k -> List.mem k person)
                  (Proof.Lists.to_list keys)
              then a.access
              else Hidden);
      property "an audience round-trips through its keys, none being everyone"
        album (fun a ->
          let keys = Wire.User.group_codec Encoding.Codec.identity in
          keys.decode (keys.encode a.audience) = Ok a.audience
          && keys.decode [] = Ok Domain.User.everyone);
      property "a group holds each of its keys once, in no particular order"
        G.(list_size (int_range 1 4) Gen.key)
        (fun keys -> Gen.group keys = Gen.group (List.rev keys @ keys));
      property "photos are asked on a form of its own, and nowhere else"
        G.(
          pair
            (Gen.question (Domain.Form.Question.Id.of_int 1))
            (oneof_list
               [
                 Domain.Form.Alone;
                 Builtin "profile";
                 Event (Domain.Event.Id.of_int 1);
               ]))
        (fun ((Domain.Form.Question.Question q as question), place) ->
          match (q.kind, place) with
          | Photos, (Builtin _ | Event _) ->
              Domain.Form.accepts place question = Photos_alone
          | _ -> Domain.Form.accepts place question = Accepted);
      property "an album's key round-trips" Gen.key (fun k ->
          Wire.Photo.Album.key_codec.decode
            (Wire.Photo.Album.key_codec.encode k)
          = Ok k);
      property "an album round-trips through its form"
        G.(
          pair
            (pair Gen.text (option Gen.text))
            (pair
               (oneof_list Domain.Photo.Album.accesses)
               (list_size (int_range 0 4) Gen.key)))
        (fun ((title, description), (access, keys)) ->
          let a : Domain.Photo.Album.(draft t) =
            {
              id = ();
              title = Gen.english title;
              description = Option.map Gen.english description;
              audience = Gen.group keys;
              access;
            }
          in
          Wire.Photo.Album.decode Language.En_gb
            (Wire.Photo.Album.encode Language.En_gb a)
          = Ok a);
    ]

module Photos =
  Core.Photos.Make
    (Persistence.Sqlite3.Migrate.Context)
    (Handler.Uploads.Stores)

module Albums =
  Core.Albums.Make
    (Persistence.Sqlite3.Migrate.Context)
    (Handler.Uploads.Stores)

module Repo = Persistence.Sqlite3.Repo
open Lwt_result.Syntax

let at hour =
  Result.to_option
    (Domain.Calendar.make_datetime ~year:2026 ~month:6 ~day:20 ~hour ~minute:0)

let span from until =
  Domain.Calendar.make_span (Option.get (at from)) (Option.get (at until))

let ids photos =
  List.sort compare (List.map (fun (p : _ Domain.Photo.t) -> p.id) photos)

let service =
  Harness.suite "Core.Photos"
    [
      property "a filter round-trips through its query"
        G.(
          oneof
            [
              return Domain.Photo.Everything;
              map
                (fun n -> Domain.Photo.Uploaded_by (Domain.User.Id.of_int n))
                Gen.id;
              map
                (fun n -> Domain.Photo.Household (Domain.Household.Id.of_int n))
                Gen.id;
              map
                (fun n -> Domain.Photo.During (Domain.Event.Id.of_int n))
                Gen.id;
              map
                (fun n -> Domain.Photo.Album (Domain.Photo.Album.Id.of_int n))
                Gen.id;
              map
                (fun n -> Domain.Photo.Answered (Domain.Form.Id.of_int n))
                Gen.id;
            ])
        (fun s -> Wire.Photo.read_filter (Wire.Photo.filter_query s) = s);
      property ~count:20
        "the store pages a filter and each album in the order taken, the \
         undated last, each photo between the photos beside it, and an album \
         filled from a filter holds its photos"
        G.(
          triple
            (list_size (int_range 1 10)
               (pair (option (int_range 10 13)) (pair bool bool)))
            (pair (int_range 10 13) (int_range 10 13))
            (pair (int_range 0 10) (int_range 1 4)))
        (fun (photos, (a, b), (off, lim)) ->
          let from, until = (min a b, max a b) in
          Persistence_test.holds
          @@ Persistence_test.with_db (fun db ->
              let* placed =
                Port.all
                  (fun ((hour, _) as facts) ->
                    let draft =
                      {
                        (G.generate1 (Gen.photo None)) with
                        taken = Option.bind hour at;
                      }
                    in
                    let+ id = Repo.Photo.insert ~db draft in
                    ({ draft with id }, facts))
                  photos
              in
              let all = List.map fst placed in
              let album filed =
                let* id =
                  Repo.Albums.insert ~db (G.generate1 (Gen.album (G.return [])))
                in
                let* () =
                  Repo.Album_photo.insert ~db id
                    (List.filter_map
                       (fun ((p : _ Domain.Photo.t), (_, places)) ->
                         if filed places then Some p.id else None)
                       placed)
                in
                Repo.Albums.get ~db id
              in
              let* first = album fst in
              let* second = album snd in
              let event =
                { (G.generate1 Gen.event) with schedule = span from until }
              in
              let args : Encoding.Listing.args =
                {
                  off = Option.get (Encoding.Listing.Offset.of_int off);
                  lim = Encoding.Listing.Limit.clamp lim;
                }
              in
              let taken keep =
                List.map fst
                  (List.sort
                     (fun ((p : _ Domain.Photo.t), (x, _))
                          ((q : _ Domain.Photo.t), (y, _)) ->
                       compare
                         (Option.is_none x, x, p.id)
                         (Option.is_none y, y, q.id))
                     (List.filter (fun (_, facts) -> keep facts) placed))
              in
              let agrees subject keep =
                let expected = taken keep in
                let place =
                  List.mapi (fun i (p : _ Domain.Photo.t) -> (p.id, i)) expected
                in
                let* listed = Repo.Photo.all ~db subject in
                let* page = Repo.Photo.list ~db subject args in
                let* fresh = album (fun _ -> false) in
                let* () =
                  Repo.Album_photo.insert_matching ~db fresh.id subject
                in
                let* filled = Repo.Photo.list ~db (Album fresh.id) args in
                let+ around =
                  Port.all
                    (fun (p : _ Domain.Photo.t) ->
                      Repo.Photo.around ~db subject p.id)
                    all
                in
                listed = expected
                && page = Gen.page args expected
                && filled = page
                && around
                   = List.map
                       (fun (p : _ Domain.Photo.t) ->
                         Option.map
                           (fun i ->
                             ( (if i = 0 then None
                                else List.nth_opt expected (i - 1)),
                               List.nth_opt expected (i + 1) ))
                           (List.assoc_opt p.id place))
                       all
              in
              let* everything = agrees Everything (fun _ -> true) in
              let* e = Repo.Events.insert ~db event in
              let* during =
                agrees (During e) (fun (hour, _) ->
                    Option.fold ~none:false
                      ~some:(fun h -> from <= h && h <= until)
                      hour)
              in
              let* albumed =
                agrees (Album first.id) (fun (_, places) -> fst places)
              in
              let filed = taken (fun (_, places) -> fst places)
              and refiled = taken (fun (_, places) -> snd places) in
              let* listed = Repo.Album_photo.of_albums ~db [ first; second ] in
              let+ paged = Repo.Album_photo.list ~db [ first; second ] args in
              everything && during && albumed
              && listed = [ (first, filed); (second, refiled) ]
              && paged
                 = [
                     (first, Gen.page args filed);
                     (second, Gen.page args refiled);
                   ]));
      case "admins see photos by guest, by household, by event and by album"
        (fun () ->
          Persistence_test.outcome
          @@ Persistence_test.with_db (fun db ->
              let ctx = Persistence.Sqlite3.Migrate.context db in
              let* h = Auth_test.household db 2 in
              let a, b =
                match Proof.Lists.to_list h.users with
                | [ a; b ] -> (a.id, b.id)
                | _ -> failwith "expected two users"
              in
              let* other =
                Persistence_test.found db (G.generate1 Gen.profile)
              in
              let* others = Persistence_test.members db other in
              let photo uploader hour =
                Repo.Photo.insert ~db
                  {
                    (G.generate1 (Gen.photo (Some uploader))) with
                    taken = at hour;
                  }
              in
              let* p1 = photo a 14 in
              let* p2 = photo b 20 in
              let* p3 = photo (List.hd others) 21 in
              let* e =
                Repo.Events.insert ~db
                  { (G.generate1 Gen.event) with schedule = span 19 23 }
              in
              let* album =
                Repo.Albums.insert ~db (G.generate1 (Gen.album (G.return [])))
              in
              let* () =
                Albums.add ctx
                  ~access:(Gen.admin (Domain.User.Id.of_int 1))
                  album [ p1; p3 ]
              in
              let shown s =
                Lwt_result.map
                  (fun (o : Core.Photos.overview) -> ids o.photos.items)
                  (Photos.overview ctx
                     ~access:(Gen.admin (Domain.User.Id.of_int 1))
                     s Encoding.Listing.default)
              in
              let* everything =
                Photos.overview ctx
                  ~access:(Gen.admin (Domain.User.Id.of_int 1))
                  Everything Encoding.Listing.default
              in
              let* by_a = shown (Uploaded_by a) in
              let* household = shown (Household h.id) in
              let* during = shown (During e) in
              let* in_album = shown (Album album) in
              Lwt_result.return
                (Check.all
                   [
                     Check.holds "not everything"
                       (ids everything.photos.items = [ p1; p2; p3 ]);
                     Check.holds "not by a guest" (by_a = [ p1 ]);
                     Check.holds "not by a household" (household = [ p1; p2 ]);
                     Check.holds "not during an event" (during = [ p2; p3 ]);
                     Check.holds "not in an album" (in_album = [ p1; p3 ]);
                     Check.holds "uploads not counted per guest"
                       (List.map
                          (fun ((h : Domain.Household.t), counts) ->
                            ( h.id,
                              List.map
                                (fun ((u : Domain.User.t), n) -> (u.id, n))
                                (Proof.Lists.to_list counts) ))
                          everything.uploads
                       = [
                           (h.id, [ (a, 1); (b, 1) ]);
                           (other, [ (List.hd others, 1) ]);
                         ]);
                   ])));
      case
        "a photo steps through the filter it was opened in, or through them \
         all when that no longer holds it" (fun () ->
          Persistence_test.outcome
          @@ Persistence_test.with_db (fun db ->
              let ctx = Persistence.Sqlite3.Migrate.context db in
              let photo hour =
                Repo.Photo.insert ~db
                  { (G.generate1 (Gen.photo None)) with taken = at hour }
              in
              let* p1 = photo 10 in
              let* p2 = photo 11 in
              let* p3 = photo 12 in
              let* album =
                Repo.Albums.insert ~db (G.generate1 (Gen.album (G.return [])))
              in
              let* () =
                Albums.add ctx
                  ~access:(Gen.admin (Domain.User.Id.of_int 1))
                  album [ p1; p3 ]
              in
              let id = Option.map (fun (p : _ Domain.Photo.t) -> p.id) in
              let* inside =
                Photos.get ctx
                  ~access:(Gen.admin (Domain.User.Id.of_int 1))
                  (Album album) p3
              in
              let* outside =
                Photos.get ctx
                  ~access:(Gen.admin (Domain.User.Id.of_int 1))
                  (Album album) p2
              in
              Lwt_result.return
                (Check.all
                   [
                     Check.holds "not stepping within the album"
                       (id inside.before = Some p1 && id inside.after = None);
                     Check.holds "not falling back to every photo"
                       (outside.from.filter = Everything
                       && id outside.before = Some p1
                       && id outside.after = Some p3);
                   ])));
    ]
