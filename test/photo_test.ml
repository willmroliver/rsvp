open Harness
module G = QCheck2.Gen
module P = Domain.Photo

let dims =
  G.map
    (fun (width, height) -> ({ width; height } : P.dims))
    G.(pair (int_range 1 12000) (int_range 1 12000))

let size = G.oneof_list P.sizes
let format = G.oneof_list P.formats
let digest = Gen.digest

let headers : (P.format * string) list =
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
          let f = P.fit size d in
          let long = max d.width d.height in
          f.width <= d.width && f.height <= d.height
          && Option.fold ~none:(f = d)
               ~some:(fun e -> max f.width f.height <= max e (min e long))
               (P.edge size)
          && abs ((f.width * d.height) - (f.height * d.width)) <= long);
      property "sizes are ordered from smallest to largest" dims (fun d ->
          let widths = List.map (fun s -> (P.fit s d).width) P.sizes in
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
          | Some f -> List.mem f P.formats && String.length s >= 3);
      case "metadata gives the upright size and when it was taken" (fun () ->
          Check.all
            [
              Check.equal
                ~expected:
                  (Ok
                     ( ({ width = 3024; height = 4032 } : P.dims),
                       Result.to_option
                         (Domain.Calendar.make_datetime ~year:2026 ~month:6
                            ~day:20 ~hour:18 ~minute:32) ))
                (Wire.Photo.exif "4032\t3024\t6\t-\t2026:06:20 18:32:11\t-\n");
              Check.equal
                ~expected:(Ok (({ width = 800; height = 600 } : P.dims), None))
                (Wire.Photo.exif "800\t600\t-\t-\t-\t-");
              Check.error (Wire.Photo.exif "-\t-\t-\t-\t-\t-");
              Check.error (Wire.Photo.exif "800\t600");
            ]);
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

module A = P.Album

let person = G.list_size (G.int_range 0 6) Gen.group
let album = Gen.album (G.list_size (G.int_range 0 4) Gen.group)

let albums =
  Harness.suite "Photo.Album"
    [
      property
        "an album reaches someone in its audience, or everyone, unless hidden"
        G.(pair person album)
        (fun (person, a) ->
          let reached = A.reaches person a <> None in
          match (a.access, a.audience) with
          | Hidden, _ -> not reached
          | _, Everyone -> reached
          | _, Only gs ->
              reached
              = List.exists
                  (fun g -> List.mem g person)
                  (Proof.Lists.to_list gs));
      property "choosing nobody is everyone" album (fun a ->
          A.audience (A.groups a.audience) = a.audience);
      property "only a sharing album takes photos" album (fun a ->
          A.sharing a <> None = (a.access = Sharing));
      property "a group round-trips" Gen.group (fun g ->
          Wire.Photo.Album.group_codec.decode
            (Wire.Photo.Album.group_codec.encode g)
          = Ok g);
      property "an album round-trips through its form"
        G.(
          pair
            (pair Gen.text (option Gen.text))
            (pair (oneof_list A.accesses) (list_size (int_range 0 4) Gen.group)))
        (fun ((title, description), (access, groups)) ->
          let a : A.draft A.t =
            {
              id = ();
              title = Gen.english title;
              description = Option.map Gen.english description;
              audience = A.audience groups;
              access;
            }
          in
          Wire.Photo.Album.decode Language.En_gb
            (Wire.Photo.Album.encode Language.En_gb a)
          = Ok a);
      property "a photo is shown between its neighbours in time"
        G.(list_size (int_range 1 8) (Gen.photo None))
        (fun drafts ->
          let photos =
            P.chronological
              (List.mapi (fun i (p : _ P.t) -> { p with id = P.Id i }) drafts)
          in
          List.for_all
            (fun (p : _ P.t) ->
              match P.around photos p.id with
              | Some (before, q, after) ->
                  q = p
                  && Option.fold ~none:true
                       ~some:(fun b -> P.taken_order b p < 0)
                       before
                  && Option.fold ~none:true
                       ~some:(fun n -> P.taken_order p n < 0)
                       after
              | None -> false)
            photos);
    ]
