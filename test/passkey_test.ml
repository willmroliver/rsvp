open Harness
open Persistence.Sqlite3
module G = QCheck2.Gen
module Passkey = Platform.Auth.Passkey
module Session = Platform.Auth.Session
open Lwt_result.Syntax
module Passkeys = Core.Passkeys.Make (Migrate.Context) (Stores)

let origin = "https://wedding.example"
let webauthn = Result.get_ok (Webauthn.create origin)
let sha256 s = Digestif.SHA256.(to_raw_string (digest_string s))

let bytes n v =
  String.init n (fun i -> Char.chr ((v lsr (8 * (n - 1 - i))) land 0xff))

let json ?(raw = []) fields =
  Yojson.Safe.to_string
    (`Assoc
       (raw
       @ List.map (fun (k, v) -> (k, `String (Dream.to_base64url v))) fields))

let client kind challenge origin =
  Yojson.Safe.to_string
    (`Assoc
       [
         ("type", `String kind);
         ( "challenge",
           `String (Dream.to_base64url (Webauthn.challenge_to_string challenge))
         );
         ("origin", `String origin);
       ])

let data flags count rest =
  sha256 (Webauthn.rpid webauthn) ^ bytes 1 flags ^ bytes 4 count ^ rest

let authenticator =
  let open G in
  let+ key = string_size ~gen:char (return 32)
  and+ credential = string_size ~gen:char (int_range 16 64) in
  (Result.get_ok (Mirage_crypto_ec.P256.Dsa.priv_of_octets key), credential)

let challenge =
  G.map
    (fun s -> Option.get (Webauthn.challenge_of_string s))
    (G.string_size ~gen:G.char (G.return 32))

let create ?(origin = origin) (key, credential) count challenge =
  let point = Mirage_crypto_ec.P256.Dsa.(pub_to_octets (pub_of_priv key)) in
  let cose =
    CBOR.Simple.encode
      (`Map
         [
           (`Int 1, `Int 2);
           (`Int 3, `Int (-7));
           (`Int (-1), `Int 1);
           (`Int (-2), `Bytes (String.sub point 1 32));
           (`Int (-3), `Bytes (String.sub point 33 32));
         ])
  in
  let attested =
    String.make 16 '\000'
    ^ bytes 2 (String.length credential)
    ^ credential ^ cose
  in
  json
    [
      ( "attestationObject",
        CBOR.Simple.encode
          (`Map
             [
               (`Text "fmt", `Text "none");
               (`Text "attStmt", `Map []);
               (`Text "authData", `Bytes (data 0x41 count attested));
             ]) );
      ("clientDataJSON", client "webauthn.create" challenge origin);
    ]

let get ?(origin = origin) ?owner (key, _) count challenge =
  let auth = data 0x01 count ""
  and client_data = client "webauthn.get" challenge origin in
  let signature =
    Result.get_ok
      (X509.Private_key.sign `SHA256 (`P256 key)
         (`Message (auth ^ sha256 client_data)))
  in
  json
    ~raw:(match owner with None -> [ ("userHandle", `Null) ] | Some _ -> [])
    ([
       ("authenticatorData", auth);
       ("clientDataJSON", client_data);
       ("signature", signature);
     ]
    @ Option.fold ~none:[] ~some:(fun o -> [ ("userHandle", o) ]) owner)

let keys a count challenge =
  match Passkey.register webauthn challenge (create a count challenge) with
  | Ok (_, key, counter) -> [ ("mine", key, counter) ]
  | Error e -> failwith e

let read set =
  let req = Dream.request "" and res = Dream.response "" in
  set res req;
  let header = Option.get (Dream.header res "Set-Cookie") in
  Session.read ~secure:false
    (Dream.request
       ~headers:[ ("Cookie", List.hd (String.split_on_char ';' header)) ]
       "")

let admin ?passkeys proof =
  let h = G.generate1 Gen.household in
  let users =
    List.map
      (fun (u : Domain.User.t) -> { u with role = Admin })
      (Proof.Lists.to_list h.users)
  in
  let l =
    Option.get (Domain.Auth.stored (Domain.Auth.Id.of_int 1) h.id users)
  in
  let req = Dream.request "" in
  Dream.set_field req Handler.Common.session
    { link = l; user = List.hd users; proof };
  let res =
    Lwt_main.run
      (Handler.Common.admin ?passkeys (fun _ -> Dream.respond "admin") req)
  in
  (Dream.status_to_int (Dream.status res), Dream.header res "Location")

let suite =
  suite "Passkey"
    [
      property "a registered passkey verifies an assertion it signed"
        G.(tup4 authenticator challenge (int_range 0 1000) (int_range 1 1000))
        (fun (a, c, count, step) ->
          Passkey.verify webauthn c (keys a count c) (get a (count + step) c)
          = Ok ("mine", count + step)
          && Passkey.verify webauthn c (keys a 0 c) (get a 0 c) = Ok ("mine", 0));
      property "an answer to another challenge is refused"
        G.(triple authenticator challenge challenge)
        (fun (a, c, other) ->
          Result.is_error (Passkey.register webauthn other (create a 0 c))
          && Result.is_error
               (Passkey.verify webauthn other (keys a 0 c) (get a 1 c)));
      property "an answer for another origin is refused"
        G.(pair authenticator challenge)
        (fun (a, c) ->
          let origin = "https://evil.example" in
          Result.is_error (Passkey.register webauthn c (create ~origin a 0 c))
          && Result.is_error
               (Passkey.verify webauthn c (keys a 0 c) (get ~origin a 1 c)));
      property "a counter that did not increase is refused"
        G.(triple authenticator challenge (int_range 1 1000))
        (fun (a, c, count) ->
          Result.is_error
            (Passkey.verify webauthn c (keys a count c) (get a count c))
          && Result.is_error
               (Passkey.verify webauthn c (keys a count c) (get a 0 c)));
      property "a key that isn't the user's is refused"
        G.(triple authenticator authenticator challenge)
        (fun (a, b, c) ->
          Result.is_error (Passkey.verify webauthn c (keys a 0 c) (get b 1 c)));
      property "a session cookie reads back as written, in either format"
        G.(
          triple Gen.id Gen.id
            (option
               (pair Gen.id
                  (string_size ~gen:(char_range 'a' 'z') (int_range 0 8)))))
        (fun (link, user, written) ->
          read (fun res req ->
              Session.write ~secure:false ?user:written res req link)
          = Some (link, Option.map (fun (u, p) -> (u, Some p)) written)
          && read (fun res req ->
                 Dream.set_cookie res req Session.cookie
                   (string_of_int link ^ ":" ^ string_of_int user))
             = Some (link, Some (user, None)));
      case "admin pages need a verified passkey only when passkeys are on"
        (fun () ->
          Check.all
            [
              Check.equal ~expected:(200, None) (admin Link);
              Check.equal ~expected:(303, Some "/passkey")
                (admin ~passkeys:webauthn Link);
              Check.equal ~expected:(303, Some "/passkey")
                (admin ~passkeys:webauthn Email);
              Check.equal ~expected:(200, None)
                (admin ~passkeys:webauthn
                   (Passkey (Domain.Passkey.Id.of_int 1)));
            ]);
      case "a second passkey needs the first, and nobody resets their own"
        (fun () ->
          Auth_test.outcome
          @@ Auth_test.with_db (fun db ->
              let ctx = Migrate.context db in
              let* h = Auth_test.household db 2 in
              let a = List.hd (Auth_test.ids h)
              and b = List.nth (Auth_test.ids h) 1 in
              let passkey credential : Domain.Passkey.(draft t) =
                { id = (); user = a; credential; key = ""; counter = 0 }
              in
              let* first = Passkeys.create ctx None (passkey "1") in
              let* second =
                Lwt.map Result.ok (Passkeys.create ctx None (passkey "2"))
              in
              let* _ = Passkeys.create ctx (Some first) (passkey "3") in
              let* own =
                Lwt.map Result.ok (Passkeys.delete ctx ~access:(Gen.admin a) a)
              in
              let* kept = Passkeys.list ctx a in
              let* _ = Passkeys.delete ctx ~access:(Gen.admin b) a in
              let* reset = Passkeys.list ctx a in
              let* ended = Lwt.map Result.ok (Repo.Passkey.get ~db a first) in
              Lwt_result.return
                (Check.all
                   [
                     Check.holds "added a second unverified"
                       (Result.is_error second);
                     Check.holds "reset their own" (Result.is_error own);
                     Check.equal ~expected:2 (List.length kept);
                     Check.equal ~expected:0 (List.length reset);
                     Check.holds "the session's key survived"
                       (Result.is_error ended);
                   ])));
      property "an assertion names its owner, if it was given one"
        G.(triple authenticator challenge Gen.id)
        (fun (a, c, n) ->
          let owner = string_of_int n in
          Passkey.owner (get ~owner a 1 c) = Some owner
          && Passkey.owner (get a 1 c) = None
          && Passkey.owner "not json" = None);
      case
        "saving a passkey makes it how its person signs in, and a reset puts \
         them back on their link" (fun () ->
          Auth_test.outcome
          @@ Auth_test.with_db (fun db ->
              let ctx = Migrate.context db in
              let* h = Auth_test.household db 2 in
              let a = List.hd (Auth_test.ids h)
              and b = List.nth (Auth_test.ids h) 1 in
              let* l =
                Repo.Links.insert ~db
                  (Option.get (Domain.Auth.make h ~links:[] [ a; b ]))
              in
              let passkey : Domain.Passkey.(draft t) =
                { id = (); user = a; credential = "1"; key = ""; counter = 0 }
              in
              let* _ = Passkeys.create ctx None passkey in
              let* saved = Repo.User.get ~db a in
              let* ((owner : Domain.User.t), (link : _ Domain.Auth.link)), keys
                  =
                Passkeys.owned ctx a
              in
              let* _ = Passkeys.delete ctx ~access:(Gen.admin b) a in
              let* reset = Repo.User.get ~db a in
              let* left = Passkeys.list ctx a in
              Lwt_result.return
                (Check.all
                   [
                     Check.holds "signs in with the passkey"
                       (saved.sign_in = Passkey);
                     Check.equal ~expected:a owner.id;
                     Check.equal ~expected:l link.id;
                     Check.equal ~expected:1 (List.length keys);
                     Check.holds "back on the link" (reset.sign_in = Link);
                     Check.equal ~expected:0 (List.length left);
                   ])));
    ]
