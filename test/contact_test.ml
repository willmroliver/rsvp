open Harness
open Rsvp.Domain.Contact
module G = QCheck2.Gen

let print = Show.string
let never_raises f s = ignore (f s : _ result) = ()
let normalised s = String.lowercase_ascii (String.trim s)

let suite =
  suite "Domain.Contact"
    [
      property "parse_email never raises" ~print G.string_printable
        (never_raises parse_email);
      property "parse_email accepts well-formed addresses" ~print
        Gen.email_string (fun s -> Result.is_ok (parse_email s));
      property "emails are trimmed and lowercased" ~print
        G.(
          let+ s = Gen.email_string and+ upper = bool in
          "  " ^ (if upper then String.uppercase_ascii s else s) ^ " ")
        (fun s ->
          Result.map email_to_string (parse_email s) = Ok (normalised s));
      case "parse_email rejects malformed addresses" (fun () ->
          Check.all
            [
              Check.equal
                ~pp:Show.(result string email_error)
                ~expected:(Error EmailEmpty)
                (Result.map email_to_string @@ parse_email "  ");
              Check.equal
                ~pp:Show.(result string email_error)
                ~expected:(Error EmailMissingAt)
                (Result.map email_to_string @@ parse_email "hello");
              Check.equal
                ~expected:(Error (EmailBadSymbol ('@', 0)))
                (Result.map email_to_string @@ parse_email "@x.com");
              Check.equal
                ~expected:(Error (EmailBadSymbol ('@', 3)))
                (Result.map email_to_string @@ parse_email "a@b@c.com");
              Check.equal
                ~expected:(Error (EmailBadSymbol (' ', 1)))
                (Result.map email_to_string @@ parse_email "a b@c.com");
              Check.equal
                ~pp:Show.(result string email_error)
                ~expected:(Error EmailBadDomain)
                (Result.map email_to_string @@ parse_email "a@localhost");
            ]);
      property "parse_mobile never raises" ~print G.string_printable
        (never_raises parse_mobile);
      property "parse_mobile accepts well-formed numbers" ~print
        Gen.mobile_string (fun s ->
          Result.map mobile_to_string (parse_mobile s) = Ok s);
      case "parse_mobile rejects malformed numbers" (fun () ->
          Check.all
            [
              Check.equal
                ~pp:Show.(result string mobile_error)
                ~expected:(Error MobileEmpty)
                (Result.map mobile_to_string @@ parse_mobile "");
              Check.equal
                ~expected:(Error (MobileBadSymbol ('a', 1)))
                (Result.map mobile_to_string @@ parse_mobile "0abc");
              Check.equal
                ~expected:(Error (MobileBadSymbol ('+', 3)))
                (Result.map mobile_to_string @@ parse_mobile "077+00900000");
              Check.equal ~expected:(Error (MobileLength 6))
                (Result.map mobile_to_string @@ parse_mobile "+44 12-34");
              Check.ok (parse_mobile "+44 7700 900-000");
            ]);
    ]
