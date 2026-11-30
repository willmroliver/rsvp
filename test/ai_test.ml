open Harness
open Rsvp
module G = QCheck2.Gen
module Ai = Platform.Ai
module Cloudflare = Platform.Cloudflare
module Suggestion = Core.Suggestion

let answered =
  {|{
	"result": {
		"response": "Hello, World first appeared in 1974 at Bell Labs when Brian Kernighan included it in the C programming language example. It became widely used as a basic test program due to simplicity and clarity. It represents an inviting greeting from a program to the world."
	},
	"success": true,
	"errors": [],
	"messages": []
}|}

let refused =
  {|{"result":null,"success":false,"errors":[{"code":10000,"message":"Authentication error"}],"messages":[]}|}

let readers =
  Domain.Localised.
    [
      (Event_title, Suggestion.household);
      (Event_description, Suggestion.household);
      (Form_title, Suggestion.guest);
      (Question_prompt, Suggestion.guest);
      (Choice_label, Suggestion.guest);
    ]

let contains s part =
  let n = String.length part in
  let rec at i =
    i + n <= String.length s && (String.sub s i n = part || at (i + 1))
  in
  at 0

let suite =
  suite "Platform.Ai"
    [
      property "a request carries the instructions for a text, then the text"
        G.(triple (oneof_list (List.map fst readers)) Gen.language Gen.text)
        (fun (use, target, text) ->
          let system =
            Suggestion.instructions use ~source:Language.En_gb ~target
          in
          let body =
            Yojson.Safe.from_string
              (Ai.body ~max_tokens:Suggestion.max_tokens ~system
                 (Domain.Text.to_string text))
          in
          List.map
            (fun m ->
              ( Cloudflare.strings (Cloudflare.member "role" m),
                Cloudflare.strings (Cloudflare.member "content" m) ))
            (match Cloudflare.member "messages" body with
            | `List messages -> messages
            | _ -> [])
          = [
              ([ "system" ], [ system ]);
              ([ "user" ], [ Domain.Text.to_string text ]);
            ]
          && Cloudflare.member "max_tokens" body = `Int Suggestion.max_tokens
          && contains system (Language.tag target));
      case "each kind of text is addressed to its readers" (fun () ->
          Check.all
            (List.map
               (fun (use, expected) ->
                 Check.equal ~pp:(String.concat " / ") ~expected:[ expected ]
                   (List.filter
                      (contains
                         (Suggestion.instructions use ~source:Language.En_gb
                            ~target:Language.It))
                      [ Suggestion.guest; Suggestion.household ]))
               readers));
      case "a reply is the model's response, or why there is none" (fun () ->
          Check.all
            [
              Check.equal
                ~expected:
                  (Ok
                     "Hello, World first appeared in 1974 at Bell Labs when \
                      Brian Kernighan included it in the C programming \
                      language example. It became widely used as a basic test \
                      program due to simplicity and clarity. It represents an \
                      inviting greeting from a program to the world.")
                (Ai.reply 200 answered);
              Check.equal ~expected:(Error "401; Authentication error")
                (Ai.reply 401 refused);
              Check.error
                (Ai.reply 200
                   {|{"result":{},"success":true,"errors":[],"messages":[]}|});
              Check.error (Ai.reply 502 "<html>bad gateway</html>");
            ]);
    ]
