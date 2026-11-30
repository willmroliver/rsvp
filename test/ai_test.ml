open Harness
open Rsvp
module Ai = Platform.Ai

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

let suite =
  suite "Platform.Ai"
    [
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
