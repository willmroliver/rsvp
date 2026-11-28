open Tyxml.Html
open Platform.Ui
open Platform.Ui

type kind =
  | Bad_request
  | Signed_out
  | Forbidden
  | Not_found
  | Conflict
  | Server_error

let title = function
  | Bad_request -> "That didn't look right"
  | Signed_out -> "Please use your invitation link"
  | Forbidden -> "Not allowed"
  | Not_found -> "Nothing here"
  | Conflict -> "That clashes with something"
  | Server_error -> "Something went wrong"

let explanation = function
  | Bad_request ->
      "The request couldn't be understood. Please go back and try again."
  | Signed_out ->
      "Open the link from your invitation to see your RSVP and details."
  | Forbidden -> "You don't have access to this page."
  | Not_found -> "The page you're looking for doesn't exist."
  | Conflict -> "This change conflicts with existing data."
  | Server_error -> "Please try again in a moment."

let view kind ctx =
  Layout.page ~title:(title kind) ctx
    [
      Card.view
        [
          Stack.view
            [
              p [ txt (explanation kind) ];
              Forms.button_link (Path.link Path.home ())
                [ Icon.(view HomeOutline); txt "Home" ];
            ];
        ];
    ]
