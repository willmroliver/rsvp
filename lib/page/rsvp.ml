open Tyxml.Html
open Html
open Component
module Model = Model.Rsvp

let style =
  Style.make "rsvp-form"
    {css|
      display: grid;
      grid-template-columns: 1fr 1fr;
      gap: var(--gap-xl);

      & > * { grid-column: 1 / -1; }
      & > :has([name="arriving_from"]),
      & > :has([name="returning_to"]) { grid-column: auto; }

      @media (width < 40rem) {
        grid-template-columns: 1fr;
        & > * { grid-column: 1 / -1 !important; }
      }
    |css}

let form (ctx : Common.Context.t) state =
  Forms.form ~csrf:ctx.csrf ~action:(Path.link Path.rsvp ())
    ~submit:[ txt "Send" ]
    [ div ~a:[ Style.cls style ] (Model.form state) ]

let view ?existing state ctx =
  Layout.page ~title:"RSVP" ctx
    [
      Card.view ~glass:true
        [
          (match existing with
          | Some rsvp ->
              Editable.view
                ~buttons:
                  ( [ Icon.(view Pencil); txt "Change" ],
                    [ Icon.(view Close); txt "Cancel" ] )
                ~editing:(Common.Record.has_errors state)
                (Model.details rsvp) (form ctx state)
          | None -> form ctx state);
        ];
    ]
