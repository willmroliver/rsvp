open Tyxml.Html

let style = Css.menu

let view ~id content items =
  div
    ~a:[ Css.cls style ]
    [
      button
        ~a:
          [
            a_button_type `Button;
            a_class [ Forms.Class.quiet ];
            a_popovertarget id;
          ]
        content;
      div ~a:[ a_id id; a_popover `Auto ] items;
    ]
