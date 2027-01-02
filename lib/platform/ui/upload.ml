open Tyxml.Html

let style = Css.upload

let input ?(a = []) ~(words : Words.t) ~name ~label ~accept () =
  let id = Forms.field_id name in
  Field.labelled ~label ~id
    (div
       ~a:
         [
           Css.cls Css.upload_zone;
           a_user_data "chosen" (words.chosen ~count:"{count}");
         ]
       [
         input
           ~a:
             ([
                a_input_type `File;
                a_name name;
                a_id id;
                a_multiple ();
                a_accept accept;
              ]
             @ a)
           ();
         span
           ~a:[ a_user_data "prompt" "" ]
           [ Icon.view Upload; txt words.drop_or_choose ];
         span ~a:[ a_user_data "count" ""; a_aria "live" [ "polite" ] ] [];
       ])

let view ~(words : Words.t) ~csrf ~action ~name ~label ~accept =
  Forms.post
    ~a:
      [
        Css.cls style;
        a_enctype "multipart/form-data";
        a_user_data "uploading"
          (words.uploading ~sent:"{sent}" ~total:"{total}");
        a_user_data "not-uploaded" (words.not_uploaded ~name:"{name}");
      ]
    ~csrf ~action
    [
      input ~a:[ a_required () ] ~words ~name ~label ~accept ();
      Stack.view ~dir:Row ~spread:true
        [
          button
            ~a:[ a_button_type `Submit; a_user_data "primary" "" ]
            [ Icon.view Upload; txt words.upload ];
          p ~a:[ a_user_data "status" ""; a_aria "live" [ "polite" ] ] [];
        ];
    ]
