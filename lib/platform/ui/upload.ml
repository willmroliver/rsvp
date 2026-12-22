open Tyxml.Html

let style = Css.upload

let view ~(words : Words.t) ~csrf ~action ~name ~label ~accept =
  let id = Forms.field_id name in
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
      Field.labelled ~label ~id
        (input
           ~a:
             [
               a_input_type `File;
               a_name name;
               a_id id;
               a_multiple ();
               a_required ();
               a_accept accept;
             ]
           ());
      Stack.view ~dir:Row ~spread:true
        [
          button
            ~a:[ a_button_type `Submit; a_user_data "primary" "" ]
            [ Icon.view Upload; txt words.upload ];
          p ~a:[ a_user_data "status" ""; a_aria "live" [ "polite" ] ] [];
        ];
    ]
