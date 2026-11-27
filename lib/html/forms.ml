open Tyxml.Html

let id name = "f-" ^ name
let option_id name value = id name ^ "-" ^ value
let hidden (k, v) = input ~a:[ a_input_type `Hidden; a_name k; a_value v ] ()

let post ?(a = []) ~csrf ~action children =
  form
    ~a:(a_action (Path.to_string action) :: a_method `Post :: a)
    (hidden ("dream.csrf", csrf) :: children)

let form ?a ?(submit = [ txt "Submit" ]) ~csrf ~action children =
  post ?a ~csrf ~action
    (children @ [ button ~a:[ a_button_type `Submit ] submit ])

let button_form ?(a = []) ?(fields = []) ~csrf ~action content =
  post ~csrf ~action
    (List.map hidden fields @ [ button ~a:(a_button_type `Submit :: a) content ])

let link ?(a = []) path content =
  Tyxml.Html.a
    ~a:(a_href (Path.to_string path) :: a_class [ "button" ] :: a)
    content
