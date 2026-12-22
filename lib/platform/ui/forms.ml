open Tyxml.Html

module Class = struct
  let button = "button"
  let quiet = "quiet"
  let danger = "danger"
end

let field_id name = "f-" ^ name
let hidden (k, v) = input ~a:[ a_input_type `Hidden; a_name k; a_value v ] ()

let post ?(a = []) ~csrf ~action children =
  form
    ~a:
      (a_action (Http.Route.to_string action)
      :: a_method `Post :: a_novalidate () :: a)
    (hidden ("dream.csrf", csrf) :: children)

let form ?a ~submit ?(actions = []) ~csrf ~action children =
  post ?a ~csrf ~action
    (children
    @ [
        Stack.view ~dir:Row ~spread:true
          (button ~a:[ a_button_type `Submit; a_user_data "primary" "" ] submit
          :: actions);
      ])

let submit_for ?(a = []) id content =
  button ~a:(a_button_type `Submit :: a_form id :: a) content

let button_form ?(a = []) ?(fields = []) ~csrf ~action content =
  post ~csrf ~action
    (List.map hidden fields @ [ button ~a:(a_button_type `Submit :: a) content ])

let link ?(a = []) path content =
  Tyxml.Html.a ~a:(a_href (Http.Route.to_string path) :: a) content

let button_link ?(a = []) ?(classes = []) path =
  link ~a:(a_class (Class.button :: classes) :: a) path
