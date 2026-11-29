type ('link, 'user) t = { link : 'link; user : 'user }

let cookie = "session"
let year = 365. *. 24. *. 60. *. 60.

let read ~secure req =
  Option.bind (Dream.cookie ~secure req cookie) (fun v ->
      match List.map int_of_string_opt (String.split_on_char ':' v) with
      | [ Some link ] -> Some (link, None)
      | [ Some link; Some user ] -> Some (link, Some user)
      | _ -> None)

let write ~secure ?user response req link =
  Dream.set_cookie ~secure response req cookie
    (String.concat ":" (List.map string_of_int (link :: Option.to_list user)))
    ~max_age:year ~http_only:true ~same_site:(Some `Lax)
