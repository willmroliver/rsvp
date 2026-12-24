type ('link, 'user, 'proof) t = { link : 'link; user : 'user; proof : 'proof }

let cookie = "session"
let year = 365. *. 24. *. 60. *. 60.

let read ~secure req =
  Option.bind (Dream.cookie ~secure req cookie) (fun v ->
      let ids link user proof =
        let open Option.Syntax in
        let+ l = int_of_string_opt link and+ u = int_of_string_opt user in
        (l, Some (u, proof))
      in
      match String.split_on_char ':' v with
      | [ link ] -> Option.map (fun l -> (l, None)) (int_of_string_opt link)
      | [ link; user ] -> ids link user None
      | [ link; user; proof ] -> ids link user (Some proof)
      | _ -> None)

let write ~secure ?user response req link =
  Dream.set_cookie ~secure response req cookie
    (String.concat ":"
       (string_of_int link
       :: Option.fold ~none:[]
            ~some:(fun (user, proof) -> [ string_of_int user; proof ])
            user))
    ~max_age:year ~http_only:true ~same_site:(Some `Lax)
