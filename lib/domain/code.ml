type id = Id of int
type draft = unit

let id_to_int (Id id) = id

type 'id t = {
  id : 'id;
  user : User.id;
  digest : string;
  expires : int;
  tries : int;
}

let digits = 6
let lifetime = 600
let attempts = 5
let hour = 3600
let hourly = 3

let make ~now ~user ~digest codes =
  let recent =
    List.filter
      (fun c -> c.user = user && c.expires - lifetime > now - hour)
      codes
  in
  if List.length recent < hourly then
    Some { id = (); user; digest; expires = now + lifetime; tries = 0 }
  else None

let live ~now c = if now < c.expires && c.tries < attempts then Some c else None
let tried c = { c with tries = c.tries + 1 }
