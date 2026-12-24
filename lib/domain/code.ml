module Id = Proof.Ints.Id ()

type id = Id.t
type draft = unit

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
let recent ~now c = c.expires - lifetime > now - hour

let make ~now ~user ~digest recent =
  if List.length recent < hourly then
    Some { id = (); user; digest; expires = now + lifetime; tries = 0 }
  else None

let live ~now c = now < c.expires && c.tries < attempts
let tried c = { c with tries = c.tries + 1 }
