type t = {
  csrf : string;
  path : Path.t;
  theme : Theme.t;
  stylesheet : Path.t;
  notices : string list;
  admin : bool;
  sign_in : Domain.Auth.id -> string;
}
