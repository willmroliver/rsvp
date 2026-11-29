type t = {
  csrf : string;
  path : Path.t;
  theme : Theme.t;
  stylesheet : Path.t;
  notices : string list;
  user : Domain.User.id Domain.User.t option;
  sign_in : Domain.Auth.id -> string;
}
