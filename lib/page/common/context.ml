type t = {
  csrf : string;
  path : Path.t;
  theme : Theme.t;
  stylesheet : Path.t;
  notices : string list;
  user : Domain.User.id Domain.User.user option;
  sign_in : Domain.Auth.id -> string;
}
