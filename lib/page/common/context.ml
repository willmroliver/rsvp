type t = {
  csrf : string;
  path : Path.t;
  theme : Theme.t;
  stylesheet : Path.t;
  notices : string list;
  user : Domain.User.(id t) option;
  lang : Lang.t;
  maps : string option;
  images : Platform.Cloudflare.Images.delivery;
}
