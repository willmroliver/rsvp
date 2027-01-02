type t = {
  save : string;
  move_up : string;
  move_down : string;
  remove : string;
  delete : string;
  copy : string;
  copied : string;
  download : string;
  previous : string;
  next : string;
  range : first:int -> last:int -> total:int -> string;
  check_highlighted : string;
  choose_an_option : string;
  valid_email : string;
  valid_phone : string;
  number_in_range : string;
  valid_start_and_end : string;
  only_one_answer : string;
  unexpected_answer : string;
  fill_this_in : string;
  upload : string;
  uploading : sent:string -> total:string -> string;
  not_uploaded : name:string -> string;
  drop_or_choose : string;
  chosen : count:string -> string;
}
