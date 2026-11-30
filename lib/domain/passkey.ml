type id = Id of int
type draft = unit

let id_to_int (Id id) = id

type 'id t = {
  id : 'id;
  user : User.id;
  credential : string;
  key : string;
  counter : int;
}
