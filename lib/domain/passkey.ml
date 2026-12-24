module Id = Proof.Ints.Id ()

type id = Id.t
type draft = unit

type 'id t = {
  id : 'id;
  user : User.id;
  credential : string;
  key : string;
  counter : int;
}
