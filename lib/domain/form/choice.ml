module Id = Proof.Ints.Id ()

type id = Id.t
type draft = unit
type 'id t = { id : 'id; key : string option; label : Text.t Localised.t }
