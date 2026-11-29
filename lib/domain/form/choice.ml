type id = Id of int
type draft = unit

let id_to_int (Id id) = id

type 'id t = { id : 'id; key : string option; label : Text.t Localised.t }
