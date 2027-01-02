module Id = Proof.Ints.Id ()

type id = Id.t
type draft = unit
type 'id t = { id : 'id; name : Text.t }
type _ field = Name : Text.t field
type any = Any : _ field -> any

let all = [ Any Name ]
let get : type a. _ t -> a field -> a = fun t -> function Name -> t.name
