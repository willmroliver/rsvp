module Lists = Platform.Proof.Lists

type id = Id of int

let id_to_int (Id id) = id

type hook = Invited | Replied
type level = H1 | H2 | H3 | H4 | H5 | H6

let levels = [ H1; H2; H3; H4; H5; H6 ]

type 'text expr =
  | Divider
  | Text of 'text
  | Header of level * 'text
  | Event of Event.id
  | Invite
  | Replies
  | Row of 'text expr Lists.non_empty
  | Col of 'text expr Lists.non_empty

let rec map f = function
  | Divider -> Divider
  | Text t -> Text (f t)
  | Header (level, t) -> Header (level, f t)
  | Event id -> Event id
  | Invite -> Invite
  | Replies -> Replies
  | Row l -> Row (Lists.map (map f) l)
  | Col l -> Col (Lists.map (map f) l)

type ('id, 't) t = {
  id : 'id;
  subject : Text.t Localised.t;
  content : ('t, Text.t) Localised.text expr;
}

type _ field =
  | Subject : Text.t field
  | Content : Localised.id option expr field

type any = Any : _ field -> any

let all = [ Any Subject; Any Content ]

let get : type a. Language.t * (_, Localised.id option) t -> a field -> a =
 fun (language, m) -> function
  | Subject -> Localised.get language m.subject
  | Content -> map (fun (t : (_, _) Localised.text) -> t.id) m.content
