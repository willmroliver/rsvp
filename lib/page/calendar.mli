type zone

val london : zone
val media : string

val file :
  Lang.t ->
  zone ->
  origin:Uri.t ->
  now:float ->
  Domain.Event.id Domain.Event.t list ->
  string

val google : Lang.t -> zone -> _ Domain.Event.t -> Uri.t
