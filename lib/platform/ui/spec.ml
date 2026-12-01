module type S = sig
  type 'k t
  type _ field
  type any = Any : _ field -> any

  val all : any list
  val get : 'k t -> 'a field -> 'a
  val name : 'a field -> string
  val encode_field : 'a field -> 'a -> (string * string) list

  type lang

  val words : lang -> Words.t
  val label : lang -> 'a field -> string
  val widget : lang -> 'a field -> 'a Widget.t
  val show : lang -> 'a field -> 'a -> string
end

let optional show = Option.fold ~none:"" ~some:show

module Make (S : S) = struct
  let input lang ?scope entry f =
    Widget.render ~words:(S.words lang) ?scope ~name:(S.name f)
      ~label:(S.label lang f)
      ~encode:(fun v -> List.map snd (S.encode_field f v))
      (S.widget lang f) entry

  let inputs lang ?scope entry =
    List.map (fun (S.Any f) -> input lang ?scope entry f) S.all

  let display lang r =
    List.map
      (fun (S.Any f) -> (S.label lang f, S.show lang f (S.get r f)))
      S.all
end
