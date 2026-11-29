open Tyxml.Html
module Error = Encoding.Error
open Entry

module type S = sig
  type 'k t
  type _ field
  type any = Any : _ field -> any

  val all : any list
  val get : 'k t -> 'a field -> 'a
  val name : 'a field -> string
  val encode_field : 'a field -> 'a -> (string * string) list
  val encode : _ t -> (string * string) list

  type lang

  val words : lang -> Words.t
  val label : lang -> 'a field -> string
  val widget : lang -> 'a field -> 'a Widget.t
  val show : lang -> 'a field -> 'a -> string
end

let optional show = Option.fold ~none:"" ~some:show

module Make (S : S) = struct
  let prefill r = of_values (S.encode r)

  let input lang ?scope entry f =
    Widget.render ~words:(S.words lang) ?scope ~name:(S.name f)
      ~label:(S.label lang f)
      ~encode:(fun v -> List.map snd (S.encode_field f v))
      (S.widget lang f) entry

  let inputs lang ?scope entry =
    List.map (fun (S.Any f) -> input lang ?scope entry f) S.all

  let show lang r f = S.show lang f (S.get r f)
  let headers lang = List.map (fun (S.Any f) -> S.label lang f)

  let cells lang fields r =
    List.map (fun (S.Any f) -> [ txt (show lang r f) ]) fields

  let display lang ?(fields = S.all) r =
    List.map (fun (S.Any f) -> (S.label lang f, show lang r f)) fields

  let details lang ?fields r = Details.view (display lang ?fields r)

  let section lang : _ S.t Section.t =
    {
      display = (fun r -> display lang r);
      prefill = S.encode;
      inputs = (fun _ ~scope entry -> inputs lang ~scope entry);
    }
end
