open Tyxml.Html
open Html
open Component
module Error = Wire.Common.Error
open Common
open Common.Entry

module type S = sig
  type 'k t
  type _ field
  type any = Any : _ field -> any

  val all : any list
  val get : 'k t -> 'a field -> 'a
  val name : 'a field -> string
  val encode_field : 'a field -> 'a -> (string * string) list
  val encode : _ t -> (string * string) list
  val label : 'a field -> string
  val widget : 'a field -> 'a Widget.t
  val show : 'a field -> 'a -> string
end

let optional show = Option.fold ~none:"" ~some:show
let plural n one many = Printf.sprintf "%d %s" n (if n = 1 then one else many)

module Make (S : S) = struct
  let prefill r = of_values (S.encode r)

  let input ?scope entry f =
    Widget.render ?scope ~name:(S.name f) ~label:(S.label f)
      ~encode:(fun v -> List.map snd (S.encode_field f v))
      (S.widget f) entry

  let inputs ?scope entry =
    List.map (fun (S.Any f) -> input ?scope entry f) S.all

  let show r f = S.show f (S.get r f)
  let headers = List.map (fun (S.Any f) -> S.label f)
  let cells fields r = List.map (fun (S.Any f) -> [ txt (show r f) ]) fields

  let display ?(fields = S.all) r =
    List.map (fun (S.Any f) -> (S.label f, show r f)) fields

  let details ?fields r = Details.view (display ?fields r)

  let section : _ S.t Section.t =
    {
      display = (fun r -> display r);
      prefill = S.encode;
      inputs = (fun _ ~scope entry -> inputs ~scope entry);
    }
end
