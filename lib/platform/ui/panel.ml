type 'k focus = Viewing | Open of 'k * Entry.t

let editing key = function Open (k, e) when k = key -> Some e | _ -> None
let entry key focus = Option.value (editing key focus) ~default:Entry.blank
