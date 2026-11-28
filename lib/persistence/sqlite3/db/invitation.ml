open Common

module Repo = struct
  type db = Caqti_lwt.connection

  let set ~db h events =
    transaction db (fun () ->
        let* () = Household.invite ~db h events in
        Response.prune ~db h)
end
