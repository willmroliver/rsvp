open Port
open Domain
open Lwt_result.Syntax

module Make
    (Context : Context)
    (S : sig
      module Photos : Stores.Photos with type db = Context.db
      module Households : Stores.Households with type db = Context.db
      module Files : Files
    end) =
struct
  open Context

  let store ctx ~bucket ~file ((p : Photo.draft Photo.t), content) =
    let* existing = S.Photos.of_digest ~db:ctx.db p.digest in
    match existing with
    | Some found -> Lwt_result.return found.id
    | None ->
        let key, kind = file p in
        let* () = S.Files.put ~bucket ~kind key content in
        S.Photos.insert ~db:ctx.db p

  let create ctx ~bucket ~file uploads = all (store ctx ~bucket ~file) uploads
  let list ctx () = S.Photos.list ~db:ctx.db

  let uploader ctx (p : _ Photo.t) =
    match p.uploader with
    | Some u ->
        let+ h = S.Households.of_user ~db:ctx.db u in
        Household.user h u
    | None -> Lwt_result.return None

  let get ctx id =
    let* p = S.Photos.get ~db:ctx.db id in
    let+ u = uploader ctx p in
    (p, u)

  let own ?by ctx id =
    let* p = S.Photos.get ~db:ctx.db id in
    match by with
    | None -> Lwt_result.return p
    | Some user ->
        Option.fold
          ~none:(Lwt_result.fail Error.Not_found)
          ~some:Lwt_result.return (Photo.uploaded_by user p)

  let update ?by ctx id caption =
    let* p = own ?by ctx id in
    S.Photos.update ~db:ctx.db { p with caption }

  let delete ?by ctx ~bucket ~file id =
    let* p = own ?by ctx id in
    let* () = S.Photos.delete ~db:ctx.db id in
    let+ () = S.Files.delete ~bucket (fst (file p)) in
    p
end
