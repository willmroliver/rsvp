open Common

module Stores = struct
  include Persistence.Sqlite3.Stores
  module Files = Platform.Files
end

let file = Wire.Photo.stored

let parse uploader content =
  match
    ( Wire.Photo.sniff content,
      Domain.Photo.digest (Platform.Files.digest content) )
  with
  | None, _ | _, None -> Lwt.return_error "not a photo"
  | Some format, Some digest -> (
      match%lwt Platform.Exiftool.read ~tags:Wire.Photo.tags content with
      | Error e -> Lwt.return_error e
      | Ok line -> (
          match Wire.Photo.exif line with
          | Error e -> Lwt.return_error e
          | Ok (dims, taken) ->
              Lwt_result.map
                (fun stripped ->
                  ( ({
                       id = ();
                       digest;
                       uploader = Some uploader;
                       format;
                       dims;
                       taken;
                       caption = None;
                     }
                      : Domain.Photo.(draft t)),
                    stripped ))
                (Platform.Exiftool.strip ~groups:[ "gps"; "location" ] content))
      )

let files parts =
  List.concat_map
    (fun (field, values) ->
      List.filter_map
        (fun (name, content) ->
          match (name, content) with
          | (None | Some ""), _ | _, "" -> None
          | Some name, content -> Some (field, name, content))
        values)
    parts

let fields parts =
  List.concat_map
    (fun (field, values) ->
      List.filter_map
        (fun (name, value) ->
          match name with None -> Some (field, value) | Some _ -> None)
        values)
    parts

let parse_all uploader files =
  let%lwt parsed =
    Lwt_list.map_s
      (fun (key, name, content) ->
        match%lwt parse uploader content with
        | Ok upload -> Lwt.return (Either.Left (key, upload))
        | Error e ->
            Dream.log "upload %s refused: %s" name e;
            Lwt.return (Either.Right name))
      files
  in
  Lwt.return (List.partition_map Fun.id parsed)

let uploads uploader pipeline =
  In.multipart @@ fun parts ->
  In.source
    (fun _ ->
      let%lwt parsed, refused =
        parse_all uploader
          (List.filter_map
             (fun (field, name, content) ->
               match field with
               | f when f = Wire.Photo.upload -> Some ((), name, content)
               | _ -> None)
             (files parts))
      in
      Lwt.return_ok (List.map snd parsed, refused))
    pipeline

let uploaded destination (refused : string list) (ids : Domain.Photo.id list)
    req =
  let l = lang req in
  let said =
    String.concat " "
      ((match ids with
         | [] -> []
         | ids -> [ l.notice.photos_uploaded ~count:(List.length ids) ])
      @
      match refused with
      | [] -> []
      | names -> [ l.notice.photos_refused ~names:(String.concat ", " names) ])
  in
  match (Dream.header req "Accept", ids) with
  | Some "text/plain", [] -> Dream.respond ~status:`Bad_Request said
  | Some "text/plain", _ :: _ -> Dream.respond said
  | _ -> Out.to_path ~notice:(Fun.const said) destination () req

let urls (config : Config.t) p =
  List.map
    (fun path -> Uri.to_string (Path.absolute config.origin path))
    (Page.Part.Photo.file p
    :: List.map
         (fun size ->
           Platform.Cloudflare.Images.path Transformed (Domain.Photo.edge size)
             (Page.Part.Photo.file p))
         Domain.Photo.sizes)

let purge (config : Config.t) p =
  match config.cache with
  | Some cache -> (
      match%lwt Platform.Cloudflare.Cache.purge cache (urls config p) with
      | Ok () -> Lwt.return_unit
      | Error e ->
          Dream.log "photo %d not purged: %s" (Domain.Photo.Id.to_int p.id) e;
          Lwt.return_unit)
  | None -> Lwt.return_unit

let original (config : Config.t) req =
  match Path.parse Path.original (Dream.param req) with
  | None -> Dream.empty `Not_Found
  | Some ((_, format) as file) -> (
      match%lwt
        Platform.Files.get ~bucket:config.files (Wire.Photo.key file)
      with
      | Ok content ->
          Dream.respond
            ~headers:
              [ ("Content-Type", Wire.Photo.kind format); Headers.immutable ]
            content
      | Error Not_found -> Dream.empty `Not_Found
      | Error e ->
          Dream.log "original %s: %s" (Wire.Photo.name file)
            (Core_error.to_string e);
          Dream.empty `Internal_Server_Error)
