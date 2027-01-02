open Domain.Photo
open Encoding
open Field
open Field.GADT

let id_codec = Codec.map Id.to_int Id.of_int int_codec

let format_codec =
  Codec.enum ~all:formats (function
    | Jpeg -> "jpeg"
    | Heic -> "heic"
    | Png -> "png"
    | Webp -> "webp"
    | Avif -> "avif")

let upload = "photos"
let prefix = "photo"
let kind format = "image/" ^ format_codec.encode format

let name ((digest : digest), format) =
  (digest :> string) ^ "." ^ format_codec.encode format

let of_name v =
  match String.split_on_char '.' v with
  | [ hex; extension ] ->
      let open Option.Syntax in
      let+ d = digest hex
      and+ f = Result.to_option (format_codec.decode extension) in
      (d, f)
  | _ -> None

let file_codec =
  Codec.
    {
      encode = name;
      decode =
        (fun v -> Option.to_result ~none:("not a photo: " ^ v) (of_name v));
    }

let file (p : _ t) = (p.digest, p.format)
let key file = "originals/" ^ name file
let stored ((_, format) as file) = (key file, kind format)

let brands =
  [
    ("heic", Heic);
    ("heix", Heic);
    ("heim", Heic);
    ("heis", Heic);
    ("hevc", Heic);
    ("hevx", Heic);
    ("avif", Avif);
    ("avis", Avif);
  ]

let at bytes offset s =
  String.length bytes >= offset + String.length s
  && String.sub bytes offset (String.length s) = s

let ftyp bytes =
  let size =
    if String.length bytes >= 8 then
      min (String.length bytes) (Int32.to_int (String.get_int32_be bytes 0))
    else 0
  in
  List.filter_map
    (fun offset ->
      if offset + 4 <= size then Some (String.sub bytes offset 4) else None)
    (8 :: List.init (max 0 ((size - 16) / 4)) (fun i -> 16 + (4 * i)))

let sniff bytes =
  List.find_map
    (fun (signature, format) ->
      if List.for_all (fun (offset, s) -> at bytes offset s) signature then
        format ()
      else None)
    [
      ([ (0, "\xFF\xD8\xFF") ], fun () -> Some Jpeg);
      ([ (0, "\x89PNG\r\n\x1a\n") ], fun () -> Some Png);
      ([ (0, "RIFF"); (8, "WEBP") ], fun () -> Some Webp);
      ( [ (4, "ftyp") ],
        fun () -> List.find_map (fun b -> List.assoc_opt b brands) (ftyp bytes)
      );
    ]

let upright orientation rotation width height =
  match (orientation, rotation) with
  | ("5" | "6" | "7" | "8"), _ | _, ("90" | "270") ->
      { width = height; height = width }
  | _ -> { width; height }

let taken v =
  Scanf.sscanf_opt v "%4d:%2d:%2d %2d:%2d" (fun year month day hour minute ->
      Result.to_option
        (Domain.Calendar.make_datetime ~year ~month ~day ~hour ~minute))
  |> Option.join

let width = "ImageWidth"
let height = "ImageHeight"
let orientation = "Orientation"
let rotation = "Rotation"
let original = "DateTimeOriginal"
let created = "CreateDate"
let tags = [ width; height; orientation; rotation; original; created ]

let exif line =
  let values = String.split_on_char '\t' (String.trim line) in
  let read tag =
    Option.value ~default:""
      (List.find_map
         (fun (i, t) -> if t = tag then List.nth_opt values i else None)
         (List.mapi (fun i t -> (i, t)) tags))
  in
  match List.compare_lengths tags values with
  | 0 -> (
      match
        (int_of_string_opt (read width), int_of_string_opt (read height))
      with
      | Some w, Some h when w > 0 && h > 0 ->
          Ok
            ( upright (read orientation) (read rotation) w h,
              List.find_map taken [ read original; read created ] )
      | _ -> Error ("no dimensions in " ^ line))
  | _ -> Error ("unexpected metadata: " ^ line)

module Model =
  Make
    (Domain.Photo)
    (struct
      let name : type a. a field -> string = function Caption -> "caption"

      let wire : type a. a field -> a wire = function
        | Caption -> One (optional Text.codec)
    end)

let encode = Model.encode
let decode = strict Model.names (fun fields -> Model.field fields Caption)

module Album = struct
  open Domain.Photo.Album
  open Decode

  let id_codec = Codec.map Id.to_int Id.of_int int_codec

  let access_codec =
    Codec.enum ~all:accesses (function
      | Hidden -> "hidden"
      | Viewing -> "viewing"
      | Sharing -> "sharing")

  let prefix = "album"

  let key_codec =
    Codec.tagged
      (function
        | Guest u -> (User.prefix, Domain.User.Id.to_int u)
        | Household h -> (Household.prefix, Domain.Household.Id.to_int h)
        | Invitees e -> (Event.prefix, Domain.Event.Id.to_int e)
        | Asked f -> (Form.prefix, Domain.Form.Id.to_int f))
      [
        (User.prefix, fun n -> Guest (Domain.User.Id.of_int n));
        (Household.prefix, fun n -> Household (Domain.Household.Id.of_int n));
        (Event.prefix, fun n -> Invitees (Domain.Event.Id.of_int n));
        (Form.prefix, fun n -> Asked (Domain.Form.Id.of_int n));
      ]

  module Model =
    GADT.Make
      (struct
        include Domain.Photo.Album

        type 'id t = Language.t * 'id Domain.Photo.Album.t
      end)
      (struct
        let name : type a. a field -> string = function
          | Title -> "title"
          | Description -> "description"
          | Access -> "access"
          | Audience -> "audience"

        let wire : type a. a field -> a wire = function
          | Title -> One Text.codec
          | Description -> One (optional Text.codec)
          | Access -> One access_codec
          | Audience -> Many (User.group_codec (many key_codec))
      end)

  let encode language a = Model.encode (language, a)
  let selected = "album"

  let parse language fields =
    let+ title = Model.field fields Title
    and+ description = Model.field fields Description
    and+ access = Model.field fields Access
    and+ audience = Model.field fields Audience in
    ({
       id = ();
       title = Domain.Localised.make language title;
       description = Option.map (Domain.Localised.make language) description;
       audience;
       access;
     }
      : draft t)

  let decode language = strict Model.names (parse language)
end

let users = "users"

let selection_query = function
  | Everything -> []
  | Uploaded_by u ->
      [ (Listing.selection, Codec.tag User.prefix (Domain.User.Id.to_int u)) ]
  | Household h ->
      [
        ( Listing.selection,
          Codec.tag Household.prefix (Domain.Household.Id.to_int h) );
      ]
  | During e ->
      [ (Listing.selection, Codec.tag Event.prefix (Domain.Event.Id.to_int e)) ]
  | Album a ->
      [
        ( Listing.selection,
          Codec.tag Album.prefix (Domain.Photo.Album.Id.to_int a) );
      ]
  | Answered f ->
      [ (Listing.selection, Codec.tag Form.prefix (Domain.Form.Id.to_int f)) ]
  | Users u ->
      [ (Listing.selection, Codec.tag users (Domain.User.Id.to_int u)) ]

let selection q =
  Option.fold ~none:Everything
    ~some:(fun v ->
      Result.value ~default:Everything
        (Codec.untag
           [
             (User.prefix, fun n -> Uploaded_by (Domain.User.Id.of_int n));
             ( Household.prefix,
               fun n -> Household (Domain.Household.Id.of_int n) );
             (Event.prefix, fun n -> During (Domain.Event.Id.of_int n));
             (Album.prefix, fun n -> Album (Domain.Photo.Album.Id.of_int n));
             (Form.prefix, fun n -> Answered (Domain.Form.Id.of_int n));
             (users, fun n -> Users (Domain.User.Id.of_int n));
           ]
           v))
    (List.assoc_opt Listing.selection q)

type search = { term : Domain.Text.t option; args : Listing.args }

let search fields =
  let open Decode in
  let+ term = Field.one ~missing:"" (optional Text.codec) fields Listing.search
  and+ args = Listing.read fields in
  { term; args }

let everyone = { term = None; args = Listing.default }

let term_query =
  Option.fold ~none:[] ~some:(fun t ->
      [ (Listing.search, Text.codec.encode t) ])

let search_query s = term_query s.term @ Listing.encode s.args

let selected_users =
  strict [ users ] (fun fields ->
      Result.bind (values User.id_codec fields users) (fun ids ->
          Option.to_result ~none:(Error.one users Missing)
            (Proof.Lists.of_list ids)))

let selected = "photo"
let selected_photos fields = values id_codec fields selected
let selected_albums fields = values Album.id_codec fields Album.selected
