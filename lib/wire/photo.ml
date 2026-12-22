open Domain.Photo
open Encoding
open Field
open Field.GADT

let id_codec = Codec.map id_to_int (fun v -> Id v) int_codec

let format_codec =
  Codec.enum ~all:formats (function
    | Jpeg -> "jpeg"
    | Heic -> "heic"
    | Png -> "png"
    | Webp -> "webp"
    | Avif -> "avif")

let field = "photos"
let kind format = "image/" ^ format_codec.encode format
let name (digest, format) = digest ^ "." ^ format_codec.encode format

let of_name v =
  match String.split_on_char '.' v with
  | [ digest; extension ]
    when String.length digest = 64
         && String.for_all
              (function '0' .. '9' | 'a' .. 'f' -> true | _ -> false)
              digest ->
      Result.to_option
        (Result.map (fun f -> (digest, f)) (format_codec.decode extension))
  | _ -> None

let file (p : _ t) = (p.digest, p.format)
let key file = "originals/" ^ name file
let stored p = (key (file p), kind p.format)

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

let tags =
  [
    "ImageWidth";
    "ImageHeight";
    "Orientation";
    "Rotation";
    "DateTimeOriginal";
    "CreateDate";
  ]

let exif line =
  match String.split_on_char '\t' (String.trim line) with
  | [ width; height; orientation; rotation; original; created ] -> (
      match (int_of_string_opt width, int_of_string_opt height) with
      | Some w, Some h when w > 0 && h > 0 ->
          Ok
            ( upright orientation rotation w h,
              List.find_map taken [ original; created ] )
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

  let id_codec = Codec.map id_to_int (fun v -> Id v) int_codec

  let access_codec =
    Codec.enum ~all:accesses (function
      | Hidden -> "hidden"
      | Viewing -> "viewing"
      | Sharing -> "sharing")

  let kinds =
    [
      ("user", fun n -> User (Domain.User.Id n));
      ("household", fun n -> Household (Domain.Household.Id n));
      ("event", fun n -> Event (Domain.Event.Id n));
      ("form", fun n -> Form (Domain.Form.Id n));
    ]

  let group_codec =
    Codec.
      {
        encode =
          (function
          | User u -> "user-" ^ string_of_int (Domain.User.id_to_int u)
          | Household h ->
              "household-" ^ string_of_int (Domain.Household.id_to_int h)
          | Event e -> "event-" ^ string_of_int (Domain.Event.id_to_int e)
          | Form f -> "form-" ^ string_of_int (Domain.Form.id_to_int f));
        decode =
          (fun v ->
            match String.split_on_char '-' v with
            | [ kind; n ] ->
                Option.to_result ~none:("not a group: " ^ v)
                  (Option.bind (List.assoc_opt kind kinds) (fun make ->
                       Option.map make (int_of_string_opt n)))
            | _ -> Error ("not a group: " ^ v));
      }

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
          | Audience -> Many (many group_codec)
      end)

  let encode language a = Model.encode (language, a)
  let within = "album"
  let query a = [ (within, id_codec.encode a) ]

  let of_query q =
    Option.bind (List.assoc_opt within q) (fun v ->
        Result.to_option (id_codec.decode v))

  let parse language fields =
    let+ title = Model.field fields Title
    and+ description = Model.field fields Description
    and+ access = Model.field fields Access
    and+ groups = Model.field fields Audience in
    ({
       id = ();
       title = Domain.Localised.make language title;
       description = Option.map (Domain.Localised.make language) description;
       audience = audience groups;
       access;
     }
      : draft t)

  let decode language = strict Model.names (parse language)
end

let shown = "shown"

let selection_codec =
  Codec.
    {
      encode =
        (function
        | Everything -> "all"
        | Uploaded_by u -> "user-" ^ string_of_int (Domain.User.id_to_int u)
        | Household h ->
            "household-" ^ string_of_int (Domain.Household.id_to_int h)
        | During e -> "event-" ^ string_of_int (Domain.Event.id_to_int e)
        | Album a -> "album-" ^ string_of_int (Domain.Photo.Album.id_to_int a));
      decode =
        (fun v ->
          match String.split_on_char '-' v with
          | [ "all" ] -> Ok Everything
          | [ kind; n ] ->
              Option.to_result ~none:("not a selection: " ^ v)
                (Option.bind (int_of_string_opt n) (fun n ->
                     match kind with
                     | "user" -> Some (Uploaded_by (Domain.User.Id n))
                     | "household" -> Some (Household (Domain.Household.Id n))
                     | "event" -> Some (During (Domain.Event.Id n))
                     | "album" -> Some (Album (Domain.Photo.Album.Id n))
                     | _ -> None))
          | _ -> Error ("not a selection: " ^ v));
    }

let selection_query s = [ (shown, selection_codec.encode s) ]

let selection q =
  Option.fold ~none:Everything
    ~some:(fun v -> Result.value ~default:Everything (selection_codec.decode v))
    (List.assoc_opt shown q)

let chosen = "photo"

let ids name codec fields =
  Result.map_error
    (fun m -> Encoding.Error.one name (Invalid m))
    ((many codec).decode (Decode.values fields name))

let chosen_photos = ids chosen id_codec
let chosen_albums = ids Album.within Album.id_codec
