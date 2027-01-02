module S = Proof.Strings
module Lists = Proof.Lists
open QCheck2.Gen
open Domain

let lower = char_range 'a' 'z'
let digit = char_range '0' '9'
let alpha = oneof [ lower; char_range 'A' 'Z' ]
let alnum = oneof [ lower; digit ]
let visible = char_range '!' '~'
let between lo hi c = string_size ~gen:c (int_range lo hi)

let non_empty =
  let+ s = between 1 30 printable in
  Option.get @@ S.non_empty @@ S.of_string s

let text_string =
  let+ words = list_size (int_range 1 4) (between 1 8 visible) in
  String.concat " " words

let text = map (fun s -> Option.get @@ Text.parse s) text_string
let language = oneof_list Language.all
let english = Localised.make Language.En_gb

let localised =
  let* source = language and* first = text in
  let+ edits = list_size (int_range 0 4) (triple bool language text) in
  List.fold_left
    (fun t (edit, l, x) ->
      if edit then Localised.update l x t else Localised.translate l x t)
    (Localised.make source first)
    edits

let is_leap y = (y mod 4 = 0 && y mod 100 <> 0) || y mod 400 = 0

let days_in_month y = function
  | 2 -> if is_leap y then 29 else 28
  | 4 | 6 | 9 | 11 -> 30
  | _ -> 31

let date_ints =
  let* year = int_range 1 9999 and* month = int_range 1 12 in
  let+ day = int_range 1 (days_in_month year month) in
  (year, month, day)

let datetime =
  let+ year, month, day = date_ints
  and+ hour = int_range 0 23
  and+ minute = int_range 0 59 in
  Result.get_ok @@ Calendar.make_datetime ~year ~month ~day ~hour ~minute

let span =
  let+ a = datetime and+ b = datetime in
  Calendar.make_span a b

let email_string =
  let+ local = between 1 20 alnum
  and+ domain = between 1 15 alnum
  and+ tld = between 2 6 lower in
  local ^ "@" ^ domain ^ "." ^ tld

let mobile_string =
  let+ digits = between 7 14 digit and+ intl = bool in
  if intl then "+" ^ digits else "0" ^ digits

let email = map (fun s -> Result.get_ok @@ Contact.parse_email s) email_string

let mobile =
  map (fun s -> Result.get_ok @@ Contact.parse_mobile s) mobile_string

let id = int_range 1 1_000_000

let profile =
  let+ first_name = text
  and+ last_name = option text
  and+ email = option email
  and+ mobile = option mobile
  and+ language = language in
  ({ first_name; last_name; email; mobile; language } : User.profile)

let partial =
  let+ line_1 = option text
  and+ line_2 = option text
  and+ city = option text
  and+ country = option text
  and+ post_code = option text in
  ({ line_1; line_2; city; country; post_code } : Address.partial)

let complete =
  let+ line_1 = text
  and+ line_2 = option text
  and+ city = option text
  and+ country = option text
  and+ post_code = text in
  ({ line_1; line_2; city; country; post_code } : Address.complete)

let settings =
  let+ name = option text and+ address = option complete in
  ({ name; address } : Household.settings)

let event =
  let+ title = text
  and+ schedule = span
  and+ venue = text
  and+ address = complete
  and+ description = option text in
  ({
     id = ();
     title = english title;
     schedule;
     venue;
     address;
     description = Option.map english description;
     forms = [];
   }
    : Event.(draft t))

let choices id labels =
  Option.get
    (Lists.of_list
       (List.mapi
          (fun n label ->
            ({ id = id n; key = None; label = english label } : _ Form.Choice.t))
          (List.sort_uniq compare labels)))

let questions id choice =
  let pack kind prompt =
    Form.Question.with_id id (Form.Question.make (english prompt) kind)
  in
  let* prompt = text in
  let options = map (choices choice) (list_size (int_range 1 4) text) in
  oneof
    [
      pure (pack Free prompt);
      pure (pack Photos prompt);
      map (fun cs -> pack (One cs) prompt) options;
      map (fun cs -> pack (Many cs) prompt) options;
    ]

let question id = questions id (fun n -> Form.Choice.Id.of_int (n + 1))
let draft_question = questions () (fun _ -> ())

let with_id i profile : User.t =
  { id = User.Id.of_int i; profile; role = Guest; sign_in = Link }

let admin id =
  Option.get
    (User.admin
       { id; profile = generate1 profile; role = Admin; sign_in = Link })

let household =
  let+ s = settings and+ users = list_size (int_range 1 4) profile in
  Option.get
    (Household.make (Household.Id.of_int 1) s
       (List.mapi (fun i g -> with_id (i + 1) g) users))

let event_id = map Event.Id.of_int id
let form_id = map Form.Id.of_int id
let photo_id = map Photo.Id.of_int id
let album_id = map Photo.Album.Id.of_int id

let expr ?photo ?album ~event ~form text =
  let terminal =
    oneof
      (Option.fold ~none:[]
         ~some:(fun p ->
           [
             map2
               (fun placement p -> Mail.Photo (placement, p))
               (oneof_list Mail.placements)
               p;
           ])
         photo
      @ Option.fold ~none:[]
          ~some:(fun a -> [ map (fun a -> Mail.Album a) a ])
          album
      @ [
          pure Mail.Divider;
          map (fun t -> Mail.Text t) text;
          map2
            (fun level t -> Mail.Header (level, t))
            (oneof_list Mail.levels) text;
          map (fun e -> Mail.Event e) event;
          map (fun f -> Mail.Form f) form;
          pure Mail.Invite;
          pure Mail.Replies;
        ])
  in
  sized_size (int_bound 16)
  @@ fix (fun expr size ->
      if size = 0 then terminal
      else
        let child = expr (size / 2) in
        let children =
          map2 Lists.make child (list_size (int_range 0 2) child)
        in
        oneof
          [
            terminal;
            map (fun l -> Mail.Row l) children;
            map (fun l -> Mail.Col l) children;
          ])

let digest =
  map
    (fun s -> Option.get (Photo.digest s))
    (string_size
       ~gen:(oneof_list (List.of_seq (String.to_seq "0123456789abcdef")))
       (return 64))

let photo uploader =
  map
    (fun (digest, (format, (width, height)), (taken, caption)) ->
      ({
         id = ();
         digest;
         uploader;
         format;
         dims = { width; height };
         taken;
         caption;
       }
        : Photo.(draft t)))
    (triple digest
       (pair (oneof_list Photo.formats)
          (pair (int_range 1 9000) (int_range 1 9000)))
       (pair (option datetime) (option text)))

let key =
  oneof
    [
      map (fun n -> Photo.Album.Guest (User.Id.of_int n)) id;
      map (fun n -> Photo.Album.Household (Household.Id.of_int n)) id;
      map (fun n -> Photo.Album.Invitees (Event.Id.of_int n)) id;
      map (fun n -> Photo.Album.Asked (Form.Id.of_int n)) id;
    ]

let group keys =
  Option.fold ~none:User.everyone ~some:User.only (Lists.of_list keys)

let album keys =
  map
    (fun ((title, description), (access, chosen)) ->
      ({ id = (); title; description; audience = group chosen; access }
        : Photo.Album.(draft t)))
    (pair
       (pair localised (option localised))
       (pair (oneof_list Photo.Album.accesses) keys))

let page (args : Encoding.Listing.args) items : _ Encoding.Listing.page =
  let first = Encoding.Listing.Offset.to_int args.off in
  {
    args;
    total = List.length items;
    items =
      List.filteri
        (fun n _ ->
          n >= first && n < first + Encoding.Listing.Limit.to_int args.lim)
        items;
  }
