type outcome = Pass | Fail of string
type expect = Succeed | Known_bug of string
type test = { name : string; expect : expect; run : seed:int -> outcome }
type suite = { title : string; tests : test list }

let suite title tests = { title; tests }
let case name f = { name; expect = Succeed; run = (fun ~seed:_ -> f ()) }
let xfail ~reason t = { t with expect = Known_bug reason }

let property ?(count = 200) ?print name gen prop =
  let t = QCheck2.Test.make ~count ?print ~name gen prop in
  {
    name;
    expect = Succeed;
    run =
      (fun ~seed ->
        match QCheck2.Test.check_exn ~rand:(Random.State.make [| seed |]) t with
        | () -> Pass
        | exception QCheck2.Test.Test_fail (_, cex) ->
            Fail ("counterexample: " ^ String.concat "\n    " cex)
        | exception QCheck2.Test.Test_error (_, cex, e, _) ->
            Fail
              ("raised " ^ Printexc.to_string e ^ "\n    counterexample: " ^ cex));
  }

let contains s part =
  let n = String.length part in
  let rec at i =
    i + n <= String.length s && (String.sub s i n = part || at (i + 1))
  in
  at 0

module Check = struct
  let holds msg b = if b then Pass else Fail msg

  let equal ?(pp = fun _ -> "<no printer>") ~expected actual =
    holds ("expected " ^ pp expected ^ ", got " ^ pp actual) (expected = actual)

  let ok ?(pp = fun _ -> "<no printer>") = function
    | Ok _ -> Pass
    | Error e -> Fail ("expected Ok, got Error " ^ pp e)

  let error = function Error _ -> Pass | Ok _ -> Fail "expected Error, got Ok"

  let all outcomes =
    match
      List.filter_map (function Fail m -> Some m | Pass -> None) outcomes
    with
    | [] -> Pass
    | msgs -> Fail (String.concat "\n    " msgs)
end

type verdict =
  | Passed
  | Failed of string
  | Expected_failure of string * string
  | Fixed

let verdict ~seed t =
  let outcome =
    try t.run ~seed with e -> Fail ("raised " ^ Printexc.to_string e)
  in
  match (t.expect, outcome) with
  | Succeed, Pass -> Passed
  | Succeed, Fail msg -> Failed msg
  | Known_bug reason, Fail msg -> Expected_failure (reason, msg)
  | Known_bug _, Pass -> Fixed

let verbose = Option.is_some (Sys.getenv_opt "VERBOSE")

let report_line name = function
  | Passed -> Printf.sprintf "  \027[32m✓\027[0m %s" name
  | Failed msg -> Printf.sprintf "  \027[31m✗ %s\027[0m\n    %s" name msg
  | Expected_failure (reason, msg) ->
      Printf.sprintf "  \027[33m~\027[0m %s \027[2m(known bug: %s)\027[0m%s"
        name reason
        (if verbose then "\n    " ^ msg else "")
  | Fixed ->
      Printf.sprintf
        "  \027[31m! %s\027[0m\n    marked xfail but passed: remove the marker"
        name

let seed () =
  match Option.bind (Sys.getenv_opt "SEED") int_of_string_opt with
  | Some s -> s
  | None -> Random.State.bits (Random.State.make_self_init ())

let run suites =
  let seed = seed () in
  let results =
    List.map
      (fun s ->
        (s.title, List.map (fun t -> (t.name, verdict ~seed t)) s.tests))
      suites
  in
  let all = List.concat_map snd results in
  let count p = List.length @@ List.filter (fun (_, v) -> p v) all in
  let passed = count (( = ) Passed)
  and failed = count (function Failed _ | Fixed -> true | _ -> false)
  and known = count (function Expected_failure _ -> true | _ -> false) in
  List.iter
    (fun (title, rs) ->
      print_endline ("\n" ^ title);
      List.iter (fun (n, v) -> print_endline @@ report_line n v) rs)
    results;
  Printf.printf "\n%d passed, %d failed, %d known bugs (SEED=%d)\n" passed
    failed known seed;
  exit (if failed = 0 then 0 else 1)
