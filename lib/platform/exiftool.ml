let run args input =
  Lwt.catch
    (fun () ->
      Lwt_process.with_process_full ~timeout:60.
        ("exiftool", Array.of_list ("exiftool" :: args))
        (fun p ->
          let%lwt () =
            Lwt.finalize
              (fun () -> Lwt_io.write p#stdin input)
              (fun () -> Lwt_io.close p#stdin)
          and out = Lwt_io.read p#stdout
          and err = Lwt_io.read p#stderr in
          match%lwt p#status with
          | Unix.WEXITED 0 -> Lwt.return_ok out
          | _ -> Lwt.return_error ("exiftool: " ^ String.trim err)))
    (fun e -> Lwt.return_error ("exiftool: " ^ Printexc.to_string e))

let read ~tags image =
  run ([ "-T"; "-n" ] @ List.map (( ^ ) "-") tags @ [ "-" ]) image

let strip ~groups image =
  run
    (("-q" :: List.map (fun g -> "-" ^ g ^ ":all=") groups) @ [ "-o"; "-"; "-" ])
    image
