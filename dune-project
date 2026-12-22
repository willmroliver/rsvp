(lang dune 3.24)

(implicit_transitive_deps false)

(name rsvp)

(generate_opam_files true)

(source
 (github willmroliver/rsvp))

(authors "Will Oliver")

(maintainers "Will Oliver")

(package
 (name rsvp)
 (synopsis "Wedding RSVP site")
 (description "Server-rendered wedding RSVP site built on Dream, Tyxml and Petrol")
 (depends
  (ocaml (>= 5.5))
  dune
  (dream (= 1.0.0~alpha8))
  (tyxml (>= 5.0))
  (petrol (>= 1.2))
  (caqti-lwt (>= 2.3))
  (caqti-driver-sqlite3 (>= 2.3))
  lwt_ppx
  (qrc (>= 0.2))
  (yojson (>= 3.0))
  (webauthn (>= 0.2))
  (cohttp-lwt-unix (>= 6.0))
  lwt_ssl
  (base64 (>= 3.1))
  (digestif (>= 1.2))
  (qcheck-core (and :with-test (>= 0.91)))))
