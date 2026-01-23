(lang dune 3.0)
(name qdrant)
(version 0.1.0)

(generate_opam_files true)

(source (github jeong-sik/qdrant-ocaml))
(license MIT)
(authors "yousleepwhen <yousleepwhen@gmail.com>")
(maintainers "yousleepwhen <yousleepwhen@gmail.com>")

(package
 (name qdrant)
 (synopsis "OCaml client for Qdrant vector database")
 (description "Pure OCaml client for Qdrant REST API. Supports vector search, collection management, and point operations.")
 (depends
  (ocaml (>= 5.1.0))
  (dune (>= 3.0))
  (eio (>= 0.12))
  (eio_main (>= 0.12))
  (cohttp-eio (>= 0.1.0))
  (yojson (>= 2.0))
  (uri (>= 4.0))
  (alcotest (and :with-test (>= 1.7)))
  (odoc :with-doc)))