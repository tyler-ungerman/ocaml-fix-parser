(lang dune 3.0)

(name fix_parser)

(version 0.1.1)

(generate_opam_files true)

(source
 (github tyler-ungerman/ocaml-fix-parser))

(authors "Tyler Ungerman")

(maintainers "Tyler Ungerman")

(license MIT)

(package
 (name fix_parser)
 (synopsis "A readable FIX tag=value parser, validator and decoder")
 (description
  "Parses FIX 4.2/4.4 messages, validates BodyLength and CheckSum, decodes common message types into typed OCaml values, and ships a fixparse CLI.")
 (depends
  (ocaml
   (>= 4.14))
  (alcotest :with-test)
  (qcheck-core :with-test)))
