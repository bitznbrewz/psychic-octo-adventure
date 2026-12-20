(lang dune 3.18)

(name bitz)

(generate_opam_files true)

(source
 (github bitznbrewz/psychic-octo-adventure))

(authors "Bitznbrewz")

(maintainers "Bitznbrewz")

(package
 (name bitz)
 (synopsis "Jane Street-style OCaml static site generator for What the Bitz")
 (depends
  (ocaml
   (>= 5.3))
  core
  core_unix
  ppx_jane
  sexplib
  cmarkit
  yaml
  xmlm
  uri
  (expect_test_helpers_core :with-test)
  (base_quickcheck :with-test)
  (ocamlformat
   (and
    (= 0.30.0)
    :with-test))))
