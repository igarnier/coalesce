(lang dune 3.24)

(name coalesce)

(generate_opam_files true)

(source
 (github igarnier/coalesce))

(authors "Ilias Garnier <igarnier@protonmail.com>")

(maintainers "Ilias Garnier <igarnier@protonmail.com>")

(license Apache-2.0)

(documentation https://url/to/documentation)

(package
 (name coalesce)
 (synopsis "Hierarchical task tracking with dependencies, versioned in git")
 (description
  "A server tracking engineering work as a hierarchy of tasks with dependency constraints, with a web UI and an agent-friendly CLI. All state is stored as plain files in git.")
 (depends
  (ocaml
   (>= 5.3))
  (otoml
   (>= 1.0.5))
  (yojson
   (>= 2.2))
  (eio_main
   (>= 1.2))
  (cmdliner
   (>= 1.3))
  (cohttp-eio
   (>= 6.0))
  (uri
   (>= 4.4))
  (dune-configurator :build)
  (base64
   (>= 3.5))
  (digestif
   (>= 1.2))
  (tls
   (>= 2.0))
  (tls-eio
   (>= 2.0))
  (ca-certs
   (>= 1.0))
  (domain-name
   (>= 0.4))
  (mirage-crypto-rng
   (>= 2.0))
  (ohex
   (>= 0.2))
  (stringext
   (>= 1.6))
  conf-libargon2
  (vdom
   (>= 0.4))
  (alcotest :with-test)
  (hedgehog
   (and :with-test (>= 0.1)))
  (js_of_ocaml-compiler :with-test)))

; See the complete stanza docs at https://dune.readthedocs.io/en/stable/reference/dune-project/index.html
