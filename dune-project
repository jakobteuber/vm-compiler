(lang dune 3.14)

(name compiler)

(generate_opam_files true)

(source
 (github jakobteuber/vm-compiler))

(authors "Jakob Teuber")

(maintainers "Jakob Teuber")

(license LICENSE)

(documentation https://github.com/jakobteuber/vm-compiler)

(package
 (name compiler)
 (synopsis "A short synopsis")
 (description "A longer description")
 (depends ocaml dune)
 (tags (compiler)))

; See the complete stanza docs at https://dune.readthedocs.io/en/stable/dune-files.html#dune-project
