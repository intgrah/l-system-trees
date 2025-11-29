(lang dune 3.20)

(name l-system-trees)

(generate_opam_files true)

(source
 (github intgrah/l-system-trees))

(authors "Jeremy Chen <git@sl.intgrah.com>")

(maintainers "Jeremy Chen <git@sl.intgrah.com>")

(license BSD-3-Clause)

(documentation https://github.com/intgrah/l-system-trees)

(package
 (name l-system-trees)
 (synopsis "Lindenmayer systems")
 (description "Lindenmayer systems")
 (depends
  (ocaml
   (>= 4.13))
  (dune
   (>= 3.0)))
 (tags
  (graphics "l-systems")))

; See the complete stanza docs at https://dune.readthedocs.io/en/stable/reference/dune-project/index.html
