(lang dune 3.0)

(generate_opam_files true)

(package
 (name course_planning)
 (synopsis "Plan an EPFL degree: choose courses, see where they land, check the rules")
 (depends
  (ocaml (>= 4.14))
  dune
  sexplib0
  parsexp
  notty-community))
