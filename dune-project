(lang dune 3.0)

(generate_opam_files true)

(package
 (name course_planning)
 (synopsis "EPFL course plan: report and terminal editor")
 (depends
  (ocaml (>= 4.14))
  dune
  notty-community))
