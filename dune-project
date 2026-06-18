(lang dune 3.16)
(name mayocc)
(generate_opam_files true)

(package
 (name mayocc)
 (synopsis "A C compiler written in OCaml")
 (description "A C compiler written in OCaml")
 (depends
   (ocaml (>= 5.0))
   (dune (>= 3.16))
   (base (>= v0.17))
   (stdio (>= v0.17))
   (ppx_inline_test :with-test)))
