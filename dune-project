(lang dune 3.20)

(name mod-rank)

(generate_opam_files true)

(authors "Adam Deslatte <adamdeslatte@gmail.com>")
(maintainers "Adam Deslatte <adamdeslatte@gmail.com>")
(license MIT)

(package
 (name mod-rank)
 (synopsis "Modular ranking engine with online-learning feedback capabilities")
 (description "ModRank provides a purely algebraic, functor-driven approach to item scoring using a hybrid model of fixed prior rules and adaptable contextual weights.")
 (homepage "https://github.com/adamdeslatte/mod-rank")
 (bug_reports "https://github.com/adamdeslatte/mod-rank/issues")
 (depends 
  (ocaml (>= 4.14.0))
  (dune (>= 3.10))))

; See the complete stanza docs at https://dune.readthedocs.io/en/stable/reference/dune-project/index.html
