(lang dune 3.18)
(using menhir 3.0)

(name typ)

(generate_opam_files true)

(source
 (github username/reponame))

(authors "Author Name <author@example.com>")

(maintainers "Maintainer Name <maintainer@example.com>")

(license LICENSE)

(documentation https://url/to/documentation)

(package
 (name typ)
 (synopsis "A short synopsis")
 (description "A longer description")
 (depends
  (ocaml (>= 5.5.2))
  menhir
  ppx_deriving)
 (tags
  ("add topics" "to describe" your project)))

; See the complete stanza docs at https://dune.readthedocs.io/en/stable/reference/dune-project/index.html
