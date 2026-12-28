(lang dune 3.25)

(name bliss-lang)

(generate_opam_files true)

(source
 (github username/reponame))

(authors "Author Name <author@example.com>")

(maintainers "Maintainer Name <maintainer@example.com>")

(license LICENSE)

(documentation https://url/to/documentation)

(package
 (name bliss-lang)
 (synopsis "A short synopsis")
 (description "A longer description")
 (depends
   ocaml
   (reason (>= 3.18.0))
   containers
   grace
   ppxlib)
 (tags
  ("add topics" "to describe" your project)))

; See the complete stanza docs at https://dune.readthedocs.io/en/stable/reference/dune-project/index.html
