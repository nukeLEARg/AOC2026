(lang dune 3.20)

(name AOC2026)

(generate_opam_files true)

(source
 (github nukeLEARg/AOC2026))

(authors "Nuke <nukelearyt@gmail.com>")

(license MIT)

(package
 (name AOC2026)
 (allow_empty)
 (description "AOC2026 solutions in ocaml")
 (depends ocaml dune core core_unix re ppx_jane))

; See the complete stanza docs at https://dune.readthedocs.io/en/stable/reference/dune-project/index.html
