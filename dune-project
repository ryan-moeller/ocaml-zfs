(lang dune 3.14)

(name zfs)

(generate_opam_files true)

(source
 (github ryan-moeller/ocaml-zfs))

(authors "Ryan Moeller")

(maintainers "Ryan Moeller")

(license BSD-2-Clause)

;(documentation https://url/to/documentation)

(package
 (name zfs)
 (synopsis "Bindings for OpenZFS ioctls")
 (description "Functions for managing ZFS")
 (depends ocaml dune base-unix (nvpair (= 0.1.0)) sysctl)
 (tags
  (topics OpenZFS ZFS)))

; See the complete stanza docs at https://dune.readthedocs.io/en/stable/dune-files.html#dune-project
