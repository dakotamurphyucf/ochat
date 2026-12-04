(lang dune 3.21)

(name ochat)

(generate_opam_files true)

(using menhir 3.0)

(pin
 (url "git+https://github.com/anmonteiro/piaf.git")
 (package
  (name piaf)))


(pin
  (url "git+https://github.com/dakotamurphyucf/ocaml-textmate-language.git")
  (package
  (name textmate-language)))




(package
 (name ochat)
 (synopsis "A short synopsis")
 (description "A longer description")
 (depends
  (ocaml
   (>= 5.1.0))
  (eio (= 1.3+ochat.1))
  dune
  omd
  lambdasoup
  markup
  core
  core_unix
  jane-street-headers
  parsexp
  ppx_jane
  ppxlib
  pcre
  re
  digestif
  optint
  textmate-language
  (mtime (>= 2.1.0))
  owl
  eio_main
  cohttp-eio
  ca-certs
  ezgzip
  lwt_eio
  base64
  jsonaf
  angstrom
  uutf
  uuseg
  uri
  tls-eio
  notty
  mirage-crypto-rng
  mirage-crypto-rng-eio
  ppx_jsonaf_conv
  ppx_expect
  cohttp
  irmin
  irmin-git
  irmin-watcher
  expect_test_helpers_core
  re2
  path_glob
  bimage
  bimage-unix
  (nottui (< 0.5))
  ppx_blob
  (menhir (>= 20180523))
  menhirLib
  (menhirSdk :build)
  piaf)
 (tags
  (topics "to describe" your project)))

; See the complete stanza docs at https://dune.readthedocs.io/en/stable/dune-files.html#dune-project
