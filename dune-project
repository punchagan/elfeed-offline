(lang dune 3.26)

(gitignore enable)

(name elfeed-offline)

(source
 (github punchagan/elfeed-offline))

(authors "Puneeth Chaganti <punchagan@muse-amuse.in>")

(maintainers "Puneeth Chaganti <punchagan@muse-amuse.in>")

(license AGPLv3)

(documentation https://github.com/punchagan/elfeed-offline)

(package
 (name elfeed-offline)
 (version 0.3.0)
 (synopsis "Offline-first Elfeed PWA")
 (description
  "JS of OCaml based offline PWA, caches entries and syncs tags.")
 (depends
  (ocaml
   (>= 5.5))
  cohttp
  cohttp-lwt-unix
  lwt
  brr
  (alcotest :with-test)
  ;; to parse HTML in the read-aloud tests
  (lambdasoup :with-test)
  (qcheck-core :with-test)
  (qcheck-alcotest :with-test)
  ptime
  lwd
  brr-lwd
  ;; to generate sample data
  yojson
  syndic
  ;; TLS support in conduit, to fetch feeds over HTTPS
  lwt_ssl)
 (tags
 ("elfeed" "rss" "feeds" "PWA" "offline" "emacs")))

;; Browser tests, in test/e2e

(package
 (name elfeed-offline-e2e)
 (synopsis "Browser tests for elfeed-offline")
 (allow_empty)
 (depends
  (ocaml
   (>= 5.5))
  elfeed-offline
  alcotest
  cohttp-eio
  eio_main
  playwright
  uri
  yojson))

;; The version in opam is from before a rewrite

(pin
 (url
  "git+https://github.com/dmytro-melno/ocaml-playwright.git#53ae1dcf4ea16e6f3980e8cab7baa9056612f662")
 (package
  (name playwright)))

; See the complete stanza docs at https://dune.readthedocs.io/en/stable/reference/dune-project/index.html
