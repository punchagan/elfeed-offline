(lang dune 3.21)

(using directory-targets 0.1)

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

; See the complete stanza docs at https://dune.readthedocs.io/en/stable/reference/dune-project/index.html
