(lang dune 3.21)

(name elfeed-offline)

(source
 (github punchagan/elfeed-offline))

(authors "Puneeth Chaganti <punchagan@muse-amuse.in>")

(maintainers "Puneeth Chaganti <punchagan@muse-amuse.in>")

(license AGPLv3)

(documentation https://github.com/punchagan/elfeed-offline)

(package
 (name elfeed-offline)
 (version 0.1.1)
 (synopsis "Offline-first Elfeed (proxy) server with PWA")
 (description
  "Dream-based proxy + offline PWA, caches entries and syncs tags.")
 (depends
  ocaml
  dream
  cohttp
  cohttp-lwt-unix
  lwt
  brr
  (alcotest :with-test)
  ptime
  astring
  lwd
  brr-lwd
  ;; to generate web content as OCaml module
  crunch
  ;; to generate sample data
  syndic)
 (tags
  ("elfeed" "rss" "feeds" "PWA" "offline" "proxy" "dream")))

; See the complete stanza docs at https://dune.readthedocs.io/en/stable/reference/dune-project/index.html
