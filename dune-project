(lang dune 3.17)

(name httpcli)

(generate_opam_files true)

(source
 (github deepmarker/ocaml-httpcli))

(authors "Vincent Bernardoff <vbmithr@gmail.com>")

(maintainers "Vincent Bernardoff <vbmithr@gmail.com>")

(license ISC)

(documentation https://github.com/deepmarker/ocaml-httpcli)

(package
 (name httpcli)
 (synopsis "A small HTTP/1.1 client layer over httpun and Async")
 (description
  "Runs httpun's client state machine on an Async reader and writer: a one-call request with a fixed body, transparent gzip decoding of the response, and the plumbing (flush loop, read loop, body collection) to drive a request on a socket you own.")
 (depends
  (ocaml
   (>= 4.14))
  dune
  core
  async
  uri
  logs-async
  async-uri
  httpun
  digestif
  conf-zlib
  ppx_jane
  (httpun-async :with-test)
  (gluten :with-test)
  (core_unix :with-test)))
