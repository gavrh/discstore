(lang dune 3.24)
(name discstore)
(generate_opam_files true)

(package
 (name discstore)
 (synopsis "Engine library and storage primitives for discstore")
 (description
  "Core storage engine for discstore: chunking, compression, encryption, catalog, and offline blob storage.")
 (depends
  ocaml
  dune
  sqlite3
  zstd
  digestif
  cryptokit
  yojson)
 (license MIT)
 (authors "Gavin Holmes")
 (maintainers "Gavin Holmes <gavinholmie@gmail.com>")
 (homepage "https://github.com/gavrh/discstore")
 (bug_reports "https://github.com/gavrh/discstore/issues"))

(package
 (name discstore-discord)
 (synopsis "Discord backend for discstore")
 (description
  "Discord REST backend for discstore, backed by discordml.")
 (depends
  ocaml
  dune
  discstore
  discord
  eio
  eio_main
  cohttp-eio
  http
  uri
  tls
  tls-eio
  ca-certs
  domain-name
  yojson)
 (license MIT)
 (authors "Gavin Holmes")
 (maintainers "Gavin Holmes <gavinholmie@gmail.com>")
 (homepage "https://github.com/gavrh/discstore")
 (bug_reports "https://github.com/gavrh/discstore/issues"))

(package
 (name discstore-web)
 (synopsis "HTTP API and web UI for discstore")
 (description
  "HTTP API, sessions, web UI, and command-line entry points for discstore.")
 (depends
  ocaml
  dune
  discstore
  discstore-discord
  cohttp-eio
  http
  eio
  eio_main
  cstruct
  yojson
  cryptokit)
 (license MIT)
 (authors "Gavin Holmes")
 (maintainers "Gavin Holmes <gavinholmie@gmail.com>")
 (homepage "https://github.com/gavrh/discstore")
 (bug_reports "https://github.com/gavrh/discstore/issues"))
