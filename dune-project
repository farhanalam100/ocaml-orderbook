(lang dune 3.25)

(name orderbook)

(generate_opam_files true)

(source
 (github farhanalam100/ocaml-orderbook))

(authors "Farhan Alam")

(maintainers "Farhan Alam")

(license "MIT OR Apache-2.0")

(package
 (name orderbook)
 (synopsis "Price-time priority limit order book and matching engine")
 (description
  "A single-instrument limit order book in OCaml with limit, market, IOC and FOK orders, tested against a reference matcher.")
 (depends
  ocaml
  mtime
  (qcheck-core :with-test))
 (tags
  (ocaml matching-engine order-book trading)))
