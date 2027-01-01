# interactive-diff

A single self-contained HTML page that compares two documents and renders a redline with
moved-block detection. Opens from the filesystem, runs entirely in the browser, offline.

The diff engine is an OCaml reimplementation of
[wikEdDiff](https://en.wikipedia.org/wiki/User:Cacycle/diff) 1.2.4 by Cacycle, living in
`src/engine`. It reproduces the original's output exactly; `test/unit/diff_oracle.ml` checks every
case against the original JavaScript, which is kept at `test/oracle/wikeddiff.js` for that purpose
only and is never shipped in the page.

## Installation

Download `compare-documents.html` from https://github.com/bartmichels/interactive-diff/releases, and open it in a browser.

## Building

`compare-documents.html` is a build artifact and is not committed. To produce it:

```
opam switch create . 5.3.0          # once
opam install brr js_of_ocaml-compiler alcotest xmlm
python3 build.py
```

`build.py` compiles `src/main` to JavaScript with js_of_ocaml in the release profile and inlines the
bundle into `src/head.html` and `src/body.html`.

## Layout

| Path          | What it holds                                                          |
| ------------- | ---------------------------------------------------------------------- |
| `src/engine`  | The diff engine: lexers, the diff itself, block detection, HTML output  |
| `src/document`| Reading `.odt` packages and plain text into paragraph text              |
| `src/web`     | The page: DOM wiring, scroll sync, move navigation, URL state           |
| `src/main`    | The js_of_ocaml entry point                                             |
| `test/unit`   | Algorithm tests, including the differential tests against the original  |
| `test/oracle` | The original JavaScript and the generators that produce the fixtures    |

## Tests

```
dune runtest
```
