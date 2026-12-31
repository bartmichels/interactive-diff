# interactive-diff

A single self-contained HTML page that compares two documents and renders a redline with
moved-block detection. Opens from the filesystem, runs entirely in the browser, and needs
no network access.

Accepts OpenDocument text (`.odt`, `.ott`) and plain text (`.txt`, `.md`). OpenDocument
input is flattened to text with headings, list numbering, tables and index placeholders
preserved.

The diff engine is [wikEdDiff](https://en.wikipedia.org/wiki/User:Cacycle/diff) 1.2.4 by
Cacycle, vendored as `src/wikeddiff.js`.
