# interactive-diff

A single self-contained HTML page that compares two documents and renders a redline with
moved-block detection. Opens from the filesystem, runs entirely in the browser, and needs
no network access.

Accepts OpenDocument text (`.odt`, `.ott`) and plain text (`.txt`, `.md`). OpenDocument
input is flattened to text with headings, list numbering, tables and index placeholders
preserved.

## Views

* Unified: one redline with insertions, deletions and moved blocks inline.
* Side by side: the original document on the left at its own ordering, the new document on
  the right, with matching move numbers on both sides.

Side by side keeps both panes scrolled together, anchored on the shared line nearest the
pointer, so the text under the cursor stays level on both sides. Moved blocks are left out
of that anchoring. The link badge between the panes shows whether sync is on and toggles
it; so does clicking anywhere in either pane, and turning sync on aligns the panes on the
clicked line. Clicking a moved block jumps to its counterpart and turns sync off. Settings
and the approximate reading position are kept in the URL fragment; the selected documents
are kept in browser storage, so a refresh restores the comparison.

The diff engine is [wikEdDiff](https://en.wikipedia.org/wiki/User:Cacycle/diff) 1.2.4 by
Cacycle, vendored as `src/wikeddiff.js`.

## Build

```
./build.py
```

`compare-documents.html` is generated from the files in `src/`. Edit the sources, then
rebuild; never edit the generated page.
