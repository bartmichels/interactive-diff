# interactive-diff

A single self-contained offline HTML tool that compares two documents (.odt or plain text)
and renders a redline with moved-block detection, powered by an inlined copy of
[wikEdDiff](https://en.wikipedia.org/wiki/User:Cacycle/diff) 1.2.4.

## Use

Open `compare-documents.html` in a browser. Pick the old document on the left and the new one
on the right. Everything runs locally; no network access is required or performed.

## Build

```
./build.py
```

`compare-documents.html` is generated from `src/head.html`, `src/body.html`, `src/wikeddiff.js`
and `src/app.js`. Edit the sources, never the generated page.
