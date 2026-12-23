# The Word converter

These files turn a Word paper into a Quarto document in the browser, for the "Start from a Word Paper" box. They are published beside the app, at `converter/`, and are downloaded only when someone chooses a file. `www/word-import.js` is the part that runs on the page.

| File | What it is |
|:-----|:-----------|
| `pandoc.wasm` | pandoc 3.10 for the browser. Not in the repository: `Rscript dev/get-pandoc.R` fetches it. |
| `pandoc.js` | pandoc's own JavaScript interface to it, with two addresses changed: where `shim/` is, and where `pandoc.wasm` is |
| `shim/` | `@bjorn3/browser_wasi_shim` 0.3.0, which pandoc needs in a browser |
| `worker.js` | Runs pandoc without holding up the page |
| `readable-keys.lua` | Gives Zotero sources readable citation keys. A copy of the one in [apaquarto](https://github.com/wjschne/apaquarto). |
| `word-citations.lua` | Turns typed citations into working ones, with the sources in a .bib file, and reports the ones it is not sure of |
| `word-floats.lua` | Gives tables and pictures their titles, notes, and labels, and links the text to them |
| `word-import.lua` | Finds the title, abstract, and keywords, and counts what is left to do by hand |

## Licenses

- **pandoc** (`pandoc.wasm`) is Copyright (C) 2006-2024 John MacFarlane, and is free software under the GNU General Public License, version 2 or later. See `COPYING.md` and `COPYRIGHT`. It is the unchanged file from [pandoc's 3.10 release](https://github.com/jgm/pandoc/releases/tag/3.10), where its source code is as well.
- **`pandoc.js`** is Copyright (c) 2025 Tweag I/O Limited and John MacFarlane, under the MIT License.
- **browser_wasi_shim** by bjorn3 is under the MIT License or the Apache License 2.0. See `shim/LICENSE-MIT`, and [its source](https://github.com/bjorn3/browser_wasi_shim).
