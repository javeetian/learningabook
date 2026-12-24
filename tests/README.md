# Regression tests

- Core tests (OCaml, no GUI interaction):

  ```bash
  ./tools/run-tests.sh
  ```

  Covers SQLite CRUD (bookmarks, highlights, notes, region annotations, drawings,
  translation history), Markdown note import parsing, translation language
  mapping/config validation, lazy PDF text layer loading, and PDF note export
  rendering.

- Optional Windows UI smoke tests (requires Python with `pywin32` and `Pillow`;
  run after `./tools/build-windows.sh`):

  ```bash
  python tests/ui_regression.py
  ```

  Covers text selection + translation (local mock OpenAI-compatible server) +
  bookmark shortcut on a TXT fixture, and PDF region annotation + freehand /
  arrow / rectangle / stamp drawing.
