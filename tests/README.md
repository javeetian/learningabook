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

- Optional classroom two-window UI smoke test (requires Python with `pywin32`
  and `Pillow`; run after `./tools/build-windows.sh`):

  ```bash
  python tests/classroom_ui_smoke.py
  ```

  Starts a local relay on random ports and two app instances, then exercises
  creating/joining a classroom, voice request/grant/revoke/disable, chat,
  raise/lower hand, poll create/vote/end, quiz JSON import/answer/submit and
  saved results, relay heartbeat keep-alive, wrong room code and rejoin.
