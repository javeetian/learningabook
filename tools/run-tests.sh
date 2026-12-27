#!/bin/bash
# Build and run automated regression tests.
# Requires the Windows build environment already used by build-windows.sh
# (opam switch + Cygwin64) and the runtime DLLs copied to _build/default/main.
set -e
cd "$(dirname "$0")/.."

if [ -z "${WINHOME:-}" ]; then
    if [ -n "${USERPROFILE:-}" ]; then
        WINHOME="$(cygpath -u "$USERPROFILE")"
    else
        WINHOME="$HOME"
    fi
fi

# Ensure runtime DLLs (SDL2, sqlite3, pdfium.dll, ...) are present next to the
# built executable. Run build-windows.sh before modifying PATH so that its own
# cygpath lookup uses Git Bash's cygpath (not Cygwin's).
./tools/build-windows.sh
export PATH="$WINHOME/AppData/Local/opam/default/bin:/c/cygwin64/bin:$PATH"
export FLEXLINKFLAGS="${FLEXLINKFLAGS:+$FLEXLINKFLAGS }-subsystem windows"
export PATH="$PWD/_build/default/main:$PATH"
# Build the test executable, then copy it next to the runtime DLLs so that
# sdl_preload (which looks beside the executable) finds the matching
# SDL2_image / SDL2_ttf DLLs.
dune build tests/test_core.exe tests/native_plugin_test/native_plugin_test.cmxs
cp -f _build/default/tests/test_core.exe _build/default/main/test_core.exe
_build/default/main/test_core.exe "$@"
