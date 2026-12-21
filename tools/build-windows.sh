#!/bin/bash
# Build learningabook on Windows (Git Bash) and copy the runtime DLLs
# into the build directory.
#
# Verified on Windows 10 Pro with OCaml 4.14.2, dune 3.19.1,
# opam switch `default` and Cygwin64 at C:\cygwin64.
#
# Usage (from anywhere):
#   ./tools/build-windows.sh
#   ./_build/default/main/main.exe

set -e
cd "$(dirname "$0")/.."

# opam's bin must come first, then Cygwin; otherwise dune picks up
# Git/MSYS2 gcc or Cygwin's ocamlc and linking fails.
# Prefer the Windows user profile: $HOME may be redirected elsewhere
# while opam lives under C:\Users\<user>\AppData.
if [ -z "${WINHOME:-}" ]; then
    if [ -n "${USERPROFILE:-}" ]; then
        WINHOME="$(cygpath -u "$USERPROFILE")"
    else
        WINHOME="$HOME"
    fi
fi
export PATH="$WINHOME/AppData/Local/opam/default/bin:/c/cygwin64/bin:$PATH"
# Link as a Windows GUI subsystem executable so launching from Explorer,
# MSI or MSIX does not open an extra console window.
export FLEXLINKFLAGS="${FLEXLINKFLAGS:+$FLEXLINKFLAGS }-subsystem windows"

echo "=== Building... ==="
# Remove the previous exe so dune relinks even though FLEXLINKFLAGS is not
# tracked in dune's action digest.
rm -f "$PWD/_build/default/main/main.exe"
dune build

BUILD="$PWD/_build/default/main"
MINGW="$WINHOME/AppData/Local/opam/.cygwin/root/usr/x86_64-w64-mingw32/sys-root/mingw/bin"
CACHE="$WINHOME/.cache/learningabook"

echo "=== Copying DLLs... ==="

for dll in SDL2.dll libsqlite3-0.dll zlib1.dll \
           libpng16-16.dll libfreetype-6.dll libjpeg-8.dll; do
    cp "$MINGW/$dll" "$BUILD/"
done

if [ ! -f "$CACHE/pdfium.dll" ]; then
    bash "$PWD/tools/fetch-pdfium.sh"
fi
if [ ! -f "$CACHE/7z.exe" ] || [ ! -f "$CACHE/7z.dll" ]; then
    for d in "/c/Program Files/7-Zip" "/c/Program Files (x86)/7-Zip"; do
        if [ -f "$d/7z.exe" ] && [ -f "$d/7z.dll" ]; then
            cp "$d/7z.exe" "$d/7z.dll" "$CACHE/"
            break
        fi
    done
fi
if [ ! -f "$CACHE/7z.exe" ] || [ ! -f "$CACHE/7z.dll" ]; then
    echo "ERROR: 7z.exe / 7z.dll not found for CBR support (install 7-Zip or copy them to $CACHE)" >&2
    exit 1
fi

for dll in SDL2_image.dll SDL2_ttf.dll libavif-16.dll libtiff-5.dll libwebp-7.dll libwebpdemux-2.dll pdfium.dll 7z.dll; do
    if [ ! -f "$CACHE/$dll" ]; then
        echo "ERROR: missing cached DLL: $CACHE/$dll" >&2
        exit 1
    fi
    cp "$CACHE/$dll" "$BUILD/"
done
cp "$CACHE/7z.exe" "$BUILD/"

echo "OK: $BUILD/main.exe (DLLs: $(ls "$BUILD"/*.dll | wc -l))"
