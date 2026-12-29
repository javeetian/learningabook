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

# Opus is optional at runtime (falls back to G.711 mu-law). Fetch if missing and
# copy when available so MSI/MSIX packaging can include libopus-0.dll.
if [ ! -f "$CACHE/libopus-0.dll" ]; then
    bash "$PWD/tools/fetch-opus.sh" || \
        echo "WARNING: libopus-0.dll unavailable; building with G.711 mu-law fallback only" >&2
fi
if [ -f "$CACHE/libopus-0.dll" ]; then
    cp "$CACHE/libopus-0.dll" "$BUILD/"
fi

# Extra MinGW runtime dependencies imported by main.exe (libffi) and by the
# bundled libjpeg/libfreetype/SDL DLLs (gcc_s, brotli, bz2, harfbuzz, glib...).
# They exist on the build machine but are NOT present in a clean Store sandbox,
# so they must be copied next to main.exe and packaged.
EXTRA_DLLS="libffi-8.dll libbrotlicommon.dll libbrotlidec.dll libbz2-1.dll \
libgcc_s_seh-1.dll libglib-2.0-0.dll libgraphite2.dll libharfbuzz-0.dll \
libiconv-2.dll libintl-8.dll libpcre2-8-0.dll libstdc++-6.dll libwinpthread-1.dll"
EXTRA_DIRS=(
    "$CACHE"
    "/c/msys64/mingw64/bin"
    "$MINGW"
    "/c/Program Files/Git/mingw64/bin"
    "/c/Program Files/Meld"
)
for dll in $EXTRA_DLLS; do
    found=""
    for dir in "${EXTRA_DIRS[@]}"; do
        if [ -f "$dir/$dll" ]; then
            found="$dir/$dll"
            break
        fi
    done
    if [ -z "$found" ]; then
        echo "ERROR: missing runtime dependency $dll (copy it to $CACHE or install MSYS2 MinGW64)" >&2
        exit 1
    fi
    cp "$found" "$BUILD/"
done

echo "OK: $BUILD/main.exe (DLLs: $(ls "$BUILD"/*.dll | wc -l))"
