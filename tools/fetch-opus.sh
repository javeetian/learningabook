#!/bin/bash
# Download and extract libopus-0.dll (Opus codec) into the Learning A Book cache.
# The app dynamically loads libopus-0.dll; if it is absent the app falls back to
# G.711 mu-law, and Opus tests are skipped.
set -e
cd "$(dirname "$0")/.."

if [ -z "${WINHOME:-}" ]; then
    if [ -n "${USERPROFILE:-}" ]; then
        WINHOME="$(cygpath -u "$USERPROFILE")"
    else
        WINHOME="$HOME"
    fi
fi
CACHE="$WINHOME/.cache/learningabook"
DLL="$CACHE/libopus-0.dll"
if [ -f "$DLL" ]; then
    echo "OK: $DLL"
    exit 0
fi

ZSTD="$(command -v zstd 2>/dev/null || true)"
if [ -z "$ZSTD" ]; then
    for p in /c/msys64/ucrt64/bin/zstd /c/msys64/usr/bin/zstd; do
        if [ -x "$p" ]; then ZSTD="$p"; break; fi
    done
fi
if [ -z "$ZSTD" ]; then
    echo "ERROR: zstd not found (install MSYS2 zstd or place libopus-0.dll at $DLL)" >&2
    exit 1
fi

mkdir -p "$CACHE"
TMP="$(mktemp -d)"
trap 'rm -rf "$TMP"' EXIT
URL="https://repo.msys2.org/mingw/mingw64/mingw-w64-x86_64-opus-1.6.1-2-any.pkg.tar.zst"
echo "Downloading Opus package from $URL ..."
curl -L --fail --max-time 180 -o "$TMP/opus.pkg.tar.zst" "$URL"
"$ZSTD" -dc "$TMP/opus.pkg.tar.zst" | tar -xf - -C "$TMP"
cp "$TMP/mingw64/bin/libopus-0.dll" "$DLL"
echo "OK: $DLL"
