#!/bin/bash
# Fetch the pinned PDFium x64 binary (pdfium.dll) into the local DLL cache.
#
# Usage: bash ./tools/fetch-pdfium.sh
#
# The binary comes from https://github.com/bblanchon/pdfium-binaries
# (BSD-3-Clause PDFium; see licenses/PDFIUM_LICENSE.txt).

set -e
cd "$(dirname "$0")/.."

if [ -z "${WINHOME:-}" ]; then
    if [ -n "${USERPROFILE:-}" ]; then
        WINHOME="$(cygpath -u "$USERPROFILE")"
    else
        WINHOME="$HOME"
    fi
fi

CACHE="${PDFIUM_CACHE:-$WINHOME/.cache/learningabook}"
TARGET="$CACHE/pdfium.dll"
PDFIUM_TAG="${PDFIUM_TAG:-chromium/8218}"
PDFIUM_FILE="${PDFIUM_FILE:-pdfium-win-x64.tgz}"
URL="https://github.com/bblanchon/pdfium-binaries/releases/download/${PDFIUM_TAG}/${PDFIUM_FILE}"
EXPECTED_SHA256="11d98455fb929224ae006ee7ff4166acd8e251a76bd258938e8baf8a4458d710"

mkdir -p "$CACHE"
if [ -f "$TARGET" ]; then
    echo "PDFium already cached: $TARGET"
    exit 0
fi

TMPDIR="$(mktemp -d)"
trap 'rm -rf "$TMPDIR"' EXIT
echo "Downloading PDFium ${PDFIUM_TAG} ..."
curl -L --fail --retry 2 --max-time 120 -o "$TMPDIR/$PDFIUM_FILE" "$URL"
tar -xzf "$TMPDIR/$PDFIUM_FILE" -C "$TMPDIR"
cp "$TMPDIR/bin/pdfium.dll" "$TARGET"
if command -v sha256sum >/dev/null 2>&1; then
    GOT="$(sha256sum "$TARGET" | awk '{print $1}')"
    if [ "$GOT" != "$EXPECTED_SHA256" ]; then
        rm -f "$TARGET"
        echo "ERROR: pdfium.dll SHA256 mismatch (got $GOT, expected $EXPECTED_SHA256)" >&2
        exit 1
    fi
fi
echo "OK: $TARGET"
