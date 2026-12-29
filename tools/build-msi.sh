#!/bin/bash
# Build a local Windows Installer (.msi) package for Learning A Book.
#
# Usage (from anywhere):
#   ./tools/build-msi.sh
#
# Environment:
#   SKIP_BUILD=1          skip tools/build-windows.sh and package existing build
#   BUILD_DIR=<dir>       directory containing main.exe and runtime DLLs
#                         (default: _build/default/main)
#   STORE_VERSION=1.2.3.4 override version from packaging/store-identity.env
#   STORE_PUBLISHER_DISPLAY_NAME=... override manufacturer shown in MSI
#   MSI_PYTHON=python     Python 3.12 (or older) executable with msilib
#
# Output:
#   _build/msi/LearningABook_<version>_x64.msi

set -e
cd "$(dirname "$0")/.."
ROOT="$PWD"

ENV_VERSION="${STORE_VERSION:-}"
ENV_MANUFACTURER="${STORE_PUBLISHER_DISPLAY_NAME:-}"
if [ -f packaging/store-identity.env ]; then
    # shellcheck disable=SC1091
    . packaging/store-identity.env
fi

VERSION="${ENV_VERSION:-${STORE_VERSION:-1.0.0.0}}"
MANUFACTURER="${ENV_MANUFACTURER:-${STORE_PUBLISHER_DISPLAY_NAME:-iLifeiTech}}"

if ! echo "$VERSION" | grep -Eq '^[0-9]+\.[0-9]+\.[0-9]+\.[0-9]+$'; then
    echo "ERROR: STORE_VERSION must have 4 numeric segments, e.g. 1.0.3.0 (got '$VERSION')" >&2
    exit 1
fi

if [ "${SKIP_BUILD:-0}" != "1" ]; then
    ./tools/build-windows.sh
fi

BUILD="${BUILD_DIR:-$ROOT/_build/default/main}"
OUT="$ROOT/_build/msi"
STAGE="$OUT/stage"
MSI="$OUT/LearningABook_${VERSION}_x64.msi"

if [ ! -f "$BUILD/main.exe" ]; then
    echo "ERROR: $BUILD/main.exe not found (run ./tools/build-windows.sh first)" >&2
    exit 1
fi

for dll in libffi-8.dll libbrotlicommon.dll libbrotlidec.dll libbz2-1.dll \
           libgcc_s_seh-1.dll libglib-2.0-0.dll libgraphite2.dll \
           libharfbuzz-0.dll libiconv-2.dll libintl-8.dll \
           libpcre2-8-0.dll libstdc++-6.dll libwinpthread-1.dll; do
    if [ ! -f "$BUILD/$dll" ]; then
        echo "ERROR: missing runtime dependency: $BUILD/$dll (run tools/build-windows.sh or copy the MinGW dependency DLLs)" >&2
        exit 1
    fi
done

find_python_with_msilib() {
    if [ -n "${MSI_PYTHON:-}" ]; then
        if "$MSI_PYTHON" -c 'import warnings; warnings.simplefilter("ignore"); import msilib' >/dev/null 2>&1; then
            echo "$MSI_PYTHON"
            return 0
        fi
        return 1
    fi
    for py in python python3; do
        if command -v "$py" >/dev/null 2>&1 && \
           "$py" -c 'import warnings; warnings.simplefilter("ignore"); import msilib' >/dev/null 2>&1; then
            echo "$py"
            return 0
        fi
    done
    if command -v py >/dev/null 2>&1; then
        for ver in -3.12 -3.11 -3.10; do
            if py "$ver" -c 'import warnings; warnings.simplefilter("ignore"); import msilib' >/dev/null 2>&1; then
                echo "py $ver"
                return 0
            fi
        done
    fi
    return 1
}

PYTHON_BIN="$(find_python_with_msilib || true)"
if [ -z "$PYTHON_BIN" ]; then
    echo "ERROR: Python 3.12 or older with msilib is required to author the MSI." >&2
    echo "       Python 3.13+ removed msilib; set MSI_PYTHON to a Python 3.12 executable." >&2
    exit 1
fi

echo "=== Staging package contents ==="
rm -rf "$STAGE"
mkdir -p "$STAGE/assets/fonts" "$STAGE/assets/i18n" "$STAGE/assets/icons" "$STAGE/assets/ca"

cp "$BUILD/main.exe" "$STAGE/"
cp "$BUILD"/*.dll "$STAGE/"
if [ ! -f "$BUILD/7z.exe" ]; then
    echo "ERROR: $BUILD/7z.exe not found (needed for CBR support; run tools/build-windows.sh or copy 7z.exe into BUILD_DIR)" >&2
    exit 1
fi
cp "$BUILD/7z.exe" "$STAGE/"
if [ -f "$BUILD/libopus-0.dll" ]; then
    cp "$BUILD/libopus-0.dll" "$STAGE/"
fi
cp assets/i18n/*.json "$STAGE/assets/i18n/"
cp assets/ca/cacert.pem "$STAGE/assets/ca/"
cp assets/relay_presets.json "$STAGE/assets/"
cp assets/icons/app.png assets/icons/app.ico assets/icons/app-titlebar.png "$STAGE/assets/icons/"
cp -r assets/bogue "$STAGE/assets/bogue"
cp licenses/PDFIUM_LICENSE.txt "$STAGE/PDFIUM_LICENSE.txt"
cp licenses/7ZIP_LICENSE.txt "$STAGE/7ZIP_LICENSE.txt"
cp licenses/OPUS_LICENSE.txt "$STAGE/OPUS_LICENSE.txt"
if [ -f LICENSE ]; then
    cp LICENSE "$STAGE/"
fi

for f in assets/fonts/*; do
    base="$(basename "$f")"
    case "$base" in
        NotoSansSC-Regular.ttf|.gitkeep) ;;
        *) cp "$f" "$STAGE/assets/fonts/" ;;
    esac
done
find "$STAGE" -name .gitkeep -delete

echo "=== Building MSI ==="
# shellcheck disable=SC2086
$PYTHON_BIN "$ROOT/tools/make_msi.py" "$STAGE" "$MSI" "$VERSION" "$MANUFACTURER"

echo "OK: $MSI"
echo "Version: $VERSION | Manufacturer: $MANUFACTURER"
ls -lh "$MSI"
