#!/bin/bash
# Build a Microsoft Store (MSIX) package for Learning A Book.
#
# Usage (from anywhere):
#   ./tools/build-msix.sh
#
# Identity values are read from packaging/store-identity.env (copy from
# packaging/store-identity.env.example and fill in the values shown in
# Partner Center > Product management > App identity), or from the
# STORE_IDENTITY_NAME / STORE_PUBLISHER / STORE_PUBLISHER_DISPLAY_NAME /
# STORE_VERSION environment variables.
#
# Output:
#   _build/msix/LearningABook_<version>_x64.msix
#   _build/msix/stage/   (staged package contents, useful for inspection)
#
# The package does not need to be signed for Store submission: Microsoft
# re-signs Store MSIX packages after certification. Optional local signing:
#   STORE_PFX=/path/to/cert.pfx STORE_PFX_PASSWORD=... ./tools/build-msix.sh
# or
#   STORE_CERT_THUMBPRINT=<thumbprint> ./tools/build-msix.sh

set -e
cd "$(dirname "$0")/.."
ROOT="$PWD"

if [ -f packaging/store-identity.env ]; then
    # shellcheck disable=SC1091
    . packaging/store-identity.env
fi

IDENTITY_NAME="${STORE_IDENTITY_NAME:-LearningABook.Dev}"
PUBLISHER="${STORE_PUBLISHER:-CN=LearningABookDev}"
PUBLISHER_DISPLAY_NAME="${STORE_PUBLISHER_DISPLAY_NAME:-Learning A Book}"
VERSION="${STORE_VERSION:-1.0.0.0}"

if ! echo "$VERSION" | grep -Eq '^[0-9]+\.[0-9]+\.[0-9]+\.[0-9]+$'; then
    echo "ERROR: STORE_VERSION must have 4 numeric segments, e.g. 1.0.0.0 (got '$VERSION')" >&2
    exit 1
fi

case "$IDENTITY_NAME" in
    *.Dev|*Dev.*)
        echo "NOTE: using development identity '$IDENTITY_NAME' / '$PUBLISHER'."
        echo "      For a real Store submission copy packaging/store-identity.env.example"
        echo "      to packaging/store-identity.env and fill in the Partner Center App identity."
        ;;
esac

if [ "${SKIP_BUILD:-0}" != "1" ]; then
    ./tools/build-windows.sh
fi

BUILD="${BUILD_DIR:-$ROOT/_build/default/main}"
OUT="$ROOT/_build/msix"
STAGE="$OUT/stage"
MSIX="$OUT/LearningABook_${VERSION}_x64.msix"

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

# 字体：只打包实际使用的 LXGW（NotoSansSC 在 SDL_ttf 下显示异常且默认未用，省 ~3.3 MB）
for f in assets/fonts/*; do
    base="$(basename "$f")"
    case "$base" in
        NotoSansSC-Regular.ttf|.gitkeep) ;;
        *) cp "$f" "$STAGE/assets/fonts/" ;;
    esac
done

# 图标：只打包 AppxManifest 引用的磁贴/启动画面；商店展示图不放进应用包
for f in packaging/Assets/*.png; do
    base="$(basename "$f")"
    case "$base" in
        StoreListingLogo.png|SuperHeroArt_*) ;;
        *) cp "$f" "$STAGE/assets/" ;;
    esac
done
find "$STAGE" -name .gitkeep -delete

echo "=== Writing AppxManifest.xml ==="
python - "$ROOT/packaging/AppxManifest.xml.template" "$STAGE/AppxManifest.xml" \
    "$IDENTITY_NAME" "$PUBLISHER" "$PUBLISHER_DISPLAY_NAME" "$VERSION" <<'PY'
import sys
from xml.sax.saxutils import escape

tpl, dst, name, pub, disp, ver = sys.argv[1:7]
text = open(tpl, encoding="utf-8").read()
for key, val in [
    ("@IDENTITY_NAME@", name),
    ("@PUBLISHER@", pub),
    ("@PUBLISHER_DISPLAY_NAME@", disp),
    ("@VERSION@", ver),
]:
    text = text.replace(key, escape(val, {'"': "&quot;"}))
open(dst, "w", encoding="utf-8", newline="\n").write(text)
PY

find_sdk_tool() {
    local name="$1"
    local sdk="/c/Program Files (x86)/Windows Kits/10/bin"
    local dir
    while IFS= read -r dir; do
        [ -n "$dir" ] || continue
        if [ -x "$dir/$name" ]; then
            echo "$dir/$name"
            return 0
        fi
    done < <(ls -d "$sdk"/10.*/x64 2>/dev/null | sort -V -r)
    command -v "$name" 2>/dev/null
}

MAKEAPPX="$(find_sdk_tool makeappx.exe || true)"
if [ -z "$MAKEAPPX" ]; then
    echo "ERROR: makeappx.exe not found. Install the Windows SDK (makeappx is in Windows Kits/10/bin/<ver>/x64)." >&2
    exit 1
fi

echo "=== Packing MSIX ==="
rm -f "$MSIX"
# MSYS/Git Bash would rewrite the /d and /p switches into drive paths.
MSYS2_ARG_CONV_EXCL='*' MSYS_NO_PATHCONV=1 \
    "$MAKEAPPX" pack /d "$(cygpath -w "$STAGE")" /p "$(cygpath -w "$MSIX")" /o

if [ -n "${STORE_PFX:-}" ] || [ -n "${STORE_CERT_THUMBPRINT:-}" ]; then
    SIGNTOOL="$(find_sdk_tool signtool.exe || true)"
    if [ -z "$SIGNTOOL" ]; then
        echo "ERROR: signtool.exe not found" >&2
        exit 1
    fi
    echo "=== Signing MSIX ==="
    if [ -n "${STORE_PFX:-}" ]; then
        if [ -n "${STORE_PFX_PASSWORD:-}" ]; then
            "$SIGNTOOL" sign /fd SHA256 /f "$(cygpath -w "$STORE_PFX")" \
                /p "$STORE_PFX_PASSWORD" "$(cygpath -w "$MSIX")"
        else
            "$SIGNTOOL" sign /fd SHA256 /f "$(cygpath -w "$STORE_PFX")" \
                "$(cygpath -w "$MSIX")"
        fi
    else
        "$SIGNTOOL" sign /fd SHA256 /sha1 "$STORE_CERT_THUMBPRINT" \
            "$(cygpath -w "$MSIX")"
    fi
fi

echo "OK: $MSIX"
echo "Identity: $IDENTITY_NAME | $PUBLISHER | $PUBLISHER_DISPLAY_NAME | $VERSION"
ls -lh "$MSIX"
