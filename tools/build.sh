#!/bin/bash
# Build script for learningabook
# Fixes cygpath conflict between Git Bash and opam's Cygwin, then builds and copies DLLs.
# Run from project root.

set -e

PROJECT_DIR="$(cd "$(dirname "$0")/.." && pwd)"
cd "$PROJECT_DIR"

# ---- 1. Fix cygpath: use opam's Cygwin, not Git's ----
OPAM_CYG_BIN="$(cygpath -w "$HOME/AppData/Local/opam/.cygwin/root/usr/bin" 2>/dev/null || echo "$HOME/AppData/Local/opam/.cygwin/root/usr/bin")"
export PATH="$OPAM_CYG_BIN:$PATH"

echo "=== Building... ==="
export FLEXLINKFLAGS="${FLEXLINKFLAGS:+$FLEXLINKFLAGS }-subsystem windows"
rm -f "$PROJECT_DIR/_build/default/main/main.exe"
dune build

# ---- 2. Download official SDL2_image & SDL2_ttf (fewer dependencies than MinGW builds) ----
DLL_CACHE="$HOME/.cache/learningabook"
mkdir -p "$DLL_CACHE"

SDL_IMAGE_VER="2.8.12"
SDL_TTF_VER="2.24.0"

if [ ! -f "$DLL_CACHE/SDL2_image.dll" ]; then
    echo "=== Downloading official SDL2_image $SDL_IMAGE_VER... ==="
    curl -sLo "$DLL_CACHE/sdl2_image.zip" \
        "https://github.com/libsdl-org/SDL_image/releases/download/release-$SDL_IMAGE_VER/SDL2_image-$SDL_IMAGE_VER-win32-x64.zip"
    unzip -o "$DLL_CACHE/sdl2_image.zip" -d "$DLL_CACHE/sdl2_image" > /dev/null
    cp "$DLL_CACHE/sdl2_image/SDL2_image.dll" "$DLL_CACHE/"
    cp "$DLL_CACHE/sdl2_image/optional/"*.dll "$DLL_CACHE/" 2>/dev/null || true
fi

if [ ! -f "$DLL_CACHE/SDL2_ttf.dll" ]; then
    echo "=== Downloading official SDL2_ttf $SDL_TTF_VER... ==="
    curl -sLo "$DLL_CACHE/sdl2_ttf.zip" \
        "https://github.com/libsdl-org/SDL_ttf/releases/download/release-$SDL_TTF_VER/SDL2_ttf-$SDL_TTF_VER-win32-x64.zip"
    unzip -o "$DLL_CACHE/sdl2_ttf.zip" -d "$DLL_CACHE/sdl2_ttf" > /dev/null
    cp "$DLL_CACHE/sdl2_ttf/SDL2_ttf.dll" "$DLL_CACHE/"
fi

# ---- 3. Copy runtime DLLs ----
BUILD_DIR="_build/default/main"
MINGW_BIN="$HOME/AppData/Local/opam/.cygwin/root/usr/x86_64-w64-mingw32/sys-root/mingw/bin"

echo "=== Copying DLLs... ==="

# MinGW DLLs (SDL2, SQLite3, image format libs)
for dll in SDL2.dll libsqlite3-0.dll zlib1.dll libpng16-16.dll libfreetype-6.dll libjpeg-8.dll; do
    src="$MINGW_BIN/$dll"
    dst="$BUILD_DIR/$dll"
    if [ -f "$src" ]; then
        cp "$src" "$dst"
        echo "  OK  $dll"
    else
        echo "  MISS  $src"
    fi
done

# Official SDL2_image (fewer dependencies) + its optional format DLLs
for dll in SDL2_image.dll libavif-16.dll libtiff-5.dll libwebp-7.dll libwebpdemux-2.dll; do
    src="$DLL_CACHE/$dll"
    dst="$BUILD_DIR/$dll"
    if [ -f "$src" ]; then
        cp "$src" "$dst"
        echo "  OK  $dll (official)"
    fi
done

# Official SDL2_ttf
cp "$DLL_CACHE/SDL2_ttf.dll" "$BUILD_DIR/"
echo "  OK  SDL2_ttf.dll (official)"

echo ""
echo "=== Done. Run: $BUILD_DIR/main.exe ==="
