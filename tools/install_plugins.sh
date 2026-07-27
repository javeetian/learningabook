#!/bin/bash
# 将动态插件 .cmo 安装到数据目录，供 dynamic 模式加载
set -e
DATA_DIR="${EBOOK_READER_DATA:-$HOME/.local/share/learningabook}"
PLUGIN_DIR="$DATA_DIR/plugins"
mkdir -p "$PLUGIN_DIR"
cd "$(dirname "$0")/.."
dune build
rm -f "$PLUGIN_DIR/reader_dyn.cmo" "$PLUGIN_DIR/notes_dyn.cmo"
cp -v _build/default/loader/.plugins_dist.objs/byte/reader_dyn.cmo "$PLUGIN_DIR/"
cp -v _build/default/loader/.plugins_dist.objs/byte/notes_dyn.cmo "$PLUGIN_DIR/"
echo "Plugins installed to $PLUGIN_DIR"
echo ""
echo "Run dynamic mode:  ./_build/default/main/main.bc"
echo "Run static mode:   ./_build/default/main/main.exe"
