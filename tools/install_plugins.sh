#!/bin/bash
# 将动态插件 .cmo 安装到数据目录，供 dynamic 模式加载
# 同时安装 i18n 翻译文件
set -e
DATA_DIR="${EBOOK_READER_DATA:-$HOME/.local/share/learningabook}"
PLUGIN_DIR="$DATA_DIR/plugins"
I18N_DIR="$DATA_DIR/i18n"
mkdir -p "$PLUGIN_DIR"
mkdir -p "$I18N_DIR"
cd "$(dirname "$0")/.."
dune build
rm -f "$PLUGIN_DIR/reader_dyn.cmo" "$PLUGIN_DIR/notes_dyn.cmo"
cp -v _build/default/loader/.plugins_dist.objs/byte/reader_dyn.cmo "$PLUGIN_DIR/"
cp -v _build/default/loader/.plugins_dist.objs/byte/notes_dyn.cmo "$PLUGIN_DIR/"
cp -v assets/i18n/*.json "$I18N_DIR/"
echo "Plugins installed to $PLUGIN_DIR"
echo "i18n files installed to $I18N_DIR"
echo ""
echo "Run dynamic mode:  ./_build/default/main/main.bc"
echo "Run static mode:   ./_build/default/main/main.exe"
