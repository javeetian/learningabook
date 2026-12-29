# Windows 构建与运行（本机实测）

**验证日期**：2026-11-04
**验证环境**：Windows 10 Pro 10.0.19045 · OCaml 4.14.2 · dune 3.19.1 · opam switch `default` · Git Bash + Cygwin64

> 本文只针对 **Windows 原生 exe**。不要用 WSL 编译，也不要让 MSYS2/Git 自带的 gcc 参与链接。
> macOS/Linux 步骤见 [work.md](work.md#零开发环境搭建)。
> 当前 `tools/build.sh` 里的部分路径是按另一台机器写的；本文命令和 `tools/build-windows.sh` 已在本机逐条验证通过。

## 1. 环境要求

- opam（Windows 版），switch `default`，OCaml 4.14.2
- dune 3.19.1
- Cygwin64（本机为 `C:\cygwin64`，按实际安装位置修改）
- Git Bash（用于执行本文命令）
- opam 依赖包：

```bash
opam install dune bogue tsdl tsdl-ttf tsdl-image sqlite3 camlzip markup yojson
```

`cohttp-lwt-unix` 是 `dune-project` 里为后续同步/网络功能声明的依赖，当前构建不需要。

检查版本：

```bash
# 把 <用户名> 换成你的 Windows 用户名
export WINHOME="/c/Users/<用户名>"
export OPAM_BIN="$WINHOME/AppData/Local/opam/default/bin"
export CYGWIN_BIN="/c/cygwin64/bin"

"$OPAM_BIN/ocamlc" --version   # 4.14.2
"$OPAM_BIN/dune" --version     # 3.19.1
test -d "$CYGWIN_BIN" && echo "Cygwin OK"
```

如果 opam 或 Cygwin 不在默认位置，改成实际路径。

## 2. 编译

在项目根目录打开 Git Bash：

```bash
cd /path/to/learningabook

export WINHOME="/c/Users/<用户名>"
export PATH="$WINHOME/AppData/Local/opam/default/bin:/c/cygwin64/bin:$PATH"
export FLEXLINKFLAGS="-subsystem windows"
rm -f _build/default/main/main.exe

dune build
```

`FLEXLINKFLAGS="-subsystem windows"` 让 `main.exe` 以 Windows GUI 子系统链接，从资源管理器、MSI 或 MSIX 启动时不会额外弹出黑色控制台窗口；由于 dune 不会因环境变量变化自动重新链接，已有构建目录需先删除旧的 `_build/default/main/main.exe`（`tools/build-windows.sh` 已自动处理）。GUI 子系统从资源管理器启动时没有标准句柄，`win_dark_title.c` 会在启动早期把缺失的 stdin/stdout/stderr 绑定到 NUL（终端/重定向的句柄保持不变），避免 OCaml 输出失败导致启动直接退出。

**PATH 顺序是关键**：opam 的 bin 必须在最前面，Cygwin 第二；否则 dune 会误用 Git/MSYS2 的 gcc 或 Cygwin 自带的 ocamlc，报下面的错：

- `cygpath: error converting ...`
- `Fatal error: Cannot find file "dllcrt2.o"`
- `Cannot find file "-lmingw32"`
- `/usr/lib/ocaml\Makefile.config: No such file or directory`

## 3. 复制运行库 DLL（每次 build 后都要做）

`dune build` 会清理 `_build/default/main/` 下不属于构建产物的文件，包括 DLL。因此**每次编译后**都要重新复制：

```bash
BUILD="$PWD/_build/default/main"
MINGW="$WINHOME/AppData/Local/opam/.cygwin/root/usr/x86_64-w64-mingw32/sys-root/mingw/bin"
CACHE="$WINHOME/.cache/learningabook"

# MinGW 提供的 DLL
cp "$MINGW/SDL2.dll" \
   "$MINGW/libsqlite3-0.dll" \
   "$MINGW/zlib1.dll" \
   "$MINGW/libpng16-16.dll" \
   "$MINGW/libfreetype-6.dll" \
   "$MINGW/libjpeg-8.dll" \
   "$BUILD/"

# 官方 SDL2_image / SDL2_ttf 及其依赖（tools/build.sh 会下载到这里）
cp "$CACHE/SDL2_image.dll" \
   "$CACHE/SDL2_ttf.dll" \
   "$CACHE/libavif-16.dll" \
   "$CACHE/libtiff-5.dll" \
   "$CACHE/libwebp-7.dll" \
   "$CACHE/libwebpdemux-2.dll" \
   "$CACHE/pdfium.dll" \
   "$CACHE/7z.dll" \
   "$BUILD/"

cp "$CACHE/7z.exe" "$BUILD/"
ls "$BUILD"/*.dll   # 应看到 14 个（含 pdfium.dll / 7z.dll）
```

如果 `$CACHE` 里缺少 SDL2_image / SDL2_ttf 相关文件，先运行一次 `tools/build.sh` 的下载部分，或从 SDL2_image / SDL2_ttf 官方 Windows 包中解压。脚本见 [tools/build.sh](../tools/build.sh)。缺少 `pdfium.dll` 时运行 `bash tools/fetch-pdfium.sh` 自动下载固定版本 PDFium（Chromium 161 / build 8218）并校验 SHA256。CBR 支持需要 `7z.exe` / `7z.dll`（默认从 `C:/Program Files/7-Zip` 复制到 `$CACHE`，`tools/build-windows.sh` 会自动复制到构建目录）。课堂实时语音的 Opus 编解码器为可选运行时 DLL `libopus-0.dll`：`tools/build-windows.sh` 在缺失时调用 `bash tools/fetch-opus.sh` 从 MSYS2 下载到 `$CACHE` 并复制到构建目录（无该 DLL 时应用自动回退 G.711 μ-law，Opus 测试跳过）。

## 4. 运行

**必须从项目根目录运行**（`main.ml` 会从相对路径 `assets/i18n`、`assets/fonts` 复制资源）：

```bash
./_build/default/main/main.exe
```

程序日志输出到终端 stderr，例如 `[Reader] Epub_parser.parse: ...`。

数据目录默认是：

```
%USERPROFILE%\.local\share\learningabook
```

里面有 `data.db`、`fonts/`、`i18n/`、`plugins/`。要换位置：

```bash
EBOOK_READER_DATA="/c/temp/learningabook-data" ./_build/default/main/main.exe
```

## 5. 一条命令完成编译 + 部署

脚本已在 `tools/build-windows.sh`，内容如下（`WINHOME` 未设置时自动取 Windows 用户目录，避免 `$HOME` 被重定向到别处）：

```bash
#!/bin/bash
set -e
cd "$(dirname "$0")/.."

# opam 的 bin 必须放在最前，其次才是 Cygwin
if [ -z "${WINHOME:-}" ]; then
    if [ -n "${USERPROFILE:-}" ]; then
        WINHOME="$(cygpath -u "$USERPROFILE")"
    else
        WINHOME="$HOME"
    fi
fi
export PATH="$WINHOME/AppData/Local/opam/default/bin:/c/cygwin64/bin:$PATH"
export FLEXLINKFLAGS="${FLEXLINKFLAGS:+$FLEXLINKFLAGS }-subsystem windows"
rm -f "$PWD/_build/default/main/main.exe"

dune build

BUILD="$PWD/_build/default/main"
MINGW="$WINHOME/AppData/Local/opam/.cygwin/root/usr/x86_64-w64-mingw32/sys-root/mingw/bin"
CACHE="$WINHOME/.cache/learningabook"

cp "$MINGW"/SDL2.dll "$MINGW"/libsqlite3-0.dll "$MINGW"/zlib1.dll \
   "$MINGW"/libpng16-16.dll "$MINGW"/libfreetype-6.dll "$MINGW"/libjpeg-8.dll "$BUILD"/
cp "$CACHE"/SDL2_image.dll "$CACHE"/SDL2_ttf.dll "$CACHE"/libavif-16.dll \
   "$CACHE"/libtiff-5.dll "$CACHE"/libwebp-7.dll "$CACHE"/libwebpdemux-2.dll \
   "$CACHE"/pdfium.dll "$CACHE"/7z.dll "$BUILD"/
cp "$CACHE"/7z.exe "$BUILD"/

echo "OK: $BUILD/main.exe (DLLs: $(ls "$BUILD"/*.dll | wc -l))"
```

运行：

```bash
./tools/build-windows.sh
./_build/default/main/main.exe
```

需要本地安装包（MSI）时见 [build-msi.md](build-msi.md)。

## 6. 常见错误

| 现象 | 原因 | 解决 |
|---|---|---|
| `Fatal error: Cannot find file "dllcrt2.o"` / `Cannot find file "-lmingw32"` | PATH 里混入了 MSYS2/Git 的 gcc | 按第 2 节把 opam bin 放最前 |
| `cygpath: error converting ...` | 同时存在多个 cygpath（Git、Cygwin、opam） | 同上；用 `which -a cygpath` 确认实际使用的是哪一个 |
| `/usr/lib/ocaml\Makefile.config: No such file or directory` | dune 找到的是 Cygwin 的 ocamlc，不是 opam 的 | opam bin 必须在 Cygwin 前面 |
| `libsqlite3-0.dll: cannot open shared object file` | 缺少运行库 DLL | 按第 3 节复制后重跑 |
| `Error: unlink(_build/default/main/zlib1.dll): Permission denied` | 上一次的 `main.exe` 还在运行，DLL 被锁 | `powershell -Command "Get-Process main -ErrorAction SilentlyContinue \| Stop-Process -Force"` |
| 重新 build 后应用又启动失败 | `dune build` 删掉了 DLL | 每次 build 后重新执行第 3 节 |
| 启动后能开界面，但打开书报错或字体不对 | 不是在项目根目录启动，`assets/` 相对路径找不到 | `cd` 到项目根目录再运行 |

## 7. 说明

- 当前 `main/dune` 只构建 `(modes exe)`，`main.exe` 是 native 程序，启动时 `Dynlink.is_native = true`，固定走**静态插件注册**（Reader + Notes）。
- `.cmo` 动态加载路径需要 bytecode 版 `main.bc`，当前没有构建；详见 [work.md](work.md#三阶段二动态加载)。
- `tools/build.sh` 的 `OPAM_CYG_BIN` 和 `$HOME/.cache/learningabook` 假设 `$HOME` 是 `C:\Users\<用户名>`；如果 Git Bash 的 `HOME` 被改到了别处（本机为 `C:\SPB_Data`），脚本会找错路径，请使用本文的显式路径。
