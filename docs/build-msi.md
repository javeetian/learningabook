# 生成 MSI 本地安装包

`tools/build-msi.sh` 用于生成本机可安装的 Windows Installer 包：

```text
_build/msi/LearningABook_<版本>_x64.msi
```

## 1. 环境要求

- Git Bash
- Python 3.12 或更早版本（使用标准库 `msilib` 编写 MSI 数据库和 CAB；Python 3.13 已移除 `msilib`）
  - 如果 PATH 中的 `python` 版本过新，可用 `MSI_PYTHON=/path/to/python3.12` 指定
- 可选的 Windows SDK `signtool.exe`（仅签名时需要）

> 当前机器 `python` 为 3.12，可直接使用；不需要安装 WiX 或 Inno Setup。

## 2. 生成安装包

```bash
./tools/build-msi.sh
```

脚本会：

1. 调用 `tools/build-windows.sh` 编译并复制 12 个运行库 DLL；
2. 将 `main.exe`、DLL、`assets/fonts`、`assets/i18n`、`assets/icons`、`LICENSE` 放入 `_build/msi/stage/`；
3. 调用 `tools/make_msi.py` 写入 MSI 表、图标、开始菜单快捷方式和 CAB 压缩流；
4. 输出 `_build/msi/LearningABook_<版本>_x64.msi`。

只打包已有构建（跳过编译）：

```bash
SKIP_BUILD=1 ./tools/build-msi.sh
```

指定已有构建目录（例如 `_build/msix/stage`）：

```bash
SKIP_BUILD=1 BUILD_DIR="$PWD/_build/msix/stage" ./tools/build-msi.sh
```

版本默认读取 `packaging/store-identity.env` 的 `STORE_VERSION`，可用环境变量覆盖：

```bash
STORE_VERSION=1.0.3.0 ./tools/build-msi.sh
STORE_PUBLISHER_DISPLAY_NAME="iLifeiTech" ./tools/build-msi.sh
```

## 3. 安装与卸载

双击 MSI 即可安装：会显示安装进度，完成后进入“完成”界面；也可以命令行安装：

```bash
msiexec /i "$(cygpath -w _build/msi/LearningABook_1.0.3.0_x64.msi)"
```

静默安装 / 卸载：

```bash
msiexec /i "$(cygpath -w _build/msi/LearningABook_1.0.3.0_x64.msi)" /qn
msiexec /x "{ProductCode}" /qn
```

`{ProductCode}` 在生成安装包时由脚本输出（每次打包都会变化；同版本重新打包后旧的 MSI 文件包代码不同，卸载请用当前的 `{ProductCode}` 或到“设置 → 应用”中卸载）。

安装信息：

- 按当前用户安装，无需管理员权限：`%LOCALAPPDATA%\Programs\LearningABook`
- 开始菜单快捷方式：`Learning A Book`
- 卸载：Windows「设置 → 应用 → 已安装的应用」中卸载，或 `msiexec /x "{ProductCode}"`
- 可选覆盖安装目录：`msiexec /i package.msi INSTALLDIR="D:\Apps\LearningABook"`
- 使用固定的 `UpgradeCode`，每次打包生成新的 `ProductCode`；升级表匹配 `<= 当前版本`（含同版本），因此升级到新版本或同版本重新打包后安装，都会先卸载旧版本再安装新版本
- 应用数据目录不变（默认 `%LOCALAPPDATA%\LearningABook` 或已有旧数据目录），升级/重装不会影响书籍、笔记与高亮

## 4. 打包内容与实现

- 构建脚本：[tools/build-msi.sh](../tools/build-msi.sh)
- MSI 生成脚本：[tools/make_msi.py](../tools/make_msi.py)
  - 使用 `msilib` 创建 `Directory`、`Component`、`Feature`、`File`、`Media`、`Shortcut`、`Icon`、`Upgrade`、`CustomAction`、`Dialog`/`Control`、标准执行与 UI 序列表
  - 开始菜单与“应用和功能”使用 `assets/icons/app.ico`
  - 安装界面为最小进度/完成对话框：安装进度页 + 完成页（Finish）

## 5. 常见问题

| 现象 | 原因 | 解决 |
|---|---|---|
| `Python 3.12 or older with msilib is required` | 当前 Python 为 3.13+，没有 `msilib` | 安装 Python 3.12，并用 `MSI_PYTHON=/path/to/python3.12` 指定 |
| 安装时提示需要管理员权限 | 使用了 `ALLUSERS=1` 或 `INSTALLDIR` 指向受保护目录 | 默认按当前用户安装到 `%LOCALAPPDATA%\Programs\LearningABook`，无需管理员 |
| 旧版本未自动升级 | 旧版本不是用本脚本生成的 MSI，或 `UpgradeCode` 不一致 | 先手动卸载旧版本，再安装新版本 |

## 6. 可选签名

与 `tools/build-msix.sh` 相同，可用 `signtool` 对生成的 MSI 签名（需要 Windows SDK）：

```bash
signtool sign /fd SHA256 /f cert.pfx /p password _build/msi/LearningABook_1.0.3.0_x64.msi
```
