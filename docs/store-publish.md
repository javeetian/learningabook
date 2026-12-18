# 发布到 Microsoft Store（MSIX）

**当前状态（2026-12-16）**：应用已准备好 MSIX 打包链路，本机可生成 Store 提交用安装包，并在解包后的“安装目录”里验证过启动、界面、字体与数据目录。**正式提交到 Store 还需要 Microsoft Partner Center 开发者账号**：保留应用名称、拿到 App identity 并上传提交（涉及账号登录、开发者注册费与协议，无法自动完成）。

- 打包脚本：[tools/build-msix.sh](../tools/build-msix.sh)
- 清单模板：[packaging/AppxManifest.xml.template](../packaging/AppxManifest.xml.template)
- 身份配置示例：[packaging/store-identity.env.example](../packaging/store-identity.env.example)
- 图标资源：[packaging/Assets/](../packaging/Assets/)、[assets/icons/](../assets/icons/)
- 商店截图：[packaging/screenshots/](../packaging/screenshots/)
- 图标生成脚本：[tools/gen-store-icons.py](../tools/gen-store-icons.py)

---

## 1. 在 Partner Center 创建应用并获取 App identity

1. 打开 [Partner Center](https://partner.microsoft.com/dashboard)，注册/登录 Microsoft Partner Center 开发者账号（个人开发者需要一次性注册费）。
2. 进入 **Apps and features**（应用和功能）→ **New product** → **App**，创建一个新应用。
3. 保留（Reserve）应用名称 **Learning A Book**。如果名称已被占用，换成可用的变体（例如 `Learning A Book - EPUB Reader`），并同步修改清单里的 `DisplayName`。
4. 打开该产品 → **Product management** → **App identity**（应用标识），记下：

   | Partner Center 字段 | 配置变量 |
   |---|---|
   | Package/Identity/Name | `STORE_IDENTITY_NAME` |
   | Package/Identity/Publisher（`CN=...` 形式） | `STORE_PUBLISHER` |
   | Package/Properties/PublisherDisplayName | `STORE_PUBLISHER_DISPLAY_NAME` |

> 清单里的 `Identity` 必须与 Partner Center 完全一致，否则上传包时会报身份不匹配。

## 2. 配置身份并打包

```bash
cd /path/to/learningabook
cp packaging/store-identity.env.example packaging/store-identity.env
```

编辑 `packaging/store-identity.env`，填入第 1 步拿到的三个值，以及版本号（4 段数字，Store 提交要求最后一段为 0）：

```bash
STORE_IDENTITY_NAME="12345Publisher.LearningABook"
STORE_PUBLISHER="CN=00000000-0000-0000-0000-000000000000"
STORE_PUBLISHER_DISPLAY_NAME="Your Publisher Name"
STORE_VERSION="1.0.0.0"
```

`packaging/store-identity.env` 已加入 `.gitignore`，不会提交到仓库。也可以不建文件，直接用环境变量覆盖。

然后打包：

```bash
./tools/build-msix.sh
```

脚本会：

1. 调用 `tools/build-windows.sh` 编译并复制 12 个运行时 DLL（可用 `SKIP_BUILD=1` 跳过编译）；
2. 把 `main.exe`、DLL、`assets/fonts`、`assets/i18n`、`assets/icons`、`packaging/Assets/*.png` 放进 `_build/msix/stage/`；
3. 用真实身份替换 `AppxManifest.xml` 中的占位符，写出 `_build/msix/stage/AppxManifest.xml`；
4. 调用 Windows SDK 的 `makeappx.exe` 生成：

```
_build/msix/LearningABook_<版本>_x64.msix
```

**不需要签名证书**：通过 Microsoft Store 分发的 MSIX 由 Store 在认证通过后自动重新签名（Microsoft 官方文档："code signing is free and handled for you automatically"）。如果要在本机侧载测试，才需要自签名证书，见下文。

### 清单要点

- 完整信任 Win32 桌面应用：`EntryPoint="Windows.FullTrustApplication"` + `rescap:Capability Name="runFullTrust"`
- 架构：`x64`
- 目标系统：`Windows.Desktop`，最低 `10.0.19041.0`（Windows 10 2004），`MaxVersionTested=10.0.26100.0`
- 资源语言：`en-US`、`zh-CN`

### 包体积与字体许可

- 安装包约 22 MB（`1.0.2.0`）。主要占用：`LXGWWenKai-Regular.ttf` 压缩后约 13 MB、`main.exe` 约 4 MB、12 个 DLL 约 4.5 MB；图片只占约 1.5 MB。
- `NotoSansSC-Regular.ttf` 已损坏（截断文件，SDL_ttf 下字形透明），已从仓库删除；打包时也不包含商店展示图（`StoreListingLogo.png`、`SuperHeroArt_*.png`），它们只用于 Partner Center 列表。
- 内置字体 **LXGW WenKai** 使用 SIL Open Font License 1.1（OFL-1.1），允许随应用免费再分发；许可证与版权声明已放在 `assets/fonts/OFL-LXGWWenKai.txt`，随 MSIX 一起打包，并在首次运行时随字体复制到数据目录，满足 OFL 的“随字体附带版权与许可声明”要求。

## 3. 本机验证

### 3.1 检查包内容（无需管理员）

```bash
MAKEAPPX="/c/Program Files (x86)/Windows Kits/10/bin/10.0.26100.0/x64/makeappx.exe"
MSYS2_ARG_CONV_EXCL='*' MSYS_NO_PATHCONV=1 \
  "$MAKEAPPX" unpack /p "$(cygpath -w _build/msix/LearningABook_1.0.0.0_x64.msix)" \
                    /d "$(cygpath -w /c/tmp/msix-unpack)" /o
```

解包目录应包含：`AppxManifest.xml`、`AppxBlockMap.xml`、`main.exe`、12 个 DLL、`assets/`（字体、i18n、图标、商店 logo）。

### 3.2 模拟“安装后从其他目录启动”

从解包目录直接运行、并把当前目录切到别处，验证资源查找不依赖当前目录：

```bash
cd /c/tmp && USERPROFILE='C:/tmp/fakehome' LOCALAPPDATA='C:/tmp/localapp' \
  EBOOK_SNAPSHOT_FILE='C:/tmp/snap.png' EBOOK_SNAPSHOT_MS=1500 \
  /c/tmp/msix-unpack/main.exe
```

已验证结果：

- `assets/fonts`、`assets/i18n` 从 exe 同目录正确加载
- 新用户首次启动时数据目录为 `%LOCALAPPDATA%\LearningABook`（`data.db`、`fonts/`、`i18n/`）
- 已有旧数据（`%USERPROFILE%\.local\share\learningabook\data.db`）的机器会继续沿用旧目录，不会丢书/丢笔记

### 3.3 本机侧载（可选，需要管理员/开发者模式）

需要自己生成一张 Subject 与 `STORE_PUBLISHER` 相同的代码签名证书，信任证书后执行 `Add-AppxPackage`：

```powershell
# 以管理员身份运行
$publisher = "CN=<你的 Publisher>"
$cert = New-SelfSignedCertificate -Type CodeSigningCert -Subject $publisher `
  -KeyUsage DigitalSignature -FriendlyName "Learning A Book Dev" `
  -CertStoreLocation "Cert:\CurrentUser\My"
$pwd = ConvertTo-SecureString -String "devpass" -Force -AsPlainText
Export-PfxCertificate -Cert $cert -FilePath "$env:TEMP\learningabook-dev.pfx" -Password $pwd
Export-Certificate -Cert $cert -FilePath "$env:TEMP\learningabook-dev.cer"
Import-Certificate -FilePath "$env:TEMP\learningabook-dev.cer" -CertStoreLocation Cert:\LocalMachine\Root
```

然后在 Git Bash 里签名并安装：

```bash
STORE_CERT_THUMBPRINT="<上面的 Thumbprint>" SKIP_BUILD=1 ./tools/build-msix.sh
powershell -Command "Add-AppxPackage -Path '$(cygpath -w _build/msix/LearningABook_1.0.0.0_x64.msix)'"
```

（也可以直接设置 `STORE_PFX` / `STORE_PFX_PASSWORD` 让脚本用 pfx 签名。）

## 4. 在 Partner Center 提交

1. 进入产品 → **Packages**（包）→ 上传 `_build/msix/LearningABook_<版本>_x64.msix`。上传后 Partner Center 会校验清单、身份、图标和资源。
2. **Store listing**（商店列表）：
   - 应用类别建议：**Books**（或 Education / Reference）
   - 应用图标：`packaging/Assets/StoreListingLogo.png`（300×300）
   - 截图：`packaging/screenshots/store-01-light.png`、`store-02-dark.png`（1447×784，满足 1366×768 下限；可再补几张）
   - 描述、特性可以按下面文案修改
   - 支持联系方式、隐私政策 URL 按 Partner Center 表单填写
3. **Pricing and availability**：免费；市场可选全部；架构限 x64；最低系统 Windows 10 2004（19041）或更高。
4. **Age ratings**：填写 IARC 问卷（无内容分级问题，通常为全年龄）。
5. **Properties**：确认“此应用不收集/传输个人信息”（离线阅读器，无遥测、无网络访问）。
6. 点击 **Submit for certification**（提交认证）。
   - 认证期间 Microsoft 会测试安装包，并在通过后用 Microsoft 证书重新签名；
   - 通过后即可选择发布时间。

### 商店列表文案草稿

- 名称：Learning A Book
- 简短描述（中文）：支持高亮、笔记与目录跳转的 EPUB 电子书阅读器。
- 简短描述（英文）：An EPUB reader with highlights, notes, and a table of contents.
- 简介（中文）：
  > Learning A Book 是一款轻量的桌面 EPUB 阅读器。支持中文与英文排版、目录树跳转、阅读进度记忆、明暗主题、字体切换以及内置中英界面；可以直接在正文里选中文字，右键高亮、添加笔记或取消选区，高亮与笔记按章节文字位置保存，窗口缩放或重新分页后仍会跟随原文。
- 功能列表：
  - 打开 EPUB，按章节自动分页
  - 目录树折叠与跳转
  - 鼠标划词，右键菜单：高亮 / 笔记 / 翻译 / 取消
  - 高亮与笔记随书持久化，并按章节文字位置锚定
  - 阅读进度自动保存
  - 明暗主题、字体选择、中英文界面
  - 完全离线，不收集个人数据

### 隐私政策（将来加入登录/联网学习时）

隐私政策已提供英文版（主版本，用于 Partner Center 填写的 URL）和中文版：

| 语言 | Markdown | 可直接托管的 HTML |
|---|---|---|
| English | [privacy-policy.md](privacy-policy.md) | [privacy-policy.html](privacy-policy.html) |
| 中文 | [privacy-policy-zh.md](privacy-policy-zh.md) | [privacy-policy-zh.html](privacy-policy-zh.html) |

用 GitHub Pages 托管即可得到公开 URL（仓库是公开的）：

1. GitHub 仓库 **Settings → Pages** → Source 选 **Deploy from a branch**，Branch 选 `main`、目录选 `/docs`，保存
2. 等待 1–2 分钟后，隐私政策 URL 为：
   - 英文：`https://javeetian.github.io/learningabook/privacy-policy.html`
   - 中文：`https://javeetian.github.io/learningabook/privacy-policy-zh.html`
3. Partner Center **属性 → 隐私策略**：
   - 当前 1.0.0 版本纯离线，答“否”是准确的；
   - 如果希望现在就把政策 URL 挂上 / 或将来加入登录、云同步、在线学习时，选“是，我的产品访问、收集或传输个人信息”并填入英文 URL：`https://javeetian.github.io/learningabook/privacy-policy.html`
4. 政策第 2 节已经写了将来在线功能（账号、云同步、在线学习等）可能收集的数据；真正上线这些功能时按实际实现补充/修改后再更新 GitHub Pages。

注意：

- 如果不想公开 GitHub Issues 作为联系方式，可以在两个版本文件里的“Contact us / 联系我们”补充正式支持邮箱后重新部署。
- 商店审核通常只检查隐私政策 URL 是否可公开访问、内容是否说明了收集哪些数据；上线在线功能前建议让法务再确认（尤其涉及中国大陆 PIPL 的单独同意、儿童个人信息规则等）。

## 5. 后续版本更新

1. 修改 `STORE_VERSION`（例如 `1.0.1.0`，必须大于上一次提交的版本）。
2. `./tools/build-msix.sh`
3. Partner Center → 产品 → Packages → 上传新包 → 提交认证。

## 6. 常见问题

| 现象 | 原因 / 处理 |
|---|---|
| `makeappx.exe not found` | 安装 Windows SDK；脚本会在 `C:\Program Files (x86)\Windows Kits\10\bin\<版本>\x64` 查找 |
| MakeAppx 报 `Unknown command line option: "D:/"` | Git Bash 把 `/d` 当成路径改写；脚本已用 `MSYS2_ARG_CONV_EXCL='*' MSYS_NO_PATHCONV=1` 规避 |
| 上传 Partner Center 报身份不匹配 | 检查 `STORE_IDENTITY_NAME` / `STORE_PUBLISHER` 是否与 App identity 完全一致（`CN=` 大小写、GUID 一致） |
| 侧载时报证书不受信任 | 需要把自签名证书导入 `LocalMachine\Root`（管理员），或开启开发者模式 |
| 数据目录在哪里 | 新用户：`%LOCALAPPDATA%\LearningABook`；已有旧数据：`%USERPROFILE%\.local\share\learningabook`（沿用） |
| 应用需要管理员权限吗 | 不需要；清单只声明 `runFullTrust` |
