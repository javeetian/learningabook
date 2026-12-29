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

> 以下文案覆盖全部已支持格式与功能（EPUB / MOBI / AZW / KF8 / FB2 / RTF / HTML / Markdown / TXT / Org / PDF / CBZ / CBR），可直接粘贴到 Partner Center 对应字段。字段长度均低于商店上限（说明 ≤ 10000 字符、此版本的新增功能 ≤ 1500 字符、产品功能每项 ≤ 200 字符）。

#### 中文（简体）

- 名称：Learning A Book
- 简短描述（中文）：支持 EPUB、PDF、MOBI、CBZ/CBR 等多格式的电子书阅读器，带划词高亮、笔记、主题与 PDF 连续滚动。
- 说明（描述）：
  > Learning A Book 是一款轻量、专注的桌面电子书阅读器，适合中文与多语言书籍、文档和漫画的阅读、划词高亮与笔记整理。
  >
  > 支持 EPUB（EPUB 2/3）、MOBI / AZW / AZW3 / KF8、FB2、RTF、HTML、Markdown、TXT、Org mode 等流式电子书，以及 PDF、CBZ、CBR 等固定版式文档与漫画。流式书籍会按当前窗口宽度自动分页，支持中英文混排、目录树展开/折叠与章节跳转；PDF 提供选择/手形、放大、缩小、旋转、适合页面、适合宽度、连续垂直滚动与双页并排，支持目录跳转、页面内外部链接单击跳转/打开、文字划词、高亮和添加笔记；支持打开加密 PDF（密码输入与错误重试）；CBZ/CBR 可直接按页浏览图片漫画。
  >
  > 阅读体验可按需调整：内置亮色、暗色、纸色、深海蓝、森林绿及自定义主题（支持色盘选色与 JSON 主题导入），PDF 页面内容也会跟随主题重新着色；工具栏提供亮度滑块可随时调暗整个应用显示（软件调光，不影响系统亮度）；可搜索阅读字体并实时预览；可调整页边距、行距、字间距与字号；可显示/隐藏工具栏、目录栏、笔记栏和状态栏，并拖动分隔线调整侧栏宽度。窗口缩放后正文会重新排版，高亮、笔记与阅读位置仍按原文锚定。
  >
  > 支持全文搜索：按 Ctrl+F 打开左侧搜索框，输入关键词即可查看页码与摘要列表、匹配总数，使用上一个/下一个或 F3 / Shift+F3 切换并跳转到原文高亮（适用于所有流式格式与 PDF 文本层）。
  >
  > PDF / CBZ / CBR 等固定版式文档的目录栏还提供「缩略图」页签：按页懒加载页面缩略图并高亮当前页，滚动或点击缩略图即可快速跳转；缩略图会跟随当前主题着色。
  >
  > 在正文中拖动鼠标即可划词，拖动时的选区预览颜色就是当前设置的高亮颜色；右键可复制、高亮/取消高亮、新建/删除笔记。右键菜单提供黄/绿/蓝/粉/橙/紫六种高亮颜色及背景高亮/下划线/删除线三种样式，已有高亮也可修改颜色和样式；色块行末的「...」按钮背景始终显示单独保存的自定义颜色（未设置时为默认黄色，不随预设色块或色盘网格选色变化）：单击把该自定义颜色应用到选区（新建高亮）或已有高亮（改变其颜色），双击打开完整色盘弹窗，单击色块立即应用或输入 #RRGGBB 自定义颜色；通过自定义颜色输入框（#RRGGBB）应用的颜色会同时更新并保存自定义颜色，预设色块和色盘网格色块只改变当前高亮颜色（用于拖动选区预览和新建高亮）、不会改变自定义颜色；当前高亮颜色也会自动记住并保存，之后选中其它文本时选区预览和新建高亮沿用该颜色；笔记卡片会显示引用原文的小字摘要，支持多行编辑、折叠、删除和点击跳转。支持将全书高亮和笔记导出为 Markdown（文件 → 导出笔记/高亮），也支持从导出的 Markdown 文件导入到当前书籍（文件 → 导入笔记/高亮），通过稳定锚点与原文匹配精确定位到书内位置并恢复颜色/样式。高亮、笔记、阅读进度以及每本书的 PDF 视图状态都保存在本地，重启后自动恢复。应用完全离线运行，不联网、无需账号、不收集个人数据，内置中文与 English 界面。
- 此版本的新增功能（1.1.2.0）：
  > V1.1.2.0 更新：
  > • 新增多格式支持：EPUB、MOBI / AZW / AZW3 / KF8、FB2、RTF、HTML、Markdown、TXT、Org mode、PDF、CBZ、CBR。
  > • PDF 阅读增强：目录书签、选择/手形、放大/缩小、旋转、适合页面/适合宽度、连续垂直滚动，支持文字划词、高亮与笔记。
  > • PDF 页面内容跟随主题重新着色（大尺寸彩色图片保留原色），切换主题即时生效。
  > • 笔记卡片新增引用原文小字摘要，超出宽度自动显示省略号。
  > • 新增暗色、纸色、深海蓝、森林绿与自定义主题，支持字体搜索预览、中英文界面与阅读布局调整。
  > • 新增全文搜索：Ctrl+F 打开左侧搜索，输入关键词实时显示页码与摘要列表、匹配总数，支持 F3 / Shift+F3 上一个/下一个及点击跳转并高亮原文（流式格式与 PDF 文本层均支持）。
  > • 新增页面缩略图侧栏：PDF / CBZ / CBR 目录栏可切换到「缩略图」页签，按可见区域懒加载缩略图，当前页高亮，点击缩略图跳转，缩略图跟随主题着色。
  > • 新增 PDF 链接跳转：单击页面中的链接注释，内部链接跳转到目标页，外部 URL 使用系统默认浏览器或邮件程序打开（拖动划词/平移不会误触发）。
  > • 新增 PDF 双页并排阅读：按两页一组并排显示，支持两页划词、高亮、笔记与链接，可通过 PDF 工具栏的连续滚动 / 双页按钮切换阅读模式。
  > • 工具栏新增亮度滑块：可调暗整个应用显示（软件调光，不修改系统亮度），设置自动保存。
  > • 高亮/笔记增强：支持 6 种高亮颜色与背景高亮/下划线/删除线样式，右键可修改已有高亮外观；拖动划词时选区预览跟随当前设置的颜色；色块行末「...」按钮背景始终显示单独保存的自定义颜色（不随其它色块变化），单击把自定义颜色应用到选区或已有高亮，双击打开完整色盘并支持输入 #RRGGBB 自定义颜色；预设色块和色盘网格色块只改变当前高亮颜色，通过自定义颜色输入框（#RRGGBB）应用才更新自定义颜色；当前高亮颜色自动记住并用于之后选中文本的选区预览与新高亮；新增「文件 → 导出笔记/高亮...」与「文件 → 导入笔记/高亮...」（导出含稳定锚点，导入精确还原书内位置、颜色与样式，兼容旧导出文件按原文搜索，重复自动跳过）。
  > • 新增加密 PDF 支持：打开或启动恢复加密 PDF 时弹出密码框，错误提示重试。
  > • 新增文档属性、导出当前页图片（PDF/CBZ/CBR）与导出当前页文本。
  > • 优化安装包运行环境，修复商店/MSI 版本启动问题。
- 产品功能（逐项添加，每项一条）：
  1. 支持 EPUB、MOBI / AZW / AZW3 / KF8、FB2、RTF、HTML、Markdown、TXT、Org、PDF、CBZ / CBR 等多种格式
  2. EPUB 等流式书籍按窗口宽度自适应分页，支持中英文混排与目录树折叠跳转
  3. PDF 阅读工具栏：选择 / 手形、放大、缩小、旋转、适合页面、适合宽度
  4. PDF 连续垂直滚动模式，方便流畅浏览长篇文档
  5. PDF 文字划词选择、高亮与笔记，支持右键菜单和笔记栏管理
  6. 鼠标划词高亮、添加 / 编辑 / 删除笔记，高亮与笔记按原文位置锚定
  7. 笔记卡片显示引用原文摘要，超长自动省略
  8. 高亮、笔记、阅读进度与视图状态自动保存，重启后恢复
  9. 亮色、暗色、纸色、深海蓝、森林绿及自定义主题，PDF 内容随主题着色
  10. 自定义主题支持色盘选色与 JSON 导入，主题配置本地保存
  11. 阅读字体搜索、分类与实时预览，可调页边距、行距、字间距与字号
  12. 工具栏、目录栏、笔记栏、状态栏可显示/隐藏，侧栏宽度可拖动调整
  13. 支持窗口缩放重排、全屏（F11）、快捷键及中英文界面切换
  14. 全文搜索（Ctrl+F）：页码+摘要结果列表、匹配计数、上一个/下一个（F3 / Shift+F3），点击跳转并高亮原文
  15. 页面缩略图侧栏：PDF / CBZ / CBR 目录栏切换到缩略图页签，懒加载、当前页高亮、点击跳转并跟随主题着色
  16. PDF 链接跳转：单击内部链接跳到目标页，外部 http/https/mailto 链接用系统默认程序打开
  17. PDF 双页并排阅读：两页并排显示，支持两页划词/高亮/笔记/链接，可通过 PDF 工具栏按钮切换单页/连续滚动/双页并排
  18. 工具栏亮度滑块：软件调光调暗整个应用显示，不影响系统亮度，设置自动保存
  19. 高亮颜色（黄/绿/蓝/粉/橙/紫）与背景/下划线/删除线样式，可修改已有高亮；拖动划词选区预览跟随设置的颜色；色块行末「...」按钮背景始终显示自定义颜色，单击应用自定义颜色、双击打开完整色盘并支持输入自定义 #RRGGBB 颜色；自定义颜色仅由 #RRGGBB 输入更新并单独保存，预设色块或色盘网格色块不会改变它；当前高亮颜色自动记住并用于之后选中文本的选区预览与新高亮；支持导出笔记/高亮为 Markdown 及从 Markdown 导入并精确定位到书内原文
  20. 打开加密 PDF 支持密码输入、错误重试，并可记住本次会话密码
  21. 文档属性查看，导出当前页图片（固定版式）与当前页文本
  22. 完全本地离线运行，不联网、不收集或上传个人数据

#### English (en-US)

- Name: Learning A Book
- Short description: A lightweight multi-format e-book reader for EPUB, PDF, MOBI, CBZ/CBR and more, with highlights, notes, themes, and continuous PDF scrolling.
- Description:
  > Learning A Book is a lightweight, focused desktop e-book reader for reading, highlighting, and taking notes on books, documents, and comics in Chinese and many other languages.
  >
  > It opens reflowable books in EPUB (EPUB 2/3), MOBI / AZW / AZW3 / KF8, FB2, RTF, HTML, Markdown, TXT, and Org mode, as well as fixed-layout documents and comics in PDF, CBZ, and CBR. Reflowable books paginate automatically to the current window width with mixed Chinese/English text, a collapsible table of contents, and chapter jumping. PDF adds Select/Hand tools, Zoom In/Out, Rotate, Fit Page, Fit Width, continuous vertical scrolling, and two-page spread, plus outline navigation, clickable internal/external links, text selection, highlights, and notes. CBZ/CBR comics are browsed page by page as images.
  >
  > Reading can be tuned to your preferences: Light, Dark, Paper, Deep Sea Blue, Forest Green, and custom themes (with a color picker and JSON theme import); PDF page content is recolored to follow the active theme. A toolbar Brightness slider dims the whole app with a software overlay without changing system brightness, and a searchable font picker offers live preview, adjustable margins, line spacing, character spacing, and font size, togglable toolbar/TOC/notes/status bars, and draggable sidebar dividers are included. When the window is resized, text reflows while highlights, notes, and reading position stay anchored to the original text.
  >
  > Full-text search via Ctrl+F: type a keyword in the left sidebar to see a page/snippet result list and match count, switch results with Previous/Next or F3 / Shift+F3, and jump to the highlighted text (works for reflowable formats and PDF text layers).
  >
  > For fixed-layout documents (PDF / CBZ / CBR), the sidebar also offers a Thumbnails tab: page thumbnails load lazily, the current page is highlighted, and clicking a thumbnail jumps to that page; thumbnails follow the active theme.
  >
  > Drag to select text in the reading pane; the drag selection preview uses the current highlight color, then right-click to copy, highlight/unhighlight, or create/delete a note. The context menu offers six highlight colors (yellow/green/blue/pink/orange/purple) and Fill/Underline/Strike styles, and existing highlights can be recolored or restyled; the ... button at the end of the swatch row always shows the separately saved custom color (default yellow if unset, never following preset swatches or palette grid swatches): single-click applies that custom color (new highlight or recolor the existing one), double-click opens a full color palette dialog where you can click a swatch or enter a custom #RRGGBB color; applying a #RRGGBB custom color updates and saves the custom color, while preset swatches and palette grid swatches only change the current highlight color (used for drag-selection previews and new highlights) without changing the custom color; the current highlight color is also remembered and saved and reused for drag-selection previews and highlights on other selected text; note cards show a small excerpt of the quoted text and support multi-line editing, collapsing, deleting, and click-to-jump. Export all highlights and notes to Markdown via File → Export Notes / Highlights, and import them back into the current book via File → Import Notes / Highlights: stable anchors and quote matching locate each item precisely in the book text and restore its color and style. Highlights, notes, reading progress, and per-book PDF view state are stored locally and restored on restart. The app runs fully offline with no network access, no account, and no personal data collection, and includes Chinese and English interfaces.
- What's new in this version (1.1.2.0):
  > V1.1.2.0:
  > • Multi-format support: EPUB, MOBI / AZW / AZW3 / KF8, FB2, RTF, HTML, Markdown, TXT, Org mode, PDF, CBZ, and CBR.
  > • PDF reading: outline/bookmarks, Select/Hand, Zoom In/Out, Rotate, Fit Page/Width, continuous vertical scrolling, text selection, highlights, and notes.
  > • PDF page content follows the active theme (large color images keep original colors), with instant updates when switching themes.
  > • Note cards now show a single-line excerpt of the quoted text with an ellipsis when it does not fit.
  > • Added Dark, Paper, Deep Sea Blue, Forest Green, and custom themes; font search/preview, Chinese/English UI, and reading layout controls.
  > • Added full-text search: open the left sidebar search with Ctrl+F, get live page/snippet results and match counts, navigate with F3 / Shift+F3 or click a result to jump and highlight the match (reflowable books and PDF text layers).
  > • Added a Thumbnails sidebar tab for PDF / CBZ / CBR: lazy-loaded page thumbnails, current-page highlight, click-to-jump navigation, and theme-aware coloring.
  > • Added PDF link navigation: click a link annotation to jump to an internal destination page or open an external URL in the system default browser or mail client (dragging to select or pan does not trigger links).
  > • Added PDF two-page spread reading with selection, highlights, notes, and links on both pages, switchable between Single Page / Continuous Scroll / Two-Page Spread via PDF toolbar buttons.
  > • Added a toolbar Brightness slider to dim the whole app with a software overlay (no system brightness change); the setting is saved automatically.
  > • Highlights & notes: six highlight colors and Fill/Underline/Strike styles, restyle existing highlights from the context menu; the drag-selection preview follows the current color; the ... button always shows the separately saved custom color (single-click applies it to new or existing highlights, double-click opens the full color palette with custom #RRGGBB input); preset swatches and palette grid swatches only change the current highlight color (used for drag-selection previews and subsequent highlights), while the custom color is updated only by #RRGGBB custom input; export all highlights/notes to Markdown via File → Export Notes / Highlights, and import them via File → Import Notes / Highlights (stable anchors restore exact in-book positions, colors, and styles; older exports fall back to quote search; duplicates are skipped).
  > • Added encrypted PDF support: opening or restoring an encrypted PDF prompts for the password and retries on error.
  > • Added Document Properties, Export Current Page Image (PDF/CBZ/CBR), and Export Current Page Text.
  > • Improved packaged runtime environment and fixed startup on Store/MSI builds.
- Product features (add one per line):
  1. Supports EPUB, MOBI / AZW / AZW3 / KF8, FB2, RTF, HTML, Markdown, TXT, Org, PDF, and CBZ / CBR
  2. Reflowable books paginate to the window width with mixed Chinese/English text and a collapsible TOC
  3. PDF toolbar: Select/Hand, Zoom In/Out, Rotate, Fit Page, Fit Width
  4. Continuous vertical PDF scrolling for long documents
  5. PDF text selection, highlights, and notes with context menu and notes sidebar
  6. Drag-to-highlight and add/edit/delete notes anchored to the original text position
  7. Note cards show a quoted-text excerpt with ellipsis when too long
  8. Highlights, notes, reading progress, and view state save automatically and restore on restart
  9. Light, Dark, Paper, Deep Sea Blue, Forest Green, and custom themes; PDF content follows the theme
  10. Custom themes with color picker and JSON import, stored locally
  11. Font search, categories, and live preview; adjustable margins, line spacing, character spacing, and size
  12. Toggle toolbar, TOC, notes, and status bar; drag dividers to resize sidebars
  13. Window-resize reflow, fullscreen (F11), keyboard shortcuts, and Chinese/English UI
  14. Full-text search (Ctrl+F): page + snippet result list, match count, Previous/Next (F3 / Shift+F3), click to jump and highlight
  15. Thumbnails sidebar for PDF / CBZ / CBR: lazy loading, current-page highlight, click-to-jump, and theme-aware coloring
  16. PDF link navigation: click internal links to jump pages or external links to open in the default browser / mail client
  17. PDF two-page spread: side-by-side pages with selection, highlights, notes, and links, switchable between Single Page / Continuous Scroll / Two-Page Spread via PDF toolbar buttons
  18. Toolbar Brightness slider: software dimming of the whole app, independent of system brightness, saved automatically
  19. Highlight colors (yellow/green/blue/pink/orange/purple) and Fill/Underline/Strike styles, editable on existing highlights; drag-selection preview follows the set color; the ... palette button always shows the custom color, single-click applies it and double-click opens the full palette with custom #RRGGBB colors, the custom color is updated only by #RRGGBB input (preset and palette grid swatches do not change it), and the current highlight color is reused for drag-selection previews and new highlights on other selected text; Markdown export and Markdown import that precisely locates each item in the book text
  20. Encrypted PDF support with password prompt, error retry, and in-memory session password cache
  21. Document properties, current page image export (fixed-layout), and current page text export
  22. Fully offline; no network access and no collection or upload of personal data

### 隐私政策与用户协议（在线功能/课堂模式）

隐私政策与课堂模式用户协议均提供英文版（主版本，用于 Partner Center 填写的 URL）和中文版（生效日期 2026-12-29，已按当前版本的可选在线功能更新：划词翻译、插件市场/外部插件、课堂局域网与公网中继、将来语音）：

| 文档 | 语言 | Markdown | 可直接托管的 HTML |
|---|---|---|---|
| 隐私政策 | English | [privacy-policy.md](privacy-policy.md) | [privacy-policy.html](privacy-policy.html) |
| 隐私政策 | 中文 | [privacy-policy-zh.md](privacy-policy-zh.md) | [privacy-policy-zh.html](privacy-policy-zh.html) |
| 用户协议（课堂/在线功能） | English | [terms-of-service.md](terms-of-service.md) | [terms-of-service.html](terms-of-service.html) |
| 用户协议（课堂/在线功能） | 中文 | [terms-of-service-zh.md](terms-of-service-zh.md) | [terms-of-service-zh.html](terms-of-service-zh.html) |

用 GitHub Pages 托管即可得到公开 URL（仓库是公开的）：

1. GitHub 仓库 **Settings → Pages** → Source 选 **Deploy from a branch**，Branch 选 `main`、目录选 `/docs`，保存
2. 等待 1–2 分钟后，公开 URL 为：
   - 隐私政策（英文）：`https://javeetian.github.io/learningabook/privacy-policy.html`
   - 隐私政策（中文）：`https://javeetian.github.io/learningabook/privacy-policy-zh.html`
   - 用户协议（英文）：`https://javeetian.github.io/learningabook/terms-of-service.html`
   - 用户协议（中文）：`https://javeetian.github.io/learningabook/terms-of-service-zh.html`
3. Partner Center **属性 → 隐私策略**：应用默认离线但提供可选在线功能（翻译、插件市场、课堂中继），选“是，我的产品访问、收集或传输个人信息”并填入英文 URL：`https://javeetian.github.io/learningabook/privacy-policy.html`
4. 应用内「课堂 → 版权与合规」弹窗会打开上述 GitHub Pages 页面与 GitHub Issues 版权投诉入口；正式上线前请确认 Pages 已部署并可公开访问。
5. 正式对外运营前，请让法务复核用户协议、隐私政策与版权投诉流程（尤其涉及中国大陆 PIPL、儿童个人信息及 ICP/公安备案要求）；如有正式支持邮箱，可在协议/隐私政策“联系我们”中补充。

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
