# 📘 OCaml 电子书阅读器 · 详细实现步骤

**基于设计文档**：[design.md](design.md)
**最后更新**：2026-12-29

---

## 目录

- [当前实现状态（2026-12-16）](#当前实现状态2026-12-16)
- [零、开发环境搭建](#零开发环境搭建)
- [一、阶段一：核心骨架](#一阶段一核心骨架)
  - [1.1 初始化项目结构](#11-初始化项目结构)
  - [1.2 定义 PLUGIN 接口](#12-定义-plugin-接口)
  - [1.3 实现 Context 上下文](#13-实现-context-上下文)
  - [1.4 实现 EventBus 事件总线](#14-实现-eventbus-事件总线)
  - [1.5 实现内核 Kernel](#15-实现内核-kernel)
  - [1.6 实现存储层 Storage](#16-实现存储层-storage)
  - [1.7 实现 Reader 插件](#17-实现-reader-插件)
  - [1.8 实现 Notes 插件](#18-实现-notes-插件)
  - [1.9 实现 GUI 层](#19-实现-gui-层)
  - [1.10 实现主入口](#110-实现主入口)
  - [1.11 阶段一验证清单](#111-阶段一验证清单)
- [PDF 阅读器功能与静态功能插件规划（2026-12-22）](#pdf-阅读器功能与静态功能插件规划2026-12-22)
- [二、技术验证（PoC）](#二技术验证poc)
- [三、阶段二：动态加载](#三阶段二动态加载)
- [四、阶段三：插件市场与分发](#四阶段三插件市场与分发)
- [五、阶段四：课堂生态](#五阶段四课堂生态)

---

## 当前实现状态（2026-12-16）

> 主分支最新功能：Microsoft Store（MSIX）打包链路、划词 + 右键菜单（高亮/笔记/翻译）、点状下划线标记、稳定位置锚点、应用内离屏截图。

**总体结论**：阶段一的主线（打开 EPUB → 排版 → 阅读 → 翻页 → 目录跳转 → 保存进度）已经可运行；阅读区支持鼠标划词，选中后右键弹出“高亮/笔记/翻译/取消”菜单；已有高亮和从选区创建的笔记用点状下划线标记。阅读进度、笔记和高亮都锚定到 (章节, 字符偏移)，窗口缩放/改字号后仍对齐原文；笔记/高亮支持导出与导入 Markdown。笔记面板已改为 GUI 插件贡献点、核心阅读/搜索/缩略图服务不再作为可启停插件、格式插件已统一接入内核插件框架；外部插件系统阶段 1–4（进程外 JSON-RPC、声明式 UI/i18n/权限裁剪、Ed25519 签名与安全安装/市场、打包脚手架与开发热重载、原生 `.cmxs` SDK）与课堂模式阶段 1–3 及阶段 4（局域网课堂同步、跟随翻页、教师高亮浮层、课堂讨论、随堂测验、举手、课堂记录导出、课堂投票、连线/排序/数值题型、AI 助手示例插件、WebSocket 公网中继）与跨平台 TLS/HTTP 栈（ocaml-tls wss://、CA 信任策略、纯 OCaml HTTP 客户端、手动 HTTP 代理）已实现，详见 [plugin-system-plan.md](plugin-system-plan.md) 与 [classroom-plan.md](classroom-plan.md)。仍未完成的是插件操作系统级沙箱/公钥信任库/市场服务端托管、跨平台打包与 Microsoft Store 正式提交（TLS/HTTP 的 macOS/Linux 实机需在对应平台 CI 复验，自动读取系统代理/SOCKS 代理与 gzip 解压为可选后续；课堂长期公网运营与实时语音见 [classroom-production-plan.md](classroom-production-plan.md)，其中阶段 0 版权合规、阶段 1 运营骨架、阶段 2 实时语音 MVP、阶段 3 核心项（Opus/轻量 AEC/降噪/AGC/WSS 音频降级/端到端加密）与阶段 4 运维文档/语音压测/UI 状态显示已完成）。

### 已完成

| 模块 | 实现 |
|------|------|
| 构建与运行 | Windows 原生 exe 可编译运行；使用 GUI 子系统链接（`FLEXLINKFLAGS="-subsystem windows"`），从资源管理器/MSI/MSIX 启动不弹出控制台窗口；步骤见 [build-windows.md](build-windows.md) |
| Kernel | 插件接口、Context、EventBus、生命周期、请求/响应 |
| Storage | SQLite 表结构与 CRUD（书籍、高亮、笔记、书签、设置、进度）；书签表新增 `chapter_index` / `char_offset` 稳定锚点列（旧库自动 `ALTER TABLE` 迁移），提供 `get_bookmarks_for_book` / `delete_bookmark`；书籍 ID 使用 EPUB 文件内容 MD5（同一本书移动/复制到其他目录仍对应同一份笔记与进度），打开书籍时自动把旧版按路径 MD5 保存的书籍/高亮/笔记/书签/进度/锚点迁移并合并到内容哈希 ID |
| Reader | 格式无关的阅读核心：通过 `Book_format` 活动格式注册表按扩展名调用解析器（`Book_format.parse_file_any`，活动注册表由已启用的格式插件维护），维护阅读进度、封面与请求响应；EPUB 解包、OPF/NCX/NAV 目录、章节正文提取、封面图片及正文插图识别与提取（EPUB3 cover-image / EPUB2 meta cover / guide / 正文 img/image 标签，相对路径含 .. 规范化；封面 XHTML 位于目录首个章节之前或被跳过时，自动作为第一章前的一页显示，不改变章节索引与阅读锚点）、阅读进度恢复（EPUB 解析实现已迁至静态格式插件 `plugins/formats/epub`） |
| 格式插件 | 静态书籍格式插件机制：`Book_format` 定义统一文档模型、`PARSER` 接口与注册表，按扩展名选择解析器；当前已接入 `plugins/formats/epub`（`Epub_format` + `Epub_parser`，`.epub`）、`plugins/formats/mobi`（`Mobi_format` + `Mobi_parser`，`.mobi` / `.azw` / `.azw3` / `.kf8` / `.prc`）、`plugins/formats/fb2`（`Fb2_format` + `Fb2_parser`，`.fb2`）、`plugins/formats/rtf`（`Rtf_format` + `Rtf_parser`，`.rtf`）、`plugins/formats/html`（`Html_format` + `Html_parser`，`.html` / `.htm` / `.xhtml`）、`plugins/formats/md`（`Md_format` + `Md_parser`，`.md` / `.markdown` / `.mdown`）、`plugins/formats/txt`（`Txt_format` + `Txt_parser`，`.txt`）与 `plugins/formats/org`（`Org_format` + `Org_parser`，`.org`）八个静态格式插件；所有格式插件通过 `Format_plugin.Make_text` / `Format_plugin.Make_fixed` 适配为内核插件并在 `main.ml` 以 `Kernel.register` 统一注册（可启停并持久化，禁用后从 `Book_format` 活动注册表注销，文件过滤与解析自动排除），`Reader` 不再直接引用具体格式解析器；MOBI 插件支持 PalmDB/BOOKMOBI 容器、PalmDOC 无压缩与 LZ77、UTF-8/Windows-1252、EXTH 元数据与封面、MOBI 6 HTML 目录/导航链接分章、正文图片 `recindex` 提取，以及 KF8/AZW3 的 FDST 流表 + SKEL/DIV 索引重建 XHTML 与 NCX 目录/层级；FB2 插件支持 XML 编码识别（UTF-8 / UTF-16LE/BE / Windows-1251 / Windows-1252）、`title-info` 元数据与封面、嵌套 `section` 章节与目录层级、标题/段落/诗歌/题记/引用/表格/注释 body，以及 `<binary>` base64 内嵌封面与正文插图；RTF 插件支持分组/控制字、`\uN` Unicode（含代理对与 `\ucN` 跳过）、`\ansicpg`/字体字符集代码页（经系统代码页 API 转为 UTF-8，支持 GBK/CP936、CP1251 等）、`\info` 元数据（全 `?` 丢失时回退文件名）、`\sN`/`\outlinelevel` 标题样式分章、表格与 `\pict` JPEG/PNG（hex 或 `\binN`）图片提取；HTML 插件支持 BOM/`<meta charset>` 字符集检测（UTF-8/UTF-16/GBK/GB18030/Big5/Shift-JIS/CP1251/1252 等，经系统代码页 API 转 UTF-8）、`<title>` 与 `<meta name="author">` 元数据、`h1`–`h6` 标题分章与目录层级、段落/列表/引用/表格/实体、本地相对/绝对路径与 `data:` base64 图片提取；MD 插件支持 UTF-8/UTF-16LE/UTF-16BE、YAML front matter（title/author）、ATX/Setext 标题分章与目录层级、段落与中文软换行合并、有序/无序列表、引用、围栏代码块、分隔线、GFM 表格、行内代码/强调/删除线/链接/转义/实体、本地路径与 `data:` base64 图片及引用式图片定义；TXT 插件支持 UTF-8/UTF-16LE/BE 与 GBK/CP936、CP1251 等编码检测（Windows 代码页 API 转 UTF-8）、中文章节（第…章/节/回、第…卷/部/篇/集、序章/楔子/尾声/后记/番外等）与英文章节（Chapter/Part/Book/Volume/Prologue/Epilogue 等）识别、卷与章目录层级、空白行分段与中文软换行无空格合并、无标题文件按文件名单章；Org 插件支持 UTF-8/UTF-16LE/BE、`#+TITLE:`/`#+AUTHOR:` 元数据、`*` 多级标题生成章节与目录层级（清理 TODO/优先级/标签）、段落与中文软换行合并、列表（含复选框）、Org 表格、`#+BEGIN_SRC`/`EXAMPLE`/`VERSE`/`QUOTE`/`CENTER`/`COMMENT` 块、跳过 PROPERTIES/LOGBOOK 抽屉与 SCHEDULED/DEADLINE/CLOSED 计划行及注释、`[[target][description]]` 链接与本地 `file:` 图片显示；DRM 加密文件与 HUFF/CDIC 压缩返回明确错误；文件选择框按 `Book_format.supported_extensions` / `looks_like_supported` 过滤，界面文案为通用的“打开电子书”；固定版式架构与 PDFium 后端已接入：`Book_format` 新增 `fixed_document` / `FIXED_PARSER` / `register_fixed` / `parse_file_any`，`plugins/formats/pdf` 通过 `pdfium_stub.c` 动态加载 `pdfium.dll`（PDFium API）并将页面渲染为 PNG、提取 Title/Author 与多级书签目录、通过 `FPDFText_LoadPage/CountChars/GetText` 提取每页文本层到 `fixed_page_info.fp_text`（UTF-16LE 转 UTF-8、规范化换行），`pdf_format.ml` 注册 `.pdf`；新增 `plugins/formats/comic` 共用工具与 `plugins/formats/cbz`（camlzip 图片页）、`plugins/formats/cbr`（外部 7-Zip 解包 RAR 图片页）固定版式插件并在 `main.ml` 注册 `.cbz` / `.cbr`（自然排序、过滤隐藏文件/`__MACOSX`/非图片、按需读取图片、关闭清理临时目录）；Reader 支持按需渲染页面缓存、`get_document_kind` / `get_fixed_page_*` 请求及基于 `fixed_text_layout` 字符框的选区定位（`get_fixed_char_offset` / `get_fixed_range_rects`），Engine 新增 `render_fixed_page`（整页/适宽/原始/缩放比例及选区/高亮/笔记半透明叠加层）且 GUI 支持固定版式翻页、目录、状态栏、进度恢复以及 PDF 文本拖选、右键高亮/取消高亮/新建笔记/删除笔记与笔记栏持久化；后续格式按 [format-plugin-plan.md](format-plugin-plan.md) 新增格式库并以 `Format_plugin` 适配器注册到 Kernel 即可 |
| 排版引擎 | SDL_ttf 测量、CJK 宽度估算、中英混排换行、分页、Sdl_area 渲染；封面页等比缩放居中绘制封面图片；正文插图按段落流式排版（等比缩放、超宽/超高适配页面宽度高度、居中绘制；为整页插图预留两行高度，使图片与后续图注/说明保持同页，避免图注被单独挤到空白页）；段落内与文字混排的字符图片（如生僻字图）按行内小图随文字流排版，不单独占大块 |
| 主界面 | 菜单栏、两行紧凑工具栏（页边距一行、字间距/行间距/字号一行，字间距中文按字、英文按单词空格生效，窄窗口也能完整显示，默认隐藏；数值输入停止约 1 秒后自动整书重排，按回车或输入框失焦立即应用，避免输入多位数字途中同步重排阻塞下一次输入）、目录树（可折叠/跳转；展开/收起使用 -/+ 表示，折叠状态按原始条目索引保存，并按新目录布局刷新命中几何，避免折叠后再次点击错位到其它行）、阅读区、状态栏（默认隐藏）、字体选择、明暗主题、48 种界面语言 i18n（与翻译目标语言列表一致，默认跟随系统语言，设置 → 语言弹窗网格选择并持久化）、←/→ 翻页、PageUp/PageDown 切章、鼠标滚轮翻页、F5 显示/隐藏标签栏、F6 显示/隐藏工具栏、F7 显示/隐藏状态栏、F8 显示/隐藏目录栏、F9 显示/隐藏笔记栏、F10 显示/隐藏菜单栏、F11 全屏切换、F12 禅模式（等效于隐藏标题栏以及 F5–F10 的标签栏/工具栏/状态栏/目录栏/笔记栏/菜单栏，仅保留正文，再按 F12 恢复原视图与窗口尺寸）、窗口缩放跟随（拖动时只更新尺寸，停止后防抖执行一次全书重排与渲染，避免两次重排闪烁）；默认不显示目录栏、笔记栏、工具栏和状态栏，窗口按 A4 纸高宽比（297:210）计算书本内容区为 560×792（默认窗口 580×843；Windows 统一使用 30px 自绘标题栏时客户端为 580×873，书本内容区不变）；启动时自动恢复上次的窗口大小/位置、最大化或全屏状态、视图菜单各栏开关、左右栏宽度与上次阅读位置；独立“模式”菜单已移除；课堂入口统一由内置 Classroom 插件提供（「插件」菜单「课堂模式」、工具栏按钮与右侧课堂页签），可创建/加入局域网课堂（跟随教师翻页、教师高亮浮层、课堂讨论、随堂测验、测验统计），退出课堂恢复进入前的左右栏与右侧页签；菜单栏「视图」下拉按 F5–F12 顺序提供标签栏（F5）/ 工具栏（F6）/ 状态栏（F7）/ 目录栏（F8）/ 笔记栏（F9）/ 菜单栏（F10）/ 全屏（F11）/ 禅（F12）勾选项，所有下拉菜单项文字左对齐：切换时保持阅读区宽度/高度不变，通过增减窗口宽度/高度（并移动对应窗口边缘保持书内容屏幕位置不变）显示/隐藏对应栏，不触发全书重排；状态栏固定两行高度（超长以省略号截断），避免窗口变窄导致换行数变化而带动正文区高度变化；设置 → 字体... 弹窗支持搜索、按推荐/中文字体/常用西文分组、当前字体高亮标记与鼠标悬停实时预览（应用字体同时更新阅读区与状态栏）；帮助菜单提供使用帮助和关于弹窗，弹窗点击外部或按 Esc 关闭 |
| 笔记 UI | 右侧笔记栏默认显示（与正文之间的分隔线可左右拖动调宽，可在菜单「视图 → 笔记栏」显示/隐藏）；显示整本书的笔记/高亮卡片列表（按位置排序，卡片带页码、点击跳转，分页/宽度变化时列表不丢失）；笔记只关联到高亮/选区文字，通过右键菜单新建空白笔记并在卡片内多行编辑（回车换行，editor 高度随内容自适应，支持保存/取消），不再提供底部输入框/页面笔记入口；每个笔记/高亮卡片都有“-”/“+”折叠按钮（- 展开 / + 折叠）可收起正文只留标题行；写入 SQLite 并在重启后保留；翻页、换书、切换语言/主题时自动刷新；明暗主题分别着色 |
| 位置锚点 | 阅读进度、笔记和高亮都用 (章节索引, 章节内字节偏移) 持久化；同时保存具体页码与排版签名（书本内容区尺寸、上下左右边距、字号、字间距、行间距、字体）：启动恢复窗口/视图/排版参数后先按最终内容区重排，签名相同则精确回到上次页码，签名变化则按字符锚点重排到包含同一段文字的页；窗口缩放/改字号导致重新分页后仍回到同一段文字；旧笔记启动时一次性回填锚点 |
| 划词/高亮 | 阅读区鼠标按下/拖动/松开映射到字符偏移并实时绘制选区；右键松开时弹出菜单，按当前范围动态显示：第一项为“复制”（把当前范围文字写入系统剪贴板），已高亮为“取消高亮”、否则“高亮”；已有笔记为“删除笔记”、否则“新建笔记”；窗口缩放后卸载右键菜单缓存的背景/按钮纹理并在下次显示时重新生成，避免菜单背景透明消失；主题或语言切换后销毁并重建右键菜单，使其配色与文案同步更新（创建空白笔记并进入编辑；范围未高亮时不自动创建高亮，仅在已有高亮时关联该高亮）；执行高亮/新建或删除笔记、双击下划线定位卡片等操作时，若右侧笔记栏处于收起状态会自动展开；高亮写入 SQLite（带章节锚点）；从选区创建的笔记保存起止偏移；已有高亮/笔记用 1px 点状下划线标记（线段 2px/间隔 2px；高亮金色、笔记红色），重新分页后仍按原文位置渲染；页内容走 SDL 纹理缓存，选区/闪烁与高亮/笔记下划线都在叠加层：拖动划词、增删笔记或高亮时只重绘叠加层，避免整页重绘闪烁；同一页单击笔记/高亮卡片只更新闪烁层、不重建笔记栏，笔记列表重建时保留滚动位置；单击下划线保持普通划词选择，只有双击带下划线的文字区域才再次闪烁高亮原范围并在右栏定位对应笔记/高亮卡片（保持列表顺序、不置顶，必要时滚动到该卡片），双击后再右键也弹出同样的上下文菜单 |
| 界面细节 | 窗口标题改为 “Learning A Book”；工具栏、字体搜索、自定义主题、文件过滤等所有单行输入框改用自绘 `Input_field`（普通字体竖线光标，清晰可见，替代 Bogue TextInput 的小点光标；支持中文 IME 输入、点击定位光标、鼠标拖选高亮、Shift+方向键选择、选区替换/删除、Ctrl+A/C/X/V、清空回填与最大长度，光标自动闪烁；窗口缩放或切换侧栏后自动重绘工具栏输入框，避免纹理重建导致输入框消失）；笔记多行编辑器（`Note_editor`）同样支持光标闪烁、鼠标点击定位与跨软换行拖选高亮、Shift+方向键扩展选区、选区替换/删除、Ctrl+A/C/X/V 与多行粘贴（自动规范化换行），选区删除后高度自适应并保持编辑草稿；主题支持亮色 / 暗色 / 纸色（泛黄实体书纸色：暖米黄页面、深棕文字与侧栏/工具栏/弹窗统一暖色配色）/ 深海蓝 / 森林绿（系统内置深色主题，不可删除）/ 多个具名自定义主题（弹窗填写名称与页面背景、文字、侧栏/界面背景、强调色 #RRGGBB，带实时色块预览与格式校验；自定义主题会以名称出现在主题菜单中可直接切换，同名保存更新、新名称另存，可在「删除自定义主题...」中删除，默认主题不可删除；自定义主题弹窗带实时效果预览样片，点击色块可从色盘选色；自定义主题同时保存为数据目录 themes/*.json 本地文件，并可通过「导入...」从本地选择 JSON 主题文件导入；全部配色与选中项持久化到设置）；主题菜单勾选当前项，运行时切换同步覆盖 Windows 标题栏、菜单栏/下拉菜单、工具栏、目录栏、笔记栏、状态栏（Windows 统一使用自绘主题色标题栏，含应用图标、标题与最小化/最大化/关闭按钮、拖动与边缘缩放，并随主题实时更新）；语言切换位于「设置 → 语言...」，打开网格弹窗列出全部 48 种语言的本族语名称并点击切换 |
| 调试能力 | Ctrl+F12 或 `EBOOK_SNAPSHOT_FILE`/`EBOOK_SNAPSHOT_MS` 用 Bogue 离屏渲染把完整 UI 保存为 PNG（Ctrl+F12 默认保存到数据目录 `snapshot.png`，避免 MSIX 当前目录只读导致失败）；不依赖桌面截图，锁屏时已验证仍可导出 |
| 全文搜索（1.1.2.0） | 静态功能插件 `plugins/features/search` 注册为 `Search`，通过 Reader `get_chapter_texts` 缓存文本并做大小写不敏感子串搜索（请求 `search:<hex_query>`）；左栏顶部搜索输入框 + 结果计数 + 上一个/下一个按钮，结果行显示页码与截断摘要，当前项高亮；Ctrl+F 打开搜索并自动展开左栏，F3 / Shift+F3 上下切换，Enter 跳转首个/下一个，点击结果跳页并闪烁高亮原文；清空输入恢复目录；流式书籍按章节锚点映射页码，PDF 按页索引与 `fp_text` 偏移映射；最多返回前 200 条并显示匹配总数 |
| 页面缩略图侧栏（1.1.2.0） | 静态功能插件 `plugins/features/thumbnails` 注册为 `Thumbnails`；固定版式书籍（PDF/CBZ/CBR）左栏顶部「目录 / 缩略图」页签，Bogue `Long_list` 按可见区域懒加载（每项首次显示才请求渲染），当前页高亮并自动滚动跟随，点击缩略图跳页，PDF 缩略图跟随主题着色 |
| PDF 链接跳转（1.1.2.0） | PDFium 后端读取链接注释（内部 Goto / 外部 URI）并归一化矩形，Reader `get_fixed_page_links:<page>` 输出 JSON；GUI 页级缓存，选择/手形工具单击链接（未拖动）时内部链接跳页、外部 URL 用系统默认程序打开；拖动划词/平移不误触发，支持旋转与连续滚动 |
| PDF 双页并排（1.1.2.0） | 按 2 页一组并排显示（支持旋转/缩放/适合页面/适合宽度/手形平移/滚轮滚动），两页均可划词、右键高亮/笔记、点击链接并绘制叠加层，翻页跨 2 页，状态栏显示页码范围；通过 PDF 工具栏「连续滚动 / 双页」切换按钮切换单页/连续滚动/双页并排（仅 PDF 工具栏对 EPUB 等文本格式不显示），状态按书持久化 |
| 软件亮度（1.1.2.0） | 文本书籍工具栏与 PDF 工具栏第二行均提供亮度滑块（0–100%，默认 100%），右侧显示百分比；通过最上层且禁用焦点的全屏半透明黑色遮罩调暗整个应用显示（不修改系统亮度、不拦截鼠标点击），数值实时生效并持久化到设置 `brightness`，启动时恢复；0% 保留约 18% 可视度避免全黑无法操作 |
| 高亮样式与导出（1.1.2.0） | 右键菜单 6 色色板与背景/下划线/删除线样式，支持新建/修改已有高亮外观；色块行末提供「...」按钮，背景始终显示单独保存的自定义颜色（默认黄色，不随预设色块或色盘网格选色变化）：单击把自定义颜色应用到选区（新建）或已有高亮（改色），双击打开完整色盘弹窗（10×6 配色网格单击先选中并高亮边框/更新预览与输入框，点击「应用」后才关闭并生效（取消/Esc/点外部关闭不生效），或输入 #RRGGBB 自定义颜色并实时预览）；色盘弹窗/色块/...应用的当前高亮颜色自动记住并保存（`highlight_color`），之后「高亮」、样式按钮或单击「...」新建的高亮以及拖动划词时的选区预览（文本页与 PDF 固定页/连续/双页叠加层）都沿用当前颜色；只有色盘弹窗中通过自定义颜色输入框（#RRGGBB）应用的颜色才更新并单独保存自定义颜色（`custom_highlight_color`，启动恢复，同时更新当前颜色），右键 6 个预设色块与色盘网格色块都不会改变自定义颜色，下次打开色盘弹窗时初始颜色/自定义颜色输入框保留上次自定义颜色；文本页与 PDF 固定页/连续/双页均按颜色与样式绘制，笔记卡片显示颜色色块；`插件 → 导出笔记/高亮为 MD...` 导出全部高亮与笔记到书籍同目录 `<书名>.notes.md`（回退数据目录 `exports/`），每个条目带隐藏 HTML 注释锚点 `<!-- lab-anchor kind=... page=... ch=... s=... e=... color=... style=... -->` 记录稳定章节/页偏移与高亮外观；区域批注条目标题为「区域批注」并在锚点中额外写入 `region=x0,y0,x1,y1`（归一化坐标）与 `color=#RRGGBB` |
| 笔记导入（1.1.2.0） | `插件 → 导入笔记/高亮...` 打开笔记文件选择框（`.md` / `.markdown` / `.txt`，默认定位到当前书籍目录），`Notes_import` 纯模块解析导出文件：优先验证锚点指向的原文并恢复精确 (章节/页索引, 字节偏移)、颜色与样式（文本页与 PDF/CBZ/CBR 固定页文本均支持）；旧文件或无锚点/锚点失效时按引用原文精确搜索，再忽略空白差异搜索并按导出页码提示消歧；无引用的页级笔记按页码锚定到页首；重复高亮/笔记自动跳过，引用了已有高亮范围的笔记自动关联；区域批注锚点（`region=` 与 `color=`）在固定版式书籍中按页索引与归一化矩形原样恢复为区域笔记并保留颜色，重复跳过，非固定版式或无效页/矩形计入“未定位原文”；导入不完整的条目计入“未定位原文”，完成后弹窗显示新增/重复/未定位数量并刷新阅读区与笔记栏 |
| 加密 PDF（1.1.2.0） | PDFium `FPDF_LoadDocument(path, password)` 支持密码打开；Reader 提供试开校验与密码传递请求；GUI 在打开或启动恢复加密 PDF 时弹出密码框，错误提示重试，验证通过后才打开；本次会话内存缓存已验证密码，不写磁盘 |
| 文档属性与页面导出（1.1.2.0） | `文件 → 文档属性...` 显示标题/作者/格式/页数/大小/路径；`导出当前页图片...` 导出固定页原图；`导出当前页文本...` 导出当前页文本为 `.txt`；均默认保存到书籍同目录并回退数据目录 `exports/` |
| PDF 导出与系统打印（1.1.2.0） | `文件 → 导出笔记/高亮为 PDF...` 将全书高亮与笔记排版为 PDF（保留高亮颜色、自动分页、页码、中英文标题/作者/导出时间，使用 SDL_ttf 渲染 + FlateDecode 压缩，默认保存到书籍同目录；区域批注显示「区域批注」标题、按归一化坐标与颜色绘制的小页面示意图以及区域坐标/颜色文字）；`文件 → 打印笔记/高亮...` 复用同一套 `Pdf_export.render_notes_pages` 排版分页，将每页 RGB 像素保存为临时 BMP 后通过 `print_bitmap_files`（`win_print_stub.c`）在一个原生打印对话框/打印任务中逐页输出（每页独立 90% 等比居中）；`文件 → 打印页面...`（`Ctrl+P`）调用 `PrintDlgExW` 原生打印对话框，支持全部页面、当前页面（`PD_CURRENTPAGE`）或页码范围（`PD_PAGENUMS` + `lpPageRanges`，原生页码范围输入），通过 `caml_print_pages_with` 的 OCaml 回调逐页按需生成临时 BMP：文本页按当前排版/主题/高亮/笔记离屏渲染后通过两次离屏快照确保正文与叠加层都完整后截取阅读区，固定版式输出 2000×2800 高清页，每页经 GDI `StretchBlt` 等比居中打印后立即删除临时文件，结束后恢复原页码与选区状态；非 Windows 提供编译期空实现 |
| 区域框选批注（1.1.2.0） | 固定版式（PDF/CBZ/CBR）工具栏新增「框选」工具（`B` 切换，PDF 工具状态持久化），在页面上拖拽矩形框选区域后弹出操作弹窗：添加区域笔记、翻译区域文本、重新选择颜色（与文字高亮一致的 6 个预设色块 + 末尾「...」自定义色按钮：单击应用自定义颜色，双击打开色盘弹窗选择（色盘内点击色块先选中并高亮，点「应用」后才关闭并同步更新自定义色块背景与保存的自定义颜色））或删除已有区域标注；点击/右键已有区域弹出相同操作。框选工具下已有区域四角显示手柄，拖动区域内部可移动、拖动边角/边可缩放（限制在页面内并保持最小尺寸），松开即写回 SQLite；操作弹窗修改颜色立即更新已有区域并刷新页面叠加层/笔记卡片。区域笔记复用 `notes` 表新增 `region_x0/region_y0/region_x1/region_y1/region_color` 列（旧库 `ensure_column` 自动迁移，另提供 `update_note_region` / `update_note_region_color`），笔记栏显示同色区域卡片（标题含“区域批注”，可多行编辑/删除/保存），顶部提供「全部 / 高亮 / 笔记 / 区域批注」筛选；区域框在单页、连续滚动、双页并排模式按归一化未旋转页面坐标与旋转角绘制（`Engine.Fo_region` 半透明填充+实线边框+四角手柄），颜色按区域自身保存的颜色（缺省回退当前高亮颜色）；区域批注导出 Markdown 锚点额外记录 `region=` 坐标与颜色、导入 Markdown 原样恢复，导出/打印 PDF 显示小页面示意图、坐标与颜色；翻译区域文本通过 Reader `get_fixed_region_text` 按字符框中心提取 PDF 文本层并复用在线翻译（保存为区域笔记，已有区域时追加译文），图片/扫描页无文本层时提示不支持；固定版式工具栏现对 CBZ/CBR 也自动显示（连续滚动/双页仅 PDF），支持选择/手形/框选/缩放/旋转/适合页面/适合宽度及 `H`/`V`/`B`/`R`/Ctrl+滚轮快捷键 |
| 图形标注（手写/箭头/矩形/图章）（1.1.2.0） | 固定版式 PDF/CBZ/CBR 工具栏新增「画笔 / 箭头 / 矩形 / 图章」工具（快捷键 P / A / U / S，工具状态随 `pdf_view_*` 持久化）：画笔拖拽绘制自由手写笔迹（按最小位移采样点，单点绘制圆点），箭头/矩形拖拽绘制（箭头带箭头头部，矩形描边）；图章工具点击页面弹出图章选择弹窗，提供预设图章（★ / 重要 / 已阅 / ? / ! / OK / ▲ / ●）与自定义文字输入（最多 16 字），图章带半透明边框并按页面缩放。在标注工具或选择工具下：拖动已有图形移动、拖动四角手柄缩放（笔迹按包围盒线性变换、箭头端点随包围盒缩放、矩形缩放、图章按大小比例缩放并保持中心）、右键图形弹出操作弹窗可更改 6 种预设颜色或删除标注，选中后按 Delete 键也可删除；文本选择工具点击空白区域仍正常划词，手形平移/框选/旋转/双页/连续滚动互不冲突。图形数据保存到 SQLite `annotations` 表（book_id、page_index、kind、color、width、data JSON），支持笔迹点列/箭头端点/矩形坐标/图章中心文字大小；单页、连续滚动、双页并排与旋转视图均按归一化页面坐标渲染，重启后自动恢复；窗口较窄时工具栏自动换行仍完整显示新工具 |
| 性能与稳定性（1.1.2.0） | ① PDF 文本层懒加载：`Book_format.fixed_document` 新增 `fd_page_text` 按页读取回调，PDFium 后端 `page_info` 打开时只读取页面尺寸/标签不再抽取全书文本，`page_text` 按需提取；Reader 增加按页文本 LRU 缓存（最多 64 页，随标签页缓存保存），`get_page_text` / 文本选区 / 区域翻译 / 导出页文本按需取当前页，搜索/导入 Markdown 时才按需加载全文；GUI 打开固定版式不再调用 `get_chapter_texts`，仅在刷新当前页高亮/笔记与书签摘要时惰性读取当前页文本（应用日志输出 `lazy_text=1` 与每页文本惰性加载耗时）。② 相邻页预渲染：单页模式下当前页显示完成后延迟约 120ms 预取前后相邻页到 Reader 页面图片 LRU 缓存（同主题/缩放/旋转/窗口尺寸，通过 token 防抖避免重复/过期预取），翻页直接命中缓存；连续滚动/双页模式自动取消。③ 高倍缩放高清渲染与提速：按页面实际显示逻辑尺寸乘以 Bogue 渲染目标像素比（`dpi_xscale`，未缩放时为 1，纹理与画布像素 1:1，避免 2 倍超采样带来的额外编解码与软件缩放开销）计算渲染像素包围盒，高倍缩放时自动增大请求尺寸；PDFium/Reader 上限提高到 8192×8192，单页限制 24M 像素（极限缩放复用最高档缓存）；单页与连续滚动/双页并排模式均支持小幅放大（请求尺寸不超过已有图片 1.5 倍）直接复用旧图缩放预览，连续/双页按页记录最近实际渲染图，高清渲染延迟约 250ms 合并连续缩放操作，缩放时先缩放旧图即时反馈，缩小始终复用旧图不重新渲染，放大模式暂停相邻页预取，改善大 PDF 新页首次放大/缩小卡顿；PDF 页面 PNG 改用 zlib 原生 level 1 + Up 过滤快速编码（替代 stb_image_write 慢速编码，2539×3286 单页编码由 ~0.93s 降至 ~0.2s），Engine 直接读 PNG IHDR 获取尺寸避免首次显示时重复整张解码，并按画布可见区域裁剪源/目标矩形绘制缩放后的超大页面纹理，避免软件渲染搬运大量屏幕外像素。④ 自动化回归测试：新增 `tests/test_core.ml`（`./tools/run-tests.sh`，覆盖 SQLite 书签/高亮/笔记/区域批注/图形标注/翻译历史 CRUD、Markdown 导入解析、翻译语言映射与配置校验、PDF 文本层惰性读取、笔记导出 PDF 渲染）与 `tests/ui_regression.py`（Windows GUI 冒烟：TXT 选区翻译/书签快捷键、PDF 区域框选与画笔/箭头/矩形/图章绘制） |
| GUI 模块化（1.1.2.0） | `gui/main_window.ml` 由 16000 余行拆分为多模块：`runtime_state.ml`（引擎/内核/数据库与笔记/区域共享状态）、`fixed_layout.ml`（固定版式视图状态、几何、缩放渲染请求与平滑调度）、`drawing_annotations.ml`（图形标注几何/JSON/命中测试/叠加层）、`ui_colors.ml`（颜色工具/色盘/高亮颜色常量）、`ui_theme.ml`（主题界面色）、`ui_theme_files.ml`（自定义主题文件）、`ui_dialogs.ml`（模态弹窗与通用对话框）、`theme_dialog.ml`（自定义主题编辑/管理）、`ui_fallback_text.ml`（多语言后备字体/CJK 换行）、`translate_ui.ml`（翻译完整 UI）、`export_ui.ml`（导出/导入/打印/文档属性）、`font_dialog.ml`（字体列表与选择弹窗）、`pdf_view_ops.ml`（PDF 缩放/旋转/连续/双页视图操作）、`notes_panel.ml`（右侧笔记/高亮/区域面板）、`region_drawing_ui.ml`（区域框选与图形标注弹窗）、`left_panel.ml`（左侧栏目录/缩略图/全文搜索/书签面板与书签管理）、`annotation_model.ml`（高亮颜色状态、高亮/笔记/区域叠加层、固定页范围矩形与链接缓存、范围查找）、`fixed_page_render.ml`（固定版式单页/连续/双页渲染、流式页渲染、选区/下划线/闪烁图层刷新）、`selection_menu.ml`（右键选区菜单、高亮色板/样式、复制/翻译/笔记入口及弹出定位）、`path_utils.ml`（路径规范化/比较）、`tabs_model.ml`（多标签记录、持久化、窗口存在/合并请求辅助）、`tabs_controller.ml`（标签栏构建、点击切换、拖动重排、影子窗口与跨窗口合并/拆分）、`status_navigation.ml`（状态栏刷新、上一页/下一页、章节跳转）、`reader_geometry.ml`（阅读区坐标/文本偏移/固定页链接命中/下划线点击/节流重绘）、`reader_interaction.ml`（手形/选区/区域/图形拖拽状态与启动辅助）、`reader_events.ml`（阅读区鼠标按下/拖动/释放、右键/双击/滚轮与工具事件安装）、`pdf_password_dialog.ml`（PDF 密码输入与重试弹窗）、`recent_files.ml`（最近文件读写/去重/显示标签）、`page_anchor.ml`（页码↔章节偏移锚点、封面识别、阅读位置持久化与排版签名）、`selection_model.ml`（选区状态/范围/高亮闪烁叠加/选中文本）、`window_commands.ml`（打开书籍/标签切换/关闭标签/保存图片与打印/新建窗口/菜单回调/GUI 插件上下文初始化）、`window_geometry.ml`（Bogue 逻辑像素与 SDL 窗口像素换算、屏幕位置可见性检查、精确设置窗口大小位置）、`app_layout_runtime.ml`（菜单/工具栏刷新、离屏快照、窗口图标、排版参数加载/延迟应用）、`document_session.ml`（书籍 ID/句柄、流式全书排版与缓存、固定版式文本层懒加载、高亮/笔记/书签缓存刷新、封面信息与完整重排入口）、`window_view_controller.ml`（窗口尺寸布局应用、视图开关/全屏/禅模式、窗口状态持久化与恢复、分隔线拖拽调整侧栏宽度）、`layout_builder.ml`（菜单/工具栏/标签栏/左右侧栏/阅读区/状态栏/标题栏构建与初始布局）、`app_chrome.ml`（外部链接、图标查找、自绘标题栏主题、软件亮度遮罩、菜单左对齐）、`document_actions.ml`（高亮/笔记增删、主题切换、surface 保存 BMP）、`app_shortcuts.ml`（应用快捷键绑定）、`app_startup.ml`（启动初始化、启动标签/加密 PDF 处理、主循环与退出清理）、`gui_plugin_intf.ml` / `gui_plugin_registry.ml`（GUI 功能插件接口与注册表）、`reading_progress_plugin.ml`（内置 GUI 插件：阅读进度与本次会话统计）、`document_tools_plugin.ml`（内置 GUI 插件：导入/导出/打印/文档属性，贡献到“插件”菜单）、`plugin_manager_dialog.ml`（GUI 插件管理弹窗：列出/启停插件并刷新界面）、`language_dialog.ml`（48 种界面语言网格选择弹窗）、`locale.ml`（按语言代码动态加载 JSON、原生语言名、兼容旧版 zh 设置）；跨模块依赖通过宿主回调记录注入或共享 ref，避免模块反向依赖主窗口，行为保持不变；`main_window.ml` 降至约 265 行 |
| GUI 功能插件接口（1.1.2.0） | 新增 `gui/gui_plugin_intf.ml` 与 `gui/gui_plugin_registry.ml`：定义 `GUI_PLUGIN` 模块签名与 `gui_context`（状态查询、弹窗/跳页/刷新 UI、Reader 请求、设置读写、新标签打开书籍）、菜单贡献（`Menu_file/Menu_view/Menu_settings/Menu_tools/Menu_help`，带 id/排序/启用条件，`Menu_tools` 在有条目时自动创建“工具”菜单（位于“帮助”之前，避免右缘下拉被裁剪））、工具栏贡献（可见/激活条件与动作）、生命周期钩子（加载/卸载/开书/关书/翻页/主题/语言/选区/退出）及插件间 `handle_request`；注册表支持注册/注销/启停、上下文初始化与事件派发、异常隔离、贡献点排序过滤与请求转发，提供 `Defaults` 默认空实现；主窗口初始化插件上下文并在打开/关闭书籍、翻页、切主题/语言、选区变化与退出时派发事件，菜单栏与工具栏自动合并插件贡献；`main.ml` 注册内置 GUI 插件 `gui/reading_progress_plugin.ml`（ReadingProgress：阅读进度与本次会话统计，向“工具”菜单与工具栏贡献入口，响应开书/关书/翻页/主题/语言/选区事件，支持 `reading_progress:summary/percent/visited` 插件间请求，展示书籍/页码/百分比/已读页数/会话时长/选中字符数/主题/语言）；核心测试新增 22 项注册表贡献/钩子/启停/请求断言与 22 项内置 ReadingProgress 插件断言；接口新增可选 `description_key`（插件说明接入 i18n）与 `sidebar_widget : gui_context -> Bogue.Layout.t option`（GUI 插件可贡献“插件”页签侧栏布局），注册表新增 `list_plugins_detailed` 与 `resolved_sidebar_widgets`（异常隔离、启停过滤）；新增可选 `name_key` 与重写的插件说明/名称解析（`Locale.has_key` + `Locale.tr`，缺失时回退原始元数据），并新增 `right_sidebar_widget` 贡献点及 `resolved_right_sidebar_widget`；内置 `notes_panel_plugin.ml`（NotesPanel）通过该贡献点提供右侧原生笔记/高亮编辑面板（不再由 Layout_builder 直接构造），禁用后笔记栏替换为空布局、启用后恢复；插件管理对第三方内核插件按 `plugin.kernel.<lowername>.name/.desc` 约定读取本地化元数据，内置插件说明、`plugin.core` 标记与 NotesPanel 名称/说明均接入 48 种语言；新增快捷键贡献点 `shortcuts : gui_context -> shortcut_item list`（支持 key/ctrl/shift、visible/enabled 条件与动作），`App_shortcuts` 统一注册并在调用时检查插件是否仍启用、捕获异常；新增 `selection_menu_sections : gui_context -> Bogue.Layout.t list` 右键菜单贡献点及注册表 `resolved_selection_menu_sections`（禁用插件自动移除其菜单片段，插件切换时重置右键菜单缓存）；`selection_menu_sections` 改为有序槽位 `(int * Bogue.Layout.t) list`，注册表按槽位与插件注册顺序排序；核心仅保留「复制」(槽位 0)，笔记面板插件贡献高亮/笔记/色板/样式区(10–60)，新增内置 `translate_plugin.ml`（Translation：右键菜单「翻译」槽位 100 + 设置菜单中的「翻译设置...」「翻译历史...」入口，原硬编码的右键翻译与设置菜单翻译项已移除），演示插件自带右键入口与设置界面贡献；帮助弹窗改为结构化项目符号排版：按分号/句号/过长逗号拆分子项、独立圆点颜色、换行缩进、自动补齐/清理拆分后不配对括号 |
| 插件 UI 贡献点接入（1.1.2.0） | 新增 `kernel/plugin_ui_hooks.ml`（GUI 注入的插件动作钩子：导出笔记 Markdown/PDF、信息弹窗），内核插件无需反向依赖 GUI 即可触发宿主操作；`window_commands.ml` 将 `Kernel.collect_menu_items` 合并进“工具”菜单、将 `Kernel.collect_toolbar_buttons` 合并进工具栏，执行插件动作后统一刷新菜单/工具栏/目录/状态栏/笔记并捕获异常；左栏新增“插件”页签 `Left_tab_plugins`（仅当 Kernel 插件有 `sidebar_widget` 贡献时显示），通过 `h_plugin_sidebar_widgets` 宿主回调调用 `Kernel.collect_sidebar_widgets` 并按插件名称分区渲染；Notes 插件实现真实侧栏（当前书籍笔记数量与内容摘要列表）；Reader 插件实现真实侧栏（书名、格式、页码、选中字符数）；由于原生菜单与工具栏已提供笔记/高亮/书签/导出功能，Notes/Reader 的 `toolbar_buttons` / `menu_items` 返回空以免在“工具”菜单和工具栏出现重复入口（菜单/工具栏桥接逻辑仍对第三方内核插件生效，并由核心测试覆盖）；新增「设置 → 插件...」插件管理弹窗 `plugin_manager_dialog.ml`，列出 `Gui_plugin_registry.list_plugins` 的插件名称/版本/说明/启用状态，点击切换启停并刷新菜单与工具栏（内置插件被禁用后可由设置中的入口重新启用）；`sidebar.plugins` 已加入全部 48 种语言 i18n；核心测试新增 9 项内核插件 UI 收集与钩子断言；新增内置 GUI 插件 `document_tools_plugin.ml`（DocumentTools：导入笔记、导出笔记 MD/PDF、导出当前页图片/文本、打印页面/笔记、文档属性），把这些入口从「文件」菜单迁移到插件菜单，文件菜单仅保留打开/新窗口打开/最近文件/关闭；`Menu_tools` 菜单标题改为“插件/Plugins”（`menu.tools` 已更新全部 48 种语言）；左栏“插件”页签同时合并 GUI 插件与 Kernel 插件的侧栏贡献；内置 ReadingProgress 插件新增侧栏（书名/页码/进度/已读页数/会话时长/选中字符数/主题/语言）并本地化说明；`Plugin_ui_hooks.tr` 注入 `Locale.tr` 使 Kernel 插件侧栏文案可多语言；`Kernel.list_plugins` + 插件管理弹窗列出 GUI 与 Kernel 插件并可启停，启停状态持久化到 settings（`plugin.gui.<name>` / `plugin.kernel.<name>`，启动时 `main.ml` 恢复）；内置 GUI/Kernel 插件说明均接入 48 种语言；禁用 Notes 内核插件后笔记/高亮缓存清空、阅读区高亮与笔记栏内容隐藏且禁止新增高亮/笔记，禁用 Thumbnails 后缩略图页签隐藏，Reader 核心插件在插件管理中标记 `(core)` 不可关闭；Search 内核插件禁用时隐藏顶部搜索菜单、Ctrl+F/F3 搜索快捷键无操作、活动搜索自动退出并恢复目录栏；Thumbnails 禁用时隐藏缩略图页签；Reader 标记为核心插件不允许关闭；笔记/高亮 UI 整合到内置 GUI 插件 `notes_panel_plugin.ml`（NotesPanel）通过接口贡献：右侧编辑面板（`right_sidebar_widget`）、阅读区右键菜单高亮/笔记/色板/样式区（新增 `selection_menu_sections` 贡献点）、插件页签摘要（`sidebar_widget`）；禁用该插件时右键菜单自动移除高亮/新建/删除笔记与色板样式区（仅保留复制/翻译）、右侧笔记栏自动收起、F9 无效、「视图」菜单移除“笔记栏 F9”、现有高亮/笔记叠加层隐藏且禁止新增；重新启用后恢复。原 Kernel Notes 占位插件不再静态注册，笔记功能统一由 GUI 插件开关控制 |
| 多国语言界面（1.1.2.0） | `Locale` 改为字符串语言代码（`zh-CN`/`zh-TW`/`en`/`ja` 等，与翻译目标语言 48 种一致）：`assets/i18n/<code>.json` 按文件名动态加载，缺失键回退英文；`Locale.native_language_name` 提供各语言本族语名称；`main.ml` 在未保存语言偏好时默认使用系统语言（`Translate.system_target_lang`，不支持的地区回退英文），保存的旧版 `zh` 自动归一化为 `zh-CN`；菜单「设置 → 语言...」改为打开 `language_dialog.ml` 网格弹窗（4 列、本族语名称、当前语言高亮、点击即切换并刷新菜单/工具栏/标签栏/状态栏/目录栏/笔记栏并持久化）；按界面语言选择 UI 字体（中文默认 CJK 字体、日文 Yu Gothic/msyh、韩文 Malgun、其余语言优先 Arial Unicode MS，后备 Tahoma/Leelawadee/Nirmala/Segoe UI）避免非拉丁文字显示方框；新增全部 46 个语言翻译 JSON（共 48 种语言，每份 438 个键，保留 `%d`/`%s` 占位符与换行/项目符号），翻译功能中的语言名称在多语言界面下显示本族语名称；核心测试校验 48 种语言文件存在、键完整、占位符一致与语言别名归一化；新增 RTL 文本可视化（阿拉伯文/波斯文按上下文映射 Arabic Presentation Forms 并重排 RTL/LTR 片段、希伯来文反序，`Locale.tr` 对 RTL 界面自动应用，`display_text`/`display_current` 用于语言名称、翻译结果与多占位符状态栏文本，避免 Bogue/SDL_ttf 传统渲染接口出现反向/断字）；`wrapped_fallback_label_rooms` 翻译原文/译文按当前方向显示；i18n 增加插件侧栏/说明/内核插件说明等键（当前共 438 键/语言），核心测试新增占位符顺序、换行符与项目符号一致性校验；Engine 文本页渲染对含 RTL 字符的行使用带逻辑→视觉字节映射的预塑形重排（`Locale.rtl_visualize_with_map`），选择/高亮/下划线几何通过映射对齐视觉文本，阿拉伯/波斯/希伯来书页正文也可正常连写显示 |
| 插件架构优化（1.1.2.0） | 核心功能不再做成插件：`Kernel.register_core` 注册 Reader / Search / Thumbnails 为核心服务（参与生命周期与 `Kernel.request`，但不出现在插件列表、不可禁用、不参与插件 UI 收集）；内核插件 `set_enabled` 禁用时调用 `on_unload`；GUI 插件元数据新增 `core` 标记，注册表统一提供 `load_enabled_states` / `set_enabled_persistent`，插件管理弹窗不再硬编码插件名，笔记插件 id 统一为 `Gui_plugin_intf.notes_ui_plugin_id`；右键菜单新增 `selection_menu_context` 与声明式 `selection_menu_items`（label/visible/enabled/action 均接收上下文，插件无需访问宿主全局 ref），`selection_menu_sections` 改为接收上下文并保留给色板等复杂布局，菜单每次右键重新构建（Translation 插件改用声明式菜单项，NotesPanel 用上下文生成动态标签）；快捷键表包含所有插件声明、调用时动态检查启用/可见状态，工具栏插件按钮 active 状态在翻页/选书/主题/选区事件后通过注册表 `on_event` 重新评估并按需重建工具栏；右侧栏支持多提供者 `right_sidebar_tabs` 与 `Right_sidebar` 宿主（多页签时自动显示页签栏，单提供者保持原布局）；菜单插件项支持与内置项按 order 混排（Settings 内置 Font=10、Language=40、Plugins=50，Translation 设置/历史=20/30 精确插入）；核心测试 517 项通过 |
| 插件收尾清理与格式插件统一（1.1.2.0） | 清理死代码：删除未注册的 `plugins/notes`（`notes.ml`/`dune`）与空占位 `plugins/quiz`，移除 `main/dune` 的 `notes` 库、动态加载器 `loader/notes_dyn.ml` 及 `plugins_dist`/`tools/install_plugins.sh` 的 notes 包装引用；`Plugin_intf.PLUGIN_INFO` 统一新增可选 `name_key`/`description_key`，Reader/Search/Thumbnails 与测试内核插件元数据同步补齐，`Kernel.list_plugins_detailed` 返回统一元数据（插件管理弹窗不再按名称拼接 i18n 键）；新增 `kernel/format_plugin.ml`（`Format_plugin.Make_text` / `Format_plugin.Make_fixed`）把 `Book_format.PARSER` / `FIXED_PARSER` 适配为内核插件：统一注册、元数据、启停持久化（`plugin.kernel.<FORMAT>`）、生命周期（启用 `on_load` 注册解析器、禁用 `on_unload` 注销）与请求（`extensions` / `kind`），`main.ml` 不再直接调用 `Book_format.register`/`register_fixed`，11 个格式通过 `Kernel.register` 注册并出现在插件管理弹窗（可启停；禁用后文件对话框过滤、`looks_like_supported` 与解析自动排除该格式）；`Kernel.load_enabled_states` 在启用→禁用时调用 `on_unload`、禁用→启用时调用 `on_load`，避免恢复禁用状态后解析器残留；`Book_format` 新增 `unregister`、`format_kind`/`format_info` 与 `list_formats` 活动格式内省；插件管理弹窗支持元数据本地化并把列表改为可滚动区域（多格式插件不再超出窗口）；i18n 新增 `plugin.format.text.desc` / `plugin.format.fixed.desc`（48 种语言，共 438 键）；核心测试新增格式插件统一测试（544 项通过）；同步更新 `docs/format-plugin-plan.md` 注册说明 |
| 菜单结构调整（1.1.2.0） | 恢复“工具”菜单命名：原 `menu.tools` 在插件化时被改为“插件/Plugins”，现恢复为 48 种语言的“工具/Tools”译名，继续承载插件工具入口（ReadingProgress 阅读进度、DocumentTools 文档工具等）；新增顶部独立“插件”菜单（标题复用 `sidebar.plugins`），把原「设置 → 插件...」入口移入并改名为「内置...」（`menu.builtin_plugins`，48 种语言，共 438 键；点击打开内置插件管理弹窗，列出 GUI 功能插件与各格式插件并可启停）；设置菜单仅保留字体、翻译设置/历史（插件贡献）与语言入口；`Gui_plugin_intf.menu_section` 新增 `Menu_plugins` 贡献点，支持第三方插件向“插件”菜单添加条目（按 order 与“内置...”混排） |
| 文件对话框磁盘选择（1.2.0.0） | Windows 文件对话框新增「磁盘 / Drives」入口（`gui/win_drives_stub.c` 用 `GetLogicalDrives` / `GetDriveTypeW` 枚举可用盘符，支持本地/可移动/网络/内存盘）；磁盘视图列出 `C:\`、`E:\` 等盘符，点击进入对应根目录；在盘符根目录点击「上一级」回到磁盘列表；路径栏在磁盘视图显示当前语言「磁盘/Drives」；打开对话框按钮按本地化文字动态计算宽度；新增 `file_open.drives` 48 种语言；文件打开/导入笔记/导入主题共用，核心测试保持通过 |
| 外部插件系统 MVP（1.2.0.0） | 按 [plugin-system-plan.md](plugin-system-plan.md) 的设计开始实施「进程外 JSON-RPC 插件」：新增 `gui/external_plugins.ml`（扫描 `data_dir/plugins/<id>/manifest.json`，校验 id/`api_version`/`min_app_version`/`runtime`/entrypoint；子进程 stdin/stdout 逐行 JSON 协议，后台线程读取 + 主线程队列轮询；`register` 贡献菜单/工具栏/快捷键/右键菜单项，`commands`/`response` 支持 `notify` / `show_dialog` / `refresh`，事件 book_open/book_close/page_change/theme_change/language_change/selection_change/dialog_button；禁用/退出发送 `shutdown` 并清空贡献，错误写入插件目录 `plugin.log`）；新增 `gui/external_plugins_plugin.ml` 隐藏桥接 `GUI_PLUGIN`（通过 `Gui_plugin_registry.register_hidden` 注册，不出现在插件列表但复用现有 GUI 贡献点，将外部贡献映射到菜单/工具栏/快捷键/右键菜单并执行声明式弹窗，转发生命周期事件）；`main.ml` 创建 plugins 目录、扫描并恢复 `plugin.external.<id>` 启用状态；插件管理弹窗新增「外部 / External」分区（名称/版本/说明/作者/错误状态、启停、卸载）；新增示例插件 `examples/plugins/selection_stats/`（Python 3，中文/英文文案随语言切换，演示菜单/工具栏/快捷键/右键菜单/声明式弹窗）；新增 i18n 键 `plugin.external` / `plugin.uninstall`（48 种语言，共 438 键）；阶段 2 部分完成：插件自带 `i18n/<lang>.json` 由宿主加载并支持贡献/面板/弹窗 `*_key` 字段解析与 RTL 处理，`init`/`language_change` 下发合并词表；`left_sidebar` 声明式面板接入左栏插件页签，`right_sidebar_tabs` 声明式面板与 NotesPanel 并列显示右侧栏页签（支持 heading/text/kv/button 项与按钮 invoke）；示例插件补充中英文 i18n 与左右侧栏面板；SHA-256 入口校验（`gui/sha256.ml` 纯 OCaml 实现，manifest `sha256` 在启动与安装时校验）、本地 zip 插件安装（`External_plugins.install_zip` 安全解压/防路径穿越/校验/替换目录/重扫描并重启用插件，插件管理弹窗新增「安装本地插件...」入口并新增 5 个 i18n 键）、打包工具 `tools/pack-plugin.py`（校验 manifest、计算入口 SHA-256、跳过生成文件、生成可安装 zip）；核心测试新增外部插件 manifest 校验、i18n 解析、注册贡献、左右侧栏面板贡献、invoke 指令回调、权限 consent 门禁/授权/持久化、禁用/重启、卸载、非法 manifest、SHA-256 测试向量与拒绝不匹配包、zip 安装等断言（总 802 项通过）；另实现声明式弹窗单行输入框（`input` 描述 + `dialog_button` 事件返回 `input_value`）与插件停止 watchdog（1 秒宽限期后强制结束并回收进程）；新增插件市场：`gui/plugin_market.ml`（索引解析、URL 解析、HTTP GET 下载、包 SHA-256 校验）、`gui/plugin_market_dialog.ml`（索引 URL 配置/刷新、插件列表、已安装/可更新/不兼容状态、异步下载安装）、`win_http_stub.c` 新增 `caml_http_get`（响应上限 16MB）；「插件」菜单新增「插件市场...」入口，插件管理弹窗新增市场按钮；新增 9 个市场 i18n 键（共 438 键）；核心测试新增市场索引解析/URL 解析/下载 SHA-256 校验（总 802 项通过） |
| 插件声明式 UI 扩展、脚手架与日志（1.2.0.0） | 外部插件声明式对话框支持表单控件 `controls` 数组：`input` 单行输入框、`checkbox` 复选框、`select` 单选选择项（可换行选项按钮组，默认值校验/回退，兼容旧 `input` 字段）；按钮点击事件回传 `values` 对象（控件 id → 字符串/布尔）并保留 `input_value` 兼容字段；面板项新增 `progress`（0..100 进度条）、`table`（表头/单元格支持 i18n 键、按列宽截断）、`image`（插件目录内相对路径资源，安全校验防路径穿越，按比例自适应）、`separator`/`divider`，并修正进度条轨道/分隔线配色；插件管理外部条目新增「打开目录」（`App_chrome.open_folder`，Windows 复用 `ShellExecuteW`）与「查看日志」（`External_plugins.read_log_tail` 读取 `plugin.log` 末尾 200 行、超过 256KB 只读末尾，弹窗可滚动查看）按钮；新增插件脚手架 `tools/new-plugin.py` 与模板 `tools/plugin-template/`（生成 manifest.json/plugin.py/i18n/README，演示菜单/工具栏/右键菜单/右侧栏面板/表单控件与 `dialog_button` 事件回传，支持 `--use-current-python`、权限参数、拒绝覆盖非空目录）；`tools/pack-plugin.py` 仅对插件目录内 entrypoint 计算 sha256（目录外解释器不写入错误哈希）；新增 i18n 键 `plugin.open_folder` / `plugin.view_log` / `plugin.log_title` / `plugin.log_empty`（48 种语言，共 438 键）；核心测试新增弹窗控件解析、面板新项解析、日志末尾读取、脚手架生成与拒绝覆盖断言（总 802 项通过）；同步更新 `docs/plugin-system-plan.md` |
| 插件系统全量收尾：安全、生态、工具与原生 SDK（1.2.0.0） | 声明式 UI 补全：弹窗 `multiselect` 多选控件（`values` 回传字符串数组）、面板交互/可排序表格（`id`/`sortable`/`sort_column`/`sort_desc`/`sort_action`/`action`，`invoke` 携带 `context.table`）、进度条 `animated` 平滑动画（Bogue `Avar`）、远程图片 `url`（需 `network` 权限，后台缓存到 `cache/plugin_images` 并校验文件头）、布局 DSL（`row`/`column`/`group`/`card`/`section`/`spacer`，`flex`/`gap`/`padding`/`align`）；安全：权限模型强制裁剪贡献点/事件/指令/上下文（空权限列表兼容旧插件；`dialog_button` 仅发给发起插件）、纯 OCaml SHA-512 与 Ed25519（RFC 8032 向量测试）、`tools/plugin_signing.py`（keygen/pubkey/verify，纯 Python Ed25519）与 `pack-plugin.py --key` 签名、宿主在扫描/启动/安装时校验并在插件管理显示已签名/未签名与公钥指纹、Windows Job Object `KILL_ON_JOB_CLOSE` 生命周期沙箱、`LABB_PLUGIN_DATA` 私有数据目录；生态与工具：市场索引新增分类/标签/评分/下载量/主页/更新日志/签名信息，市场弹窗新增搜索与分类过滤及元数据展示，`tools/build-market-index.py` 生成/合并索引（`--require-signature`），示例 `market.json`，`new-plugin.py --template node` 与 Node.js 模板，插件管理新增「重新加载」，开发热重载（`plugin.dev_watch` / `LABB_PLUGIN_DEV_WATCH`，目录 mtime 监视自动重载）；原生插件：新增 `plugin_sdk` 稳定门面（菜单/工具栏/快捷键/右键菜单/侧栏/右侧栏页签/on_load/on_unload）、`runtime = ocaml-cmxs` 与 `abi` 校验、`gui/native_plugins.ml` Dynlink 加载/注册/停用复用/变更提示重启、`gui/native_plugins_plugin.ml` GUI 桥接并注册隐藏插件、测试原生插件 `tests/native_plugin_test/`；i18n 新增 `plugin.signed` / `plugin.unsigned` / `plugin.market_search` / `plugin.reload`（48 种语言，共 438 键）；核心测试新增签名/权限/布局 DSL/多选/市场元数据/原生 .cmxs 等断言（总 802 项通过）；同步更新 `docs/plugin-system-plan.md` |
| 课堂模式（1.2.0.0） | 实现课堂模式阶段 1–3：新增 `gui/classroom_protocol.ml`（消息 JSON 编解码、房间码、教材指纹、测验题库 JSON 解析与判分/统计）、`gui/classroom_session.ml`（TCP JSON Lines 教师服务端/学生客户端、心跳/重连/退出、讨论消息、测验提交与统计、结果保存 `classroom/<room>/<quiz_id>.json`）、`gui/classroom_plugin.ml` 内置 `Classroom` GUI 插件（模式入口、创建/加入课堂弹窗、右侧课堂页签、学生跟随/回到老师页、教师锁定跟随、讨论输入、测验导入/答题弹窗/结果/统计/结束、教师高亮浮层同步）；`runtime_state.ml` 增加 `layout_mode_ref`/`apply_layout_mode_ref`/`select_right_tab_ref`/`classroom_highlights_ref`/`redraw_highlights_ref`；`window_view_controller.ml` 实现课堂模式展开左右栏并选中 `Classroom:classroom`、退出恢复阅读布局快照（并在课堂中保持保存阅读布局状态）；`annotation_model.ml` 将教师远端高亮追加到文本标注（仅内存）；`right_sidebar.ml` 支持按 id 选择页签；`file_dialog.ml` 增加 JSON 题库文件选择器；`menubar.ml`/`window_commands.ml` 模式菜单接入真实课堂入口并移除“敬请期待”弹窗；`main.ml` 注册 Classroom 插件；新增 25 个课堂 i18n 键（48 种语言，共 438 键）；核心测试新增 `test_classroom`（房间码/指纹/消息往返/题库判分/本机回环教师+两名学生的 join/beacon/锁定/讨论/测验提交与统计/保存/结束，总 802 项通过）；UI 冒烟验证创建/加入弹窗、课堂布局、教师高亮浮层、跟随翻页、讨论收发、学生答题与结果弹窗；计划文档写入 `docs/classroom-plan.md` |
| 课堂模式阶段4增强与 AI 助手示例（1.2.0.0） | 课堂互动增强：协议新增 `hand`/`hands` 消息，学生端「举手/放下手」按钮，教师端显示举手名单并可「清除」，成员离开自动清理举手；新增课堂记录 Markdown 导出（教师/学生均可导出到 `classroom/<room>/record-<ts>.md`，包含成员、举手、讨论与测验/提交统计）；右侧课堂页签新增举手与导出按钮；新增 5 个 i18n 键（`classroom.raise_hand`/`lower_hand`/`hands`/`clear_hands`/`export_record`，48 种语言，共 438 键）；新增 AI 助手示例外部插件 `examples/plugins/ai_assistant/`（OpenAI 兼容 Chat Completions 接口，插件私有数据目录保存配置，「AI 设置...」「问 AI...」菜单与选中文本右键「问 AI 这段文字」，通过 Python 标准库 urllib 发起请求，需 `network` 权限）；核心测试新增举手广播/清除与课堂记录导出断言（总 802 项通过）；同步更新 `docs/classroom-plan.md` |
| 课堂投票与更多题型（1.2.0.0） | 课堂投票与测验题型扩展：协议新增 `poll_start`/`poll_vote`/`poll_stats`/`poll_end` 消息与 `poll`/`poll_stat` 类型（单选/多选投票校验 `normalize_poll_vote`、计数统计 `compute_poll_stat`）；`Classroom_session` 支持教师发起/结束投票、学生投票、同一学生重复投票拒绝、实时统计广播、成员离开更新统计、Hello 重连同步当前投票、记录 Markdown 增加 `## Poll` 段落、测验结果 JSON 增加 `poll` 字段；`Classroom_plugin` 右侧课堂页签新增课堂投票区：教师端「发起投票...」弹窗（问题 + 6 个选项输入框 + 允许多选开关，至少 2 项）、实时计数/已投人数、查看结果与结束投票，学生端「投票」弹窗（单选/多选）与投票结果弹窗（计数、百分比、文本条形图）；测验新增连线题 `match`（`items`/`options`/`answer` 与 `A_match`）、排序题 `order`（`options`/`answer` 排列与 `A_order`）、数值题 `numeric`（可选 `tolerance` 与 `A_numeric`），含 JSON 解析/序列化/判分与答题控件（逐项选择匹配、按顺序点击排序、数值输入框），教师统计对非选择题仅显示正确/作答数；新增 15 个 i18n 键（`classroom.poll`/`start_poll`/`end_poll`/`poll_question`/`poll_options`/`poll_multi`/`vote`/`poll_voted`/`poll_ended`/`poll_results`/`poll_select`/`poll_invalid`/`vote_failed`/`q_match`/`q_order`，48 种语言，共 438 键）；核心测试新增投票校验/统计/消息往返/回环发起-投票-重复拒绝-统计-结束、三新题型解析/判分/容差/非法题库拒绝与记录导出断言（总 802 项通过）；UI 冒烟验证学生投票弹窗/结果面板、连线/排序/数值答题弹窗与提交消息；同步更新 `docs/classroom-plan.md` |
| 课堂公网中继（WebSocket）（1.2.0.0） | 按 [classroom-plan.md](classroom-plan.md) 完成课堂公网中继适配：新增 `gui/ws_client.ml` 纯 OCaml RFC 6455 WebSocket 客户端（SHA-1/Base64 握手 `Sec-WebSocket-Accept` 校验、客户端掩码帧、分片重组、Ping/Pong/Close、超时读取、`ws://` URL 解析，不引入 C/TLS 依赖）；新增 `tools/classroom-relay.py` 公网中继服务器（Python 标准库：WebSocket 握手/帧处理、房间码创建/加入/人数上限、学生消息 `relay_msg` 包装、教师 `relay_to`/`relay_broadcast`/`relay_close`、`relay_left`/`relay_closed`、`/health`、`--pid-file`、`--cert`/`--key` 可选 `wss://`）；`Classroom_session` 新增 `transport`（`Lan_tcp`/`Relay_ws`）、快照 `relay_url`、教师 `create_teacher_relay`（后台连接 + 虚拟学生连接 `Relay_student` 复用教师消息处理）、学生 `join_student_relay`（`Relay_client` 复用学生消息与重连）、中继断开清理与同 id 重连不误删成员；`Classroom_plugin` 创建弹窗新增可选中继地址、加入弹窗自动识别 `ws://` 地址、右侧课堂页签显示 `Relay: ws://...`、教师中继连接就绪后发布初始 beacon；新增 5 个 i18n 键（`classroom.relay_url`/`relay_hint`/`address_hint`/`relay`/`relay_invalid`，48 种语言，共 438 键）；核心测试新增 RFC 6455 accept key 与 `test_classroom_relay`（启动真实中继进程，回环验证教师+两名学生加入/beacon/双向讨论/举手/离开/进程清理，总 802 项通过）；UI 冒烟验证教师通过中继地址创建课堂（`/health` rooms 0→1→0）与学生通过 `ws://` 地址加入并显示 Connected/Relay/成员；同步更新 `docs/classroom-plan.md` |
| 跨平台 TLS 客户端与 HTTP 栈统一（1.2.0.0） | 按 [tls-plan.md](tls-plan.md) 完成步骤 1–5：引入 ocaml-tls 2.0.1 / x509 1.0.6 / ca-certs 1.0.1 / mirage-crypto 2.0.1 依赖并通过 Windows/MinGW 构建；新增 `gui/tls_support.ml`（RNG 初始化、系统信任库 → 内置 `assets/ca/cacert.pem` Mozilla CA bundle 兜底 → 自定义 CA 文件 `tls_ca_file` / `LABB_CA_FILE` / `OCAML_EXTRA_CA_CERTS`）与 `gui/tls_transport.ml`（非阻塞 socket + `Tls.Engine` 状态机 + `Unix.select` 超时：ClientHello/握手/应用数据/close_notify，不引入 Lwt/Async）；`gui/ws_client.ml` 增加 `Plain`/`Secure` transport 与 `wss://`（默认 443）支持；新增纯 OCaml HTTP/1.1 客户端 `gui/http_client.ml`（http/https、GET/POST、请求头、Content-Length/chunked/EOF、最多 5 次重定向、超时、16MB 上限），`gui/translate.ml` 改用 `Http_client.post_raw`，插件市场与远程图片缓存复用新实现，删除 `gui/win_http_stub.c` 并移除 `winhttp` 链接；课堂创建/加入弹窗新增「CA 证书文件（可选）」并读写设置 `tls_ca_file`，新增 3 个 i18n 键（`classroom.ca_file` / `ca_file_hint` / `ca_file_invalid`，48 种语言，共 438 键），中继提示示例更新为 `wss://`；MSI/MSIX 打包复制 `assets/ca/`，MSI 新增 `CaComponent`；修复 Windows 非阻塞 connect 失败地址未监听 except fds 的等待超时问题；核心测试新增 `test_tls_deps`、`test_http_client`、`test_classroom_relay_tls`（纯 OCaml 生成 CA/服务器证书、真实中继 `wss://` 教师+学生回环、HTTP/HTTPS `/health` 请求），总 802 项通过；同步更新 `docs/tls-plan.md`、`docs/classroom-plan.md`、`docs/work.md` |
| 手动 HTTP 代理设置（1.2.0.0） | 新增 `gui/network_proxy.ml`：解析 `http://host:port` / `http://user:pass@host:port`（百分号解码 + Basic 认证）、全局代理配置、`LABB_PROXY_URL` 环境变量兜底与 HTTP CONNECT 隧道（含失败/超时处理）；`gui/http_client.ml` 明文 HTTP 经代理发送绝对 URI 与 `Proxy-Authorization`，HTTPS 先经 CONNECT 隧道再 TLS 握手；`gui/ws_client.ml` 的 `ws://`/`wss://` 同样经 CONNECT；新增「设置 → 网络代理...」弹窗 `gui/proxy_settings_dialog.ml`（输入/清除/校验/保存）与 `proxy_url` 设置，`main.ml` 启动时加载；新增 5 个 i18n 键（`proxy.title`/`hint`/`save`/`clear`/`invalid`，48 种语言，共 438 键）；核心测试新增 `test_proxy` 与 HTTPS-over-HTTP-proxy（CONNECT + Proxy-Authorization）断言（总 802 项通过）；`tests/ui_regression.py` 实测通过（`UI REGRESSION OK`） |
| 移除模式菜单（1.2.0.0） | 去掉顶部独立“模式”菜单：`menubar.ml` 移除 `menu.mode` 与阅读/课堂回调字段，`window_commands.ml` 移除 `on_mode_*` 接线，`classroom_plugin.ml` 移除 `on_mode_*_clicked`；课堂入口统一由内置 `Classroom` GUI 插件提供（「插件 → 课堂模式」、工具栏按钮与右侧「课堂模式」页签），离开课堂仍恢复进入前的阅读布局快照；i18n 保留历史 `menu.mode`/`mode.reading`/`mode.classroom` 键以兼容旧语言包；核心测试 802 项与 `tests/ui_regression.py` 重新验证通过 |
| 课堂版权与合规（阶段 0）（1.2.0.0） | 按 [classroom-production-plan.md](classroom-production-plan.md) 完成阶段 0：`Classroom_protocol.highlight` 移除 `hl_text`（`highlight_to_json` 不再输出 `text`，`highlight_of_json` 忽略旧字段），`Runtime_state.classroom_highlight` 移除 `chl_text`，`beacon`/`welcome` 不再携带教材正文，学生端浮层仅按位置/颜色/样式渲染；协议与 `Classroom_session` 增加长度限制（聊天 500 字符、昵称 100、测验标题 200/ID 100/题干 1000/选项 500/最多 200 题 20 项、投票问题 500/选项 300/最多 20 项）；`Classroom_plugin` 课堂入口弹窗显示合规提示并新增「版权与合规」弹窗（用户协议、隐私政策、版权投诉入口，调用系统浏览器）与右侧页签入口；新增 [terms-of-service.md](terms-of-service.md) / [terms-of-service-zh.md](terms-of-service-zh.md) 及 HTML，更新 [privacy-policy.md](privacy-policy.md) / [privacy-policy-zh.md](privacy-policy-zh.md) 及 HTML 以准确描述翻译/插件/课堂局域网与中继/将来语音的数据处理；i18n 新增 5 个合规键（48 种语言，共 443 键）；`tools/classroom-relay.py` 新增 `--max-conn-per-ip`、`--max-rooms-per-ip`、`--room-create-limit`/`--room-create-window`、`--max-rooms`、`--max-msg-bytes`、`--idle-timeout` 与昵称/房间校验、日志脱敏（不记录聊天/测验内容与关闭原因）；新增 [relay-deploy.md](relay-deploy.md)、`tools/classroom-relay.service`、`tools/Caddyfile.example`；核心测试新增高亮正文不序列化、旧 `text` 忽略、超长聊天/测验/投票拒绝、日志脱敏、每 IP 房间数/建房频率、超限消息、每 IP 连接数、空闲超时断言（总 824 项通过） |
| 课堂运营骨架与节点预设（阶段 1）（1.2.0.0） | 按 [classroom-production-plan.md](classroom-production-plan.md) 完成阶段 1 代码/运营骨架：新增 `gui/relay_presets.ml`（中继预设解析：设置 `classroom_relay_presets` → 环境变量 `LABB_RELAY_PRESETS` → 内置 `assets/relay_presets.json`，支持 `label_key`/`label`/`url` 与字符串数组，校验 ws/wss、去重、最多 12 项）与内置占位预设（hk/sg/eu/us `relay-*.example.com`）；创建/加入课堂弹窗在地址输入框下方显示「预设节点」按钮（点击填入 URL，仍可手动编辑）；新增 5 个 i18n 键（`classroom.relay_presets`/`relay_region_hk|sg|eu|us`，48 种语言，共 448 键）；MSI/MSIX 打包复制 `assets/relay_presets.json`（MSI 新增 `RelayPresetsComponent`）；中继 `/health` 扩展为匿名聚合计数 `status/rooms/students/connections`；新增 `tools/Dockerfile.classroom-relay`、`tools/docker-compose.example.yml`（宿主只绑定 127.0.0.1、read_only、healthcheck）与 `tools/relay-loadtest.py`（asyncio 多教室/学生并发加入、教师广播与学生消息双向投递/延迟/`--json`）；[relay-deploy.md](relay-deploy.md) 补充 Docker、节点预设配置、压测命令与本机回环基线（100 连接 990+990 条 100% 投递、303 连接 1500+1500 条 100% 投递、505 连接 2000+2000 条 100% 投递、101 连接高频 2800+2800 条约 1527 msg/s，均 0 错误）；核心测试新增预设解析/去重/文件覆盖/内置配置与 `/health` 字段断言（总 836 项通过） |
| 课堂实时语音 MVP（阶段 2）（1.2.0.0） | 按 [classroom-production-plan.md](classroom-production-plan.md) 完成阶段 2：`Classroom_protocol` 新增 `audio_hello`/`audio_state`（enabled/teacher_muted/all_muted/allowed_student_id/name/speaking/codec/udp_port/muted_ids）/`audio_floor_request`/`audio_floor_grant`/`audio_floor_release`/`audio_mute` 及编解码，`Welcome` 增加 LAN 音频 token/port；新增 `gui/classroom_audio.ml`（G.711 μ-law、64 字节 UDP 帧头 magic LABA、hello 标志、抖动缓冲 80ms 顺序/丢包静音/重复忽略/超时重建、双路混音与 8k→设备采样率线性重采样）；新增 `gui/sdl_audio_stub.c`/`gui/sdl_audio.ml`（动态加载 SDL2 音频采集/播放）与 `gui/classroom_voice.ml`（播放线程、采集降采样→μ-law、权限撤销自动停止、麦克风音量估算、首次麦克风提示设置 `classroom_mic_notice_ack`）；`Classroom_session` 增加音频 UDP 传输（LAN 教师同端口 UDP 中继、学生/中继客户端 hello 每 3 秒与收包循环）、语音状态机（开启/关闭、教师静音、全体静音、个人静音、允许/收回/释放发言、未授权发送拒绝）、`send_audio_frame`/`poll_audio_frames` 与成员离开清理；`tools/classroom-relay.py` 新增 `--audio-port`/`--audio-host`、每连接随机音频 token、来源地址绑定、`classroom_id` 校验与按房间转发（不存音频），离开/被踢清理；`Classroom_plugin` 右侧课堂页签新增语音区（教师：开启/关闭语音、麦克风开关、全体静音、允许/收回/静音学生、举手学生允许发言、正在发言；学生：申请/取消申请、麦克风开关、结束发言、音量条、静音/全员静音提示、耳机提示）；新增 27 个 i18n 键（48 种语言，共 475 键）；更新隐私政策/用户协议说明实时语音与麦克风；systemd/Dockerfile/Compose 示例开启 UDP 8767；核心测试新增 μ-law/帧/抖动缓冲、`audio_*` 往返、LAN 语音 UDP 回环（教师/学生/静音/未授权拒绝）与真实中继 UDP 语音（双向投递/伪造 token 拒绝/跨教室隔离/离开清理）（总 905 项通过） |
| 课堂语音加密与降级（阶段 3）（1.2.0.0） | 按 [classroom-production-plan.md](classroom-production-plan.md) 完成阶段 3 核心项：新增 `gui/opus_stub.c` + `gui/opus_codec.ml`（动态加载 `libopus-0.dll`/`libopus.so.0`，8kHz 单声道 20ms VOIP 16kbps，VBR/FEC/DTX/PLC；无库或任一端不支持时回退 G.711 μ-law；`audio_hello.codecs` 协商，`audio_state.codec` 广播）；新增 `gui/classroom_dsp.ml`（纯 OCaml 轻量 AGC、降噪高通+自适应噪声门、AEC NLMS+双讲保护；设置 `classroom_audio_aec/ns/agc=0` 可关闭）与 `Classroom_voice` 采集/播放管线集成（远端参考窗、Opus/μ-law 编解码、解码缓存、丢包 PLC）；新增 `gui/classroom_crypto.ml`（X25519 + HKDF-SHA256 + AES-256-GCM + Base64）：教师生成房间密钥与密钥对，`audio_state.pubkey` 广播公钥，`audio_key` 按学生公钥封装单播，音频帧 AES-256-GCM（nonce=speaker 哈希+seq，AAD 绑定帧头），关闭语音清空密钥、成员离开轮换房间密钥并重新封装，启用加密时拒绝明文帧；`Classroom_audio` 帧头支持 codec/encrypted 与 `strip_token`，`Classroom_session` 增加加密发送/解密接收、UDP hello 回显确认与 12 秒无确认自动切换 WSS；`ws_client.ml` 支持二进制帧 send_binary/recv_packet；`tools/classroom-relay.py` 支持 WebSocket 二进制音频帧（校验连接 token/speaker 后清零 token 转发）、UDP 转发清零 token、回显 hello，且未启用 `--audio-port` 时仍下发音频 token 供 WSS 降级；LAN 教师端转发/外发同样清零 token；`tools/fetch-opus.sh` 下载 libopus DLL，`build-windows.sh`/MSI/MSIX 打包附带 `libopus-0.dll` 与 `licenses/OPUS_LICENSE.txt`；隐私政策/部署/计划文档更新；核心测试新增 Base64/AEAD 篡改/X25519 封装解封/nonce、Opus 编解码/PLC、AGC/降噪/AEC 合成信号、编解码协商、LAN/中继密钥就绪、WSS 音频投递、Opus 帧透传、WSS 伪造 token 拒绝、成员离开密钥轮换等（总 944 项通过） |
| 课堂公开运营运维收尾（阶段 4）（1.2.0.0） | 阶段 4 可代码化部分：新增 [relay-operations.md](relay-operations.md)（监控告警阈值、日志/隐私保留、滥用处理与版权投诉流程、中继单节点/多地区升级回滚、客户端发布与 Store 版本约定、灾难恢复、容量估算、语音压测命令与基线、上线检查清单）；`tools/relay-loadtest.py` 新增 `--audio-mode udp|wss`、`--audio-interval`、`--audio-payload`、`--no-chat` 与音频帧构造/解析、UDP datagram 接收与 WSS 二进制读取，支持教师音频广播 fanout 压测与投递率/延迟统计；记录本机回环 UDP/WSS 音频 100/303/505 连接基线（10 帧/s 下 100% 投递，UDP 最高 2908 deliveries/s、WSS 最高 3013 deliveries/s，高频 100 学生约 2672 deliveries/s；均 0 错误）；右侧语音区显示端到端加密/等待密钥提示与当前传输（UDP / WSS 降级），新增 4 个 i18n 键（48 种语言，共 479 键）；[relay-deploy.md](relay-deploy.md)/计划/工作文档同步更新 |
| 课堂双窗口 UI 冒烟与修复（1.2.0.0） | 双窗口实测修复：中继客户端每 10 秒发送 WebSocket Ping 保活（避免 `--idle-timeout` 空闲断线后无法跟随教师翻页）；右侧课堂页签的「课堂讨论」固定在底部独立可滚动区域，消息增减不再推动上方控制按钮，刷新时保留聊天输入焦点与草稿（周期 hello 回显不再反复递增版本）；未连接时语音提示改为「未连接，连接课堂后可开启语音」；新加入/重连学生同步已结束测验（补发 `Quiz_end`），教师端测验结束显示「测验已结束」并隐藏结束按钮；新增 `tests/classroom_ui_smoke.py` 双窗口 UI 冒烟（创建/加入、语音申请/允许/收回/关闭、聊天双向、举手/放下、投票发起/投票/结束、测验 JSON 导入/答题/提交与结果 JSON 落盘、心跳保活、错误房间码与重新加入）；新增 2 个 i18n 键（`classroom.voice_disconnected`/`classroom.quiz_ended`，48 种语言，共 481 键）；核心测试 944 项与课堂 UI 冒烟通过 |
| 课堂面板分区布局（1.2.0.0） | 右侧课堂页签改为卡片分区：课堂信息 / 语音 / 课堂互动 / 测验 / 课堂投票 / 其他操作；统一全宽按钮与双列按钮行（语音开关与全班静音、麦克风/结束发言、跟随/举手、查看结果/结束测验、查看结果/结束投票、导出/版权与合规）；聊天固定在底部独立卡片；收紧聊天区高度与卡片间距避免底部输入框被裁切；新增 2 个 i18n 键（`classroom.interaction`/`classroom.actions`，48 种语言，共 483 键）；核心测试 944 项通过 |
| 在线翻译（1.1.2.0） | 右键选区/高亮菜单「翻译」调用在线翻译服务（默认 Google Translate 公开接口，无需 API key；另支持 DeepL 与 OpenAI 兼容接口）：新增 `gui/translate.ml` 与 WinHTTP stub `gui/win_http_stub.c`（POST 表单请求，后台线程执行并释放 OCaml 运行时锁，主线程显示加载弹窗不卡顿，自动读取当前用户 IE/系统代理）；自动检测源语言，默认 `auto` 目标语言按界面语言在中/英之间自动互译（检测到源语言与目标语言相同时自动翻到另一语言），可在「设置 → 翻译设置...」选择简体中文/繁體中文/英语/日语/韩语/法语/德语/西班牙语/俄语并持久化到 `translate_target`；结果弹窗显示原文、译文、检测语言与目标语言，支持复制译文、保存为笔记（锚定到选区范围，已有同范围笔记时追加译文，保存后展开笔记栏并刷新下划线）与关闭；失败/空选区给出提示，超长选区截断前 3000 字符并提示；多翻译服务与历史（1.1.2.0 续）：支持 Google Translate / DeepL / OpenAI 兼容 Chat Completions 接口（如 OpenAI、DeepSeek、本地 Ollama），在「设置 → 翻译设置...」选择服务并配置 DeepL API Key（以 :fx 结尾自动使用 api-free.deepl.com，否则 api.deepl.com）或 OpenAI 兼容 Base URL / 模型 / API Key，API Key 仅保存在本机 SQLite `settings`，保存前校验必填项与 URL 格式；WinHTTP stub `gui/win_http_stub.c` 支持附加请求头（Authorization），并解析服务端 `error.message` 显示可读错误；翻译设置弹窗以两列网格选择常用目标语言，并在下方提供显示当前自定义语言的「自定义 / 更多语言...」按钮；结果弹窗目标语言快捷行下方提供显示当前自定义语言的「...」按钮；自定义语言单独保存到设置 `translate_custom_target`：单击按钮选中该语言（结果弹窗直接重新翻译、翻译设置中选中该语言），双击打开目标语言面板（48 种内置语言网格 + 自定义语言代码输入，如 th、vi、pt-BR，点击「应用」后更新自定义语言并生效，取消/Esc/点击弹窗外不生效），切换服务时保留已填写的配置；Google/DeepL/OpenAI 兼容接口均按语言注册表映射目标语言（DeepL 不支持的语言给出本地化提示，自定义代码按原样传给 Google/OpenAI 或转为 DeepL 大写代码）；翻译结果弹窗在原文/译文下方提供目标语言快捷按钮（自动/简中/繁中/EN/JA/KO/FR/DE/ES/RU）及自定义语言行，点击后直接在**当前结果弹窗内**把译文清为 1/2/3 个点循环的进度动画并在结果返回后原位更新（不再跳转到单独的“正在翻译”弹窗，请求期间复制/保存按钮置灰，快速连续切换时旧请求结果忽略），同时更新默认目标语言；auto 模式的目标语言跟随系统区域语言（Windows `GetUserDefaultLocaleName`，其他平台 `LANG/LC_ALL`；不在支持列表时回退到应用界面语言），检测到的源语言与目标语言相同时自动改译另一语言（中文↔英文；其他语言→英文）；每次成功翻译记录到 SQLite `translation_history` 表（仅保留最近 200 条），「设置 → 翻译历史...」列出历史记录（时间、语言、原文/译文摘要，可单条删除或清空历史），点击记录打开详情弹窗可复制译文、删除或把译文保存为当前页普通笔记；默认字体缺少字形时（如韩文音节）翻译结果/历史、笔记/高亮卡片与笔记编辑器自动回退到 Arial Unicode / Malgun Gothic 等后备字体按字符集渲染，不再显示方框 |
| 多标签页与多窗口阅读（1.1.2.0） | 窗口内多标签页：菜单栏下方显示标签栏（打开书籍的标签 + 末尾「+」按钮），`文件 → 打开...`、`最近文件`、Ctrl+T 或点击「+」选择书籍均在新标签页中打开（不替换当前标签页）；点击标签切换（重新打开目标书并恢复该书上次阅读位置/PDF 视图状态）、点击 × 关闭（至少保留一个标签，关闭当前标签后自动切换到相邻标签），当前活动标签高亮显示；按住标签左右拖动可重排标签顺序（越过相邻标签中线即与相邻标签交换位置并高亮被拖动标签，拖动时显示带阴影的半透明标签影子跟随鼠标，拖动过程不切换活动标签、松开不误触发切换，点击仍正常切换）；把标签拖出标签栏区域后松开：若落点在另一个应用窗口的标签栏上，则通过数据目录的窗口位置/合并请求文件把该标签合并到目标窗口（目标窗口把该书作为新标签打开并激活，源窗口移除该标签，源窗口没有其他标签时自动关闭消失）；否则在新的独立窗口（新进程）中打开该书并从当前窗口移除该标签（新窗口出现在鼠标落点附近，命令行通过 `--window-x`/`--window-y` 传入逻辑屏幕坐标；若当前窗口只剩这一个标签则原窗口自动关闭，新窗口打开该书并恢复阅读位置）；主窗口的标签路径列表、顺序和当前活动标签保存到设置 `open_tabs`（JSON），下次启动自动恢复为多标签并激活上次标签（仅主窗口持久化）；切换标签时 Reader 按书籍 ID 缓存已解析文档、页面文本、固定页渲染缓存与封面（最多 4 本，LRU），GUI 复用固定页/文本行纹理缓存，流式书籍另按书籍 ID + 排版参数签名缓存整书排版结果（最多 4 本，LRU），切回已打开标签无需重新全书排版（仅数毫秒）；切换 PDF 标签复用本会话已验证路径缓存跳过重复密码探测，目录栏隐藏时延迟到展开再重建，固定版式打开只刷新一次工具栏，固定版式↔流式切换后工具栏按新模式正确重建；同一书籍已在其他标签打开时切换而不是重复新建标签；标签栏随主题/语言/窗口宽度重建。多窗口：`文件 → 在新窗口中打开...` 打开文件选择框并在新窗口中打开所选书籍（菜单不提供空白「新建窗口」入口与 Ctrl+N 快捷键，仍可把标签拖出标签栏在新窗口中打开）；新窗口不与主窗口完全重叠（基于保存位置错开），不恢复最大化/全屏，各窗口独立维护阅读状态；所有窗口共用同一 SQLite 数据库（WAL + busy_timeout 5s）中的笔记、高亮、书签、最近文件与设置；命令行支持 `main.exe --new-window`（空白新窗口）、`main.exe <book-path>`（新窗口打开指定书籍）；窗口关闭后进程独立退出 |
| 书签管理（1.1.2.0） | 顶栏「书签」菜单与 Ctrl+D 添加/移除当前页书签（当前页已有书签时菜单文案显示“移除当前页书签”，操作后自动刷新）；菜单「显示书签列表」会展开并切换到左栏书签页签；左栏顶部提供「目录 / 书签」页签（固定版式书籍另含「缩略图」），书签页签列出全书书签（页码 + 正文摘要），当前页书签高亮，单击跳转、点 × 删除，空列表显示“暂无书签”；书签保存 (章节索引, 字符偏移) 稳定锚点（固定版式保存页索引、偏移 0），改字号/窗口重新排版后自动换算页码并跳转到原文位置，兼容旧版仅保存页码的书签；按书持久化到 SQLite `bookmarks` 表 |
| Windows 打包辅助 | DLL 预加载（`Preload` 用 `LoadLibraryW` 加载同目录 SDL2/SDL2_image/SDL2_ttf，并自动设置 `BOGUE_DIR` 指向随包 `assets/bogue/themes` 避免运行时依赖 ocamlfind）、DLL 复制流程（含 libffi/libgcc/brotli/bz2/harfbuzz/glib 等 MinGW 传递依赖）；`tools/build-windows.sh` 可用 |
| Microsoft Store 打包 | `tools/build-msix.sh` 生成全信任 MSIX（`main.exe` + 完整运行时 DLL 依赖 + 字体/i18n/图标/Bogue 主题配置）；`packaging/AppxManifest.xml.template`；商店图标/截图（`packaging/Assets`、`packaging/screenshots`）；exe 相对路径解析资源、新用户数据目录改用 `%LOCALAPPDATA%\LearningABook`（旧数据目录兼容）；步骤见 [store-publish.md](store-publish.md)；正式提交需 Partner Center App identity |
| 本地 MSI 安装包 | `tools/build-msi.sh` + `tools/make_msi.py` 生成按当前用户安装的 MSI（`_build/msi/LearningABook_<版本>_x64.msi`，安装到 `%LOCALAPPDATA%\Programs\LearningABook`，带开始菜单快捷方式、最小安装界面、升级/卸载支持，无需管理员权限）；步骤见 [build-msi.md](build-msi.md) |

### 未完成 / 占位

| # | 项目 | 现状 | 位置 |
|---|------|------|------|
| 1 | 笔记 UI | 已完成并插件化：笔记/高亮面板与阅读区右键菜单（高亮/取消高亮、新建/删除笔记、色板/样式）由 GUI 插件 NotesPanel 提供（右侧栏页签、`selection_menu_sections`、左栏插件页签摘要）；导出/导入/打印与文档属性由 DocumentTools GUI 插件提供；原 Kernel Notes 占位插件与 `plugins/notes` 死代码已移除 | [gui/notes_panel_plugin.ml](../gui/notes_panel_plugin.ml)、[gui/notes_panel.ml](../gui/notes_panel.ml)、[gui/document_tools_plugin.ml](../gui/document_tools_plugin.ml) |
| 2 | 工具栏参数 | 已完成：字号/上下左右边距/字间距/行间距接入 `Engine.layout_text` / `render_page` / 选区映射，修改后防抖重排并保存到设置 | [gui/menubar.ml](../gui/menubar.ml)、[gui/engine.ml](../gui/engine.ml)、[gui/layout_builder.ml](../gui/layout_builder.ml) |
| 3 | 模式切换 | 已完成：独立模式菜单已移除，课堂入口统一由内置 GUI 插件 `Classroom` 提供（「插件 → 课堂模式」、工具栏与右侧课堂页签）；课堂模式支持创建/加入局域网课堂（TCP JSON Lines）、教师翻页同步与学生跟随/暂停/回到老师页、教材指纹匹配、教师高亮临时浮层（不写入学生数据库）、课堂讨论、随堂测验（单选/多选/判断/填空/连线/排序/数值、倒计时、自动判分、教师统计、结果保存）、举手、课堂记录导出、课堂投票（单选/多选、实时统计、结果弹窗）与 WebSocket 公网中继（纯 OCaml ws:// / wss:// 客户端 + tools/classroom-relay.py 中继服务器，ocaml-tls + CA 信任策略）；进入课堂自动展开左右栏并选中课堂右侧页签，退出恢复阅读布局快照；TLS/HTTP 栈已统一为纯 OCaml 实现（支持手动 HTTP 代理） | [gui/classroom_plugin.ml](../gui/classroom_plugin.ml)、[gui/classroom_session.ml](../gui/classroom_session.ml)、[gui/classroom_protocol.ml](../gui/classroom_protocol.ml)、[docs/classroom-plan.md](classroom-plan.md) |
| 4 | Reader 插件 UI 贡献点 | Reader、Search、Thumbnails 已注册为内核核心服务（`Kernel.register_core`）：参与生命周期/请求但不参与插件列表、插件管理与 UI 收集；Reader 通过 `Kernel.request "Reader"` 提供阅读能力 | [plugins/reader/reader.ml](../plugins/reader/reader.ml)、[plugins/features/search/search.ml](../plugins/features/search/search.ml)、[plugins/features/thumbnails/thumbnails.ml](../plugins/features/thumbnails/thumbnails.ml) |
| 5 | 原生动态加载 | 外部插件阶段 1 MVP 已通过进程外 JSON-RPC 实现（见 [plugin-system-plan.md](plugin-system-plan.md)）；原生 OCaml `.cmxs` 动态加载/热重载/ABI 校验仍未实现，`loader/dynamic_loader.ml` 仍只扫描旧 `.cmo`，native `main.exe` 的静态插件仍固定注册 | [loader/dynamic_loader.ml](../loader/dynamic_loader.ml)、[docs/plugin-system-plan.md](plugin-system-plan.md) |
| 6 | 翻页与快捷键 | ←/→ 上一页/下一页；PageUp/PageDown 上一章/下一章；鼠标滚轮翻页（指针在阅读区时向上上一页/向下下一页，0.2s 节流）；F10 显示/隐藏菜单栏（窗口从顶部收拢/展开、内容不重排）；F11 全屏切换（隐藏标题栏与菜单栏、铺满屏幕，退出恢复原窗口位置与大小）；F12 禅模式（同时隐藏标题栏与所有视图，仅保留正文，阅读区大小不变且不重排，再按 F12 恢复视图与窗口尺寸）；Ctrl+F12 保存界面快照；文本编辑（工具栏输入框/笔记编辑框）聚焦时方向键与翻页键不触发翻页 | [gui/app_shortcuts.ml](../gui/app_shortcuts.ml) |
| 7 | 侧栏收起/展开 | 已完成：菜单栏「视图」下拉按 F5–F12 顺序提供标签栏（F5）/ 工具栏（F6）/ 状态栏（F7）/ 目录栏（F8）/ 笔记栏（F9）/ 菜单栏（F10）/ 全屏（F11）/ 禅（F12）勾选项（下拉项左对齐）可分别显示/隐藏（工具栏、状态栏默认隐藏；菜单栏可用 F10 切换）；切换时增减窗口宽度/高度（隐藏左侧栏时移动窗口左边缘、切换菜单栏/工具栏时移动窗口顶边、切换状态栏时从窗口底部收拢展开，保持正文屏幕位置不变），阅读区尺寸不变、不触发全书重排，并用现有分页重绘当前页以适配窗口纹理重建；状态栏固定两行高度防止换行数变化影响正文区高度；菜单勾选状态实时更新；使用自绘标题栏时窗口位置/尺寸通过 Win32 精确设置避免漂移 | [gui/menubar.ml](../gui/menubar.ml)、[gui/window_view_controller.ml](../gui/window_view_controller.ml) |
| 8 | 测试 | 已实现：`tests/test_core.ml`（数据库 CRUD、导入解析、翻译/语言、PDF、插件/格式/外部插件框架、国际化、课堂协议/中继/合规/节点预设/实时语音/Opus/加密/DSP 等 944 项断言，`./tools/run-tests.sh`）、`tests/ui_regression.py`（Windows GUI 冒烟：翻译/书签、PDF 区域与图形标注）与 `tests/classroom_ui_smoke.py`（Windows 双窗口课堂 UI 冒烟：中继创建/加入、语音、聊天、举手、投票、测验、错误房间码与重连） | [tests/](../tests/) |

### 未开始

- 插件后续可选增强：操作系统级文件系统/网络沙箱、公钥信任库/吊销、市场服务端评分/统计后端、原生 .cmxs 热重载（Dynlink 无法卸载，需重启；进程外插件已支持热重载）
- 网络可选后续：自动读取系统代理与 SOCKS 代理、OCaml 侧 gzip 解压支持（已支持手动 HTTP 代理与 HTTP CONNECT）
- 跨平台打包（macOS `.app`、Linux AppImage）
- 正式提交 Microsoft Store（需 Partner Center 账号：保留应用名、填入 App identity 后上传 MSIX，见 [store-publish.md](store-publish.md)）
- 课堂长期公网运营与实时语音（阶段 0 版权合规、阶段 1 运营骨架、阶段 2 实时语音 MVP、阶段 3 核心项与阶段 4 可代码化运维收尾已完成：移除 `hl_text`、长度限制、用户协议/隐私/投诉入口、中继限流日志脱敏、节点预设（占位域名）、`/health` 匿名指标、Docker/Compose、`relay-loadtest.py`（文本+音频 UDP/WSS 压测基线）、μ-law/Opus 编解码协商、端到端 AES-256-GCM 音频加密与成员离开密钥轮换、轻量 AEC/降噪/AGC、WSS 二进制音频降级、UDP hello 确认、token 防泄露、抖动缓冲/SDL2 音频、语音 UI 与加密/传输状态显示、[relay-operations.md](relay-operations.md) 运维手册；本地测试步骤见 [relay-deploy.md](relay-deploy.md) 第 12 节；剩余事项见下文「课堂公网运营与实时语音未完成事项」，总览见 [classroom-production-plan.md](classroom-production-plan.md)）

### 课堂公网运营与实时语音未完成事项（2026-12-29）

阶段 0–4 可代码化部分已全部完成（核心测试 944 checks，0 failures），以下为仍需人工、外部账号/资源或产品决策的事项；本地测试方法见 [relay-deploy.md](relay-deploy.md) 第 12 节。

| # | 未完成事项 | 类型 | 说明 / 完成标准 | 参考 |
|---|---|---|---|---|
| 1 | 法务复核与协议页面托管 | 人工/法务 | 复核用户协议与隐私政策（中英文及 HTML），确定正式支持/版权投诉联系邮箱，把 `docs/terms-of-service*.html`、`docs/privacy-policy*.html` 部署到 GitHub Pages 并在应用内入口可访问 | [terms-of-service-zh.md](terms-of-service-zh.md)、[privacy-policy-zh.md](privacy-policy-zh.md) |
| 2 | 真实中继节点采购与部署 | 外部/运维 | 购买地区云服务器（建议先香港/新加坡/东京 2 核 4G 起，按用户增长增加欧洲/北美及大陆节点），按部署文档运行 `classroom-relay.py` + Caddy/systemd 或 Docker，开放 443/tcp 与 8767/udp，配置监控与日志保留 | [relay-deploy.md](relay-deploy.md)、[relay-operations.md](relay-operations.md) |
| 3 | 替换节点预设占位域名 | 发布前 | 将 `assets/relay_presets.json` 中的 `*.example.com` 替换为真实节点域名（或通过设置 `classroom_relay_presets` / 环境变量 `LABB_RELAY_PRESETS` 下发），并重新打包 MSI/MSIX | [relay-deploy.md](relay-deploy.md) 第 8 节 |
| 4 | 真实节点文本/语音压测与容量确认 | 验证 | 在真实节点用 `wss://` 复测 100/303/505 连接文本与 UDP/WSS 音频（`tools/relay-loadtest.py`），记录 CPU/内存/延迟/丢包；按结果决定是否升配、重写为 asyncio/Go 或增加地区分片/服务端混音 | [relay-operations.md](relay-operations.md) 第 6 节 |
| 5 | 大陆合规（如提供大陆节点） | 外部 | 按云厂商与主管部门要求办理 ICP 备案、公安备案、实名与安全评估；未完成前大陆用户使用香港/新加坡节点并在协议中说明 | [relay-deploy.md](relay-deploy.md) 第 11 节 |
| 6 | 真实声卡听感验收与 DSP 调参 | 人工/验收 | 两台 Windows 实例用真实麦克风/扬声器经本地或公网中继测试教师广播、学生申请/允许发言、静音/收回、断线重连、1%–5% 丢包与 50–200ms 抖动听感；调优 AEC/降噪/AGC 参数；确认是否需要输入/输出设备选择与增益 UI（当前使用系统默认设备） | [classroom-production-plan.md](classroom-production-plan.md) 4.8 节 |
| 7 | 非 Windows 平台 libopus 与跨平台打包 | 平台/发布 | macOS/Linux 获取并随包发布 libopus（`.dylib`/`.so`，或确认自动回退 μ-law 可接受）；macOS `.app`、Linux AppImage 打包；对应平台真机/CI 复验 TLS、`wss://` 与音频 | [build-windows.md](build-windows.md)、[tools/fetch-opus.sh](../tools/fetch-opus.sh) |
| 8 | Microsoft Store 正式提交 | 发布 | Partner Center 填写 App identity 后上传 MSIX；正式发版时才按约定提升 `STORE_VERSION`；确认隐私政策与支持链接已上线 | [store-publish.md](store-publish.md) |
| 9 | 可选：课堂录音/回放/字幕 | 产品/隐私（未排期） | 当前不做；如实施需默认关闭、显式同意、仅本地保存，并同步更新隐私政策、用户协议与界面提示 | [classroom-production-plan.md](classroom-production-plan.md) 4.1/六 |
| 10 | 可选：文字消息端到端加密 | 安全增强（未排期） | 当前文字消息只靠 `wss://` 传输层 TLS 保护（本机 `ws://`/局域网 TCP 为明文），中继可读 JSON 做路由但不落盘、不记录内容；如需中继不可见，需设计协议层端到端加密与群组密钥分发（语音帧已端到端加密） | [classroom-production-plan.md](classroom-production-plan.md) 2.4 节、[gui/classroom_crypto.ml](../gui/classroom_crypto.ml) |

### 阶段一验证清单当前结果

对照 [1.11 阶段一验证清单](#111-阶段一验证清单)：

| 项 | 结果 | 说明 |
|---|---|---|
| 1 | ✅ | `dune build` 通过（需按 [build-windows.md](build-windows.md) 设置 PATH） |
| 2 | ✅ | `main.exe` 可启动 |
| 3 | ✅ | 菜单栏、工具栏可渲染（滑块功能见未完成 #3） |
| 4 | ✅ | 左目录 + 阅读区 + 右笔记栏三栏可显示；右栏默认显示当前页笔记列表 |
| 5 | ✅ | 文件 → 打开可加载电子书：自定义 960×640 文件对话框（支持缩放窗口时按新尺寸重建内容并保持主题配色/边框/滚动条正确），只显示目录与格式注册表支持的扩展名文件（当前已注册格式为 EPUB / MOBI / AZW / AZW3 / KF8 / PRC / FB2 / RTF / HTML / MD / TXT / Org），顶部输入框实时按文件名过滤，单击文件夹进入、单击电子书文件直接打开 |
| 6 | ✅ | 正文可渲染 |
| 7 | ✅ | ←/→ 翻页、PageUp/PageDown 切章、鼠标滚轮翻页；F5 标签栏、F10 菜单栏开关、F11 全屏、F12 禅模式、Ctrl+F12 快照 |
| 8 | ✅ | 状态栏显示页码/总页数/书名 |
| 9 | ✅ | 划词后右键弹出菜单（复制/高亮/笔记/翻译/取消） |
| 10 | ✅ | 划词保存高亮并持久化，翻页/重排后按锚点渲染，已高亮文字显示点状下划线 |
| 11 | ✅ | 可从选中文字创建笔记并持久化；笔记范围同样用点状下划线标记 |
| 12 | ✅ | 菜单「视图」可显示/隐藏目录栏、笔记栏、工具栏与状态栏（工具栏和状态栏默认隐藏） |
| 13 | ✅ | 亮色/暗色/纸色/自定义主题切换可用（阅读区 + 笔记栏 + 高亮），主题菜单勾选当前项并持久化，自定义配色可编辑并保存 |
| 14 | ✅ | 阅读进度、笔记和高亮均已持久化并锚定到章节字符偏移 |

### 建议的下一步

1. **课堂公网中继与 TLS/HTTP 栈（已完成）**：课堂模式阶段 1–3 及阶段 4（举手、记录导出、投票、连线/排序/数值题型、AI 助手示例插件、WebSocket 公网中继）与跨平台 TLS/HTTP 栈（`ws://`/`wss://`、ocaml-tls、CA 信任策略、纯 OCaml HTTP 客户端、手动 HTTP 代理）已实现（[classroom-plan.md](classroom-plan.md)、[tls-plan.md](tls-plan.md)），后续仅需 macOS/Linux 实机 CI 复验；同时准备跨平台打包与 Microsoft Store 正式提交。
2. **插件系统后续（可选）**：核心插件系统（进程外 JSON-RPC、原生 .cmxs SDK、声明式 UI/布局 DSL、权限裁剪、Ed25519 签名、插件市场、打包脚手架与开发热重载）已完成；可按需推进 OS 级沙箱、公钥信任库、市场服务端与更多语言 SDK 模板。
3. Windows 构建脚本已由 [tools/build-windows.sh](../tools/build-windows.sh) 覆盖，MSIX/MSI 打包已就绪（[store-publish.md](store-publish.md)）；在 Partner Center 填入 App identity 后即可上传提交；之后可推进跨平台打包。
4. **课堂长期公网运营与实时语音**：阶段 0 版权合规、阶段 1 代码/运营骨架、阶段 2 实时语音 MVP、阶段 3 核心项与阶段 4 可代码化运维收尾已完成（2026-12-29，见 [classroom-production-plan.md](classroom-production-plan.md) 2.6、3.5、4.7、4.8 节与 [relay-operations.md](relay-operations.md)）；剩余法务复核/页面托管、购买并部署真实中继节点（替换 `assets/relay_presets.json` 占位域名并在真实节点 wss/语音压测）、两台实例实际声卡听感验收与 DSP 调参、可选录音/字幕（隐私与同意设计）、非 Windows 平台 libopus 打包验证、大陆备案与 Microsoft Store 正式提交。

---

## PDF 阅读器功能与静态功能插件规划（2026-12-22）

### 一、PDF 阅读器当前能力

已完成（详见「当前实现状态」）：

- 固定版式渲染：PDF（PDFium 后端）、CBZ（camlzip）、CBR（7-Zip 解包），按页懒加载/缓存、窗口缩放适配、状态栏页码、重启恢复阅读页
- PDF 元数据：Title / Author、页面尺寸/标签、多级书签目录转换为左侧 TOC
- PDF 文本层：`FPDFText_*` 提取每页文本并规范化换行，`fp_text` 可供 Reader 请求读取
- PDF 文本交互：拖选文本、选区高亮叠加、右键复制/高亮/取消高亮/新建笔记/删除笔记、右侧笔记栏编辑/保存/删除/跳转与持久化
- PDF 连续垂直滚动：工具栏「连续滚动」按钮（快捷键 C）在单页模式与连续模式间切换；连续模式按各页尺寸从上到下堆叠页面，仅渲染视口内页面及所有可见页的高亮/笔记/选区叠加层，支持滚轮、手形拖动、缩放、旋转、Home/End 与目录跳转，滚动时同步当前页/状态栏/阅读进度，模式与视图状态按书持久化
- PDF 内容主题化：非亮色主题下 PDF 页面按当前主题背景色/文字色重新渲染（亮度-色度映射，背景/文字/表格随主题变化并保留彩色内容色相；较大的彩色图片保留原色，黑白扫描与文本随主题反色）；切换主题即时重绘，主题化页面缓存按主题颜色隔离；亮色主题保持 PDF 原始色彩，CBZ/CBR 图片不随主题着色

### 二、PDF 阅读器功能规划（按优先级）

#### P0：1.1.1.0 已实现（PDF 阅读视图与工具栏）

> 1.1.2.0 说明：在 1.1.1.0 功能基础上修复 Store/MSI 安装版启动缺少运行库与 Bogue 配置路径问题，并更新商店文案；应用版本号升级为 1.1.2.0。

> 实现状态（1.1.1.0）：已实现 PDF 工具栏（选择/手形、放大、缩小、旋转、适合页面、适合宽度、连续滚动）并在打开 PDF 时自动显示；支持手形拖动平移、滚轮滚动/边界翻页、Ctrl+滚轮缩放、右键/键盘快捷键、旋转后鼠标与字符框选区映射、按书持久化缩放模式/比例/旋转/工具/连续模式；工具栏在 PDF 与文本格式之间切换时自动重建。CBZ/CBR 不显示 PDF 工具栏。连续滚动模式已实现：按页面尺寸堆叠并只绘制视口内页面，支持滚轮/手形拖动/缩放/旋转/Home/End/目录跳转、可见页选区与高亮笔记叠加、滚动同步当前页，切换回单页时定位到当前页。PDF 页面内容跟随当前主题重新着色（暗色/纸色/深海蓝/森林绿/自定义主题均生效，彩色大图保留原色）。

- **PDF 工具栏按钮**：仅在打开固定版式/PDF 文档时显示
  - 手形工具（拖动平移页面，不触发文字选择）
  - 文本选择工具（保留现有拖选/复制/高亮/笔记）
  - 放大（Zoom In）、缩小（Zoom Out）
  - 旋转（按 90° 循环：0°/90°/180°/270°，需同步鼠标坐标与字符框映射）
  - 适合页面（Fit Page）、适合宽度（Fit Width）、连续滚动（Continuous Scroll，切换单页/连续垂直滚动）
  - 建议同时提供实际大小/自定义百分比及当前缩放比例显示
- **缩放后的平移与滚动**：
  - 手形拖动平移页面（`offset_x/offset_y`）
  - 鼠标滚轮上下滚动页面，滚动到边界后再翻页
  - Ctrl + 鼠标滚轮缩放（以鼠标位置或页面中心为锚点）
  - 适合宽度时页面高于阅读区可垂直滚动
- **页码跳转与快捷键**：
  - 输入页码跳转（跳转框或状态栏页码可点击）
  - Home / End 首页/末页，空格 / Shift+空格 下一页/上一页
  - Ctrl + `+` / `-` / `0` 缩放、适合页面
  - H 手形 / V 文本选择工具切换
- **状态记忆**：
  - 每本书记住缩放模式/比例、旋转角度、滚动偏移与当前页
  - 记住工具栏显示状态及工具选择

#### P1：常用阅读体验

> 1.1.2.0 已实现 ① 全文搜索、② PDF 页面缩略图侧栏、③ PDF 内部/外部链接跳转、④ PDF 双页并排阅读、软件亮度滑块、⑤ 高亮颜色/下划线/删除线与 Markdown 导出/导入、PDF 导出、系统打印正文页面（全部/当前页/页码范围）与笔记/高亮、加密 PDF 密码支持、⑥ 书签管理、⑦ 区域框选批注（移动/缩放/改色、笔记栏筛选、导出/导入保留坐标与颜色）；后续建议：PDF 表单/大纲编辑/OCR 等。

- **全文搜索**（1.1.2.0 已实现）：静态功能插件 `plugins/features/search/` 注册为 `Search`，请求 `Search:search:<hex_query>` 返回 `{"total":N,"results":[{chapter,start,end,snippet}]}`；顶部独立「搜索」菜单（搜索... / 下一个匹配 / 上一个匹配 / 关闭搜索）与 Ctrl+F 打开并聚焦左栏搜索框（自动展开左栏；搜索栏右侧有 × 关闭按钮，Esc 也可关闭并恢复纯目录栏，左栏若仅因搜索展开则关闭时自动收起），输入防抖 160ms 查询，结果列表显示页码+截断摘要、计数 `当前/总数`，支持上一个/下一个按钮、Enter 首条/下一条、F3 / Shift+F3 切换与点击结果跳转并闪烁高亮匹配原文；PDF 复用 `fp_text` 与页索引，流式书籍复用章节文本偏移并按锚点映射页码；最多返回前 200 条并显示完整总数
- **页面缩略图侧栏**（1.1.2.0 已实现）：静态功能插件 `plugins/features/thumbnails/` 注册为 `Thumbnails`，请求 `Thumbnails:get:<page>:<max_w>:<max_h>` / `get_theme:<page>:<max_w>:<max_h>:<br>:<bg>:<bb>:<fr>:<fg>:<fb>` 向 Reader 转发固定页低分辨率渲染并维护 48 项 LRU 路径缓存；固定版式书籍（PDF/CBZ/CBR）左栏顶部显示「目录 / 缩略图」页签，缩略图列表用 Bogue `Long_list` 仅保留可见区域附近的项、每项首次显示时才请求渲染（滚动/拖动滚动条跳转不批量渲染中间页），按页宽高比缩放，当前页高亮并随翻页/跳转自动滚动到可见区域，点击缩略图跳转到对应页；窗口缩放/主题/语言切换重建时定位到当前页；PDF 缩略图与主视图一致按当前主题着色；侧栏缩略图纹理使用独立 LRU 缓存，不挤占连续滚动页面纹理缓存
- **链接跳转**（1.1.2.0 已实现）：`Book_format.fixed_document` 新增 `fd_page_links` 与 `fixed_link`（`Fl_goto` 内部页索引 / `Fl_uri` 外部 URI，归一化页面坐标），PDFium 后端用 `FPDFLink_Enumerate`、`FPDFLink_GetAnnotRect`、`FPDFLink_GetDest`/`GetAction`、`FPDFAction_GetURIPath` 读取链接注释；Reader 提供 `get_fixed_page_links:<page>`，GUI 按页缓存链接并在选择/手形工具下单击（未拖动）命中链接时触发：内部链接跳转到目标页，外部 `http/https/mailto/ftp/ftps` URI 通过 Windows `ShellExecuteW`（其他平台 `open` / `xdg-open`）用系统默认浏览器或邮件程序打开；拖动划词或手形平移不会误触发，支持页面旋转与连续滚动坐标换算
- **加密 PDF 密码支持**（1.1.2.0 已实现）：`Book_format.FIXED_PARSER.open_document`/`parse_file_any`/`Pdf_backend.S` 增加可选 `password` 参数，PDFium stub 通过 `FPDF_LoadDocument(path, password)` 打开并在 `FPDF_ERR_PASSWORD` 时返回 `PDF_PASSWORD_REQUIRED`；Reader 新增 `probe_open:<hex_pw>:<hex_path>`（`Book_format.probe_file_any` 调用各固定版式解析器新增的 `probe_open`，PDF 仅用 `FPDF_LoadDocument` 打开并立即关闭，不读取页面/文本，避免每次打开前完整解析整本 PDF）、`set_open_password:<hex>`、`clear_open_password`、`get_last_open_error`；GUI 在打开加密 PDF（含启动恢复上次加密文件）时弹出密码输入框（输入框+错误提示+打开/取消，支持回车提交），错误密码提示重试，验证通过后才真正打开；本次会话内按路径在内存中缓存已验证密码（不写磁盘），取消不影响当前已打开书籍
- **注释/高亮增强**（1.1.2.0 部分实现）：右键菜单新增 6 色色板（黄/绿/蓝/粉/橙/紫）与三种样式（背景高亮/下划线/删除线）：未高亮时点击色块或样式按钮创建对应高亮，已有高亮时点击修改颜色/样式；色块行末新增「...」按钮（背景始终显示单独保存的自定义颜色，默认黄色，文字按亮度自动黑/白，不随预设色块或色盘网格选色变化）：单击把自定义颜色应用到选区或已有高亮（改变颜色），双击打开高亮色盘弹窗（10×6 色块网格单击先选中并高亮边框/更新预览与输入框，点击「应用」后才关闭并生效（取消/Esc/点外部关闭不生效），或输入 #RRGGBB 自定义颜色并实时预览）；通过色块、色盘或「...」应用的颜色会记住当前高亮颜色并保存，之后新选区通过「高亮」、样式按钮或单击「...」都会使用该当前颜色，拖动鼠标划词时的选区预览颜色也立即显示为该当前颜色（文本页选中色块与 PDF 单页/连续/双页选区叠加层同步）；只有色盘弹窗中通过自定义颜色输入框（#RRGGBB）应用的颜色还会更新并单独保存为自定义颜色（`custom_highlight_color`），右键预设色块与色盘网格色块只更新当前颜色、不改变自定义颜色和「...」按钮背景，重启后色盘弹窗初始颜色/自定义输入仍为上次自定义颜色；文本页用正片叠底背景色块或实线/删除线绘制（暗色主题半透明叠加），PDF 固定页/连续/双页叠加层支持 `Fo_fill`/`Fo_underline`/`Fo_strikethrough`，旋转后下标线仍对齐；笔记卡片标题增加颜色小色块；数据库 `highlights` 新增 `style` 列（旧数据默认 `highlight`）；`插件 → 导出笔记/高亮为 MD...` 导出全书高亮与笔记（含页码、引用块、笔记内容与隐藏 `lab-anchor` 锚点，默认写到书籍同目录 `<书名>.notes.md`，不可写时回退数据目录 `exports/`，完成后弹窗显示路径）；`插件 → 导入笔记/高亮...` 从 Markdown 导入到当前书籍，优先校验锚点还原精确偏移/颜色/样式，无锚点或旧文件按引用原文搜索（兼容空白差异、按页码提示消歧），页级笔记锚定到页首，重复跳过并弹窗汇总。区域框选批注及移动/缩放/改色/导出导入保留坐标与颜色已在 1.1.2.0 实现；仍未做：自由手写批注/图章/箭头等。
- **阅读模式**（1.1.2.0 已实现双页并排）：PDF 双页并排按 2 页一组（0-1、2-3…）并排显示，按旋转后宽高比等比适配（适合页面/适合宽度/缩放/旋转/平移/手形拖动/滚轮滚动），支持左右两页文字选择、右键高亮/笔记、链接点击与高亮/笔记叠加，翻页每次跨 2 页，状态栏显示页码区间（如 `Pages 1-2 / N`），与单页/连续滚动互斥并随每本书持久化；PDF 工具栏增加「双页」切换按钮（「连续滚动」与「双页」按钮互斥，再次点击已激活按钮或点击另一个按钮即可在单页/连续滚动/双页并排间切换；仅 PDF 显示，不放入视图菜单以免对 EPUB 等文本格式无效）；后续可选：页面背景色/暗色模式页面反色/护眼处理；全屏演示隐藏工具栏/菜单
- **在线翻译**（1.1.2.0 已实现，后续增强）：右键选区/高亮菜单「翻译」在后台线程请求在线翻译服务（WinHTTP POST，自动使用系统/IE 代理），显示加载弹窗后弹出结果对话框（原文、译文、检测语言 → 目标语言、目标语言快捷切换重新翻译、复制译文、保存为选区/区域笔记）；支持 Google Translate（默认）、DeepL API（API Key 以 :fx 结尾自动选用免费端点）和 OpenAI 兼容 Chat Completions 接口（可自定义 Base URL / 模型 / API Key，适用于 OpenAI、DeepSeek、本地 Ollama 等）；默认自动中英互译，可在「设置 → 翻译设置...」配置服务与固定目标语言并保存到 `translate_provider` / `translate_target` 等设置；每次成功翻译记录到翻译历史，「设置 → 翻译历史...」可查看详情、复制、删除、清空或保存为当前页普通笔记；保存为笔记会锚定选区偏移，已有同范围笔记时追加译文；选区过长截断前 3000 字符并提示
- **文档操作**（1.1.2.0 部分实现）：`文件 → 文档属性...` 显示标题/作者/格式/页数/文件大小/文件路径；`文件 → 导出当前页图片...` 对固定版式书籍（PDF/CBZ/CBR）以 2000×2800 包围盒请求当前页原图并保存到书籍同目录（回退数据目录 `exports/`）；`文件 → 导出当前页文本...` 将当前页文本（PDF 文本层或流式当前页各行）导出为 `.txt`；正文页面打印（`文件 → 打印页面...` / Ctrl+P，原生对话框可选全部页面、当前页或页码范围；文本页按当前排版/主题/高亮笔记离屏渲染并确保正文与叠加层完整截取，固定版式输出高清页，逐页生成并在打印后清理临时 BMP，完成后恢复原阅读页与选区）与打印笔记/高亮（`文件 → 打印笔记/高亮...`，复用 PDF 排版逐页输出，无内容时提示“暂无高亮或笔记”）已实现；仍未做：PDF 版本读取、单窗口多标签页（多窗口独立进程阅读已实现）

#### P2：进阶功能

- 扫描版 PDF OCR（外部 OCR 引擎回填文本层）
- 表单填写、数字签名（矩形区域框选批注、自由手写批注、箭头、矩形与图章已在 1.1.2.0 实现）
- PDF 大纲/书签编辑（用户书签管理已在 1.1.2.0 实现：书签菜单 / Ctrl+D 添加移除、左栏书签页签、页码摘要、跳转删除与稳定锚点）
- 性能优化（已在 1.1.2.0 实现）：相邻页预渲染、大 PDF 文本层按页懒加载、高倍缩放按目标显示尺寸重新向 PDFium 请求高清渲染；自动化回归测试见 `tests/` 与 `tools/run-tests.sh`
- 可访问性与触控板手势（捏合缩放/双指平移）等

### 三、静态功能插件（Feature Plugin）模式

结论：**搜索、缩略图、书签/笔记、翻译、导出等通用功能可以做成静态插件，而且推荐采用与格式插件相同的编译期静态注册模式**；但需要先补通用功能插件接口与 GUI 贡献点。

现有插件层次：

| 层 | 接口 | 注册方式 | 当前用途 |
|---|---|---|---|
| 核心服务 | `Plugin_intf.PLUGIN` | `Kernel.register_core` | Reader、Search、Thumbnails（参与生命周期与请求分发，不出现在插件列表/插件管理、不可禁用） |
| 内核 / 格式插件 | `Plugin_intf.PLUGIN`（格式经 `Format_plugin` 适配） | `Kernel.register` | EPUB / MOBI / FB2 / RTF / HTML / MD / TXT / Org / PDF / CBZ / CBR 格式插件（插件管理可启停并持久化，禁用后从 `Book_format` 活动注册表注销） |
| GUI 功能插件 | `Gui_plugin_intf.GUI_PLUGIN` | `Gui_plugin_registry.register` | ReadingProgress、DocumentTools、NotesPanel、Translation |

拟新增/整理的**静态功能插件层**（同样静态链接进 exe，不引入动态 `.cmo`）：

- 新增或扩展功能贡献接口：
  - 能力声明：`capabilities`（`searchable` / `fixed_pages` / `outline` / `links` / `password_required` 等），功能插件据此降级/隐藏入口
  - UI 贡献点：侧栏标签页注册（`register_sidebar_tab ~id ~title ~build`）、工具栏按钮组注册、模态弹窗注册、统一 overlay provider（返回当前页叠加矩形/高亮）
  - 请求/事件：`Reader` 暴露通用文本页/页面布局/选区矩形请求；事件总线提供 `book_opened` / `page_changed` / `theme_changed` / `language_changed` / `selection_changed`
- 各功能插件化建议：

| 功能 | 是否适合功能插件 | 说明 |
|---|---|---|
| 全文搜索 | ✅ 首选试点 | 依赖 Reader 可搜索文本与位置映射；侧栏显示结果并驱动跳转与高亮 |
| 页面缩略图 | ✅ | 复用固定页 `get_fixed_page_render` 低分辨率渲染；侧栏页签懒加载 |
| 书签/标注/笔记 | ✅ | 将现有 Notes 从硬编码面板整理为功能插件贡献 |
| 翻译 | ✅ | 右键菜单/侧栏服务，调用外部服务并保存为笔记 |
| 导出 Markdown/文本/页面图片/打印 | ✅ | 独立功能插件菜单/工具栏入口 |
| 最近文件、多标签页 | ✅ | 文档管理插件，需主窗口提供文档切换接口 |
| OCR | ✅（依赖较大） | 独立接入外部 OCR 引擎，回填扫描页文本 |
| PDF 内部/外部链接 | ⚠️ 偏核心 | PDFium 后端提供链接数据，主窗口统一命中与跳转；无需单独插件 |
| PDF 密码输入 | ⚠️ 偏核心 | Reader/格式后端能力 + 统一密码回调/弹窗接口 |
| 高亮颜色/下划线/删除线/区域批注 | ⚠️ 先核心再抽插件 | 渲染/选区留在 GUI/Engine，批注数据模型可抽到 Notes/Annotation 插件 |
| 旋转/缩放/适合宽度/手形工具 | ❌ 核心 | 阅读器视图状态，留在 GUI/Engine |

**搜索插件（`plugins/features/search/`）具体设计**：

1. 实现 `Plugin_intf.PLUGIN`，`main.ml` 中注册为 `Search`；新增库加入 `main/dune` 的 `libraries`。
2. 打开书籍时通过 `Kernel.request` 向 `Reader` 请求可搜索页数据：文本类书籍用章节文本+页锚点，固定版式（PDF）用 `fp_text` + `get_fixed_range_rects`。
3. 侧栏「搜索」页签：关键词输入、匹配列表（页码+摘要）、匹配总数、上一个/下一个结果。
4. 点击结果通过 `go_page_abs` 跳转，匹配高亮通过统一 overlay 通道叠加（文本页已有 marks/underlines；PDF 固定页已有 `fixed_overlay`）。
5. 快捷键 `Ctrl+F` 打开搜索并聚焦输入框，`F3` / `Shift+F3` 下一个/上一个匹配。
6. 大型 PDF 支持后台分批搜索/延迟索引，避免阻塞 GUI 主线程。

**静态功能插件实施步骤**：

1. 抽象功能插件贡献接口（侧栏标签页、工具栏、overlay、事件/请求、能力声明）；
2. 先实现 PDF 工具栏与视图控制（P0）；
3. 实现首个静态功能插件 `Search`，验证接口；
4. ~~实现缩略图静态插件~~（已完成：`plugins/features/thumbnails`），再逐步迁移 Notes/书签/导出；
5. 保持 `main_window.ml` 只保留核心阅读视图、布局与通用插件容器；静态注册仍为「新增库 + `main/dune` 加入依赖 + `main.ml` 注册」三步，MSI/MSIX 打包方式不变。

---

## 零、开发环境搭建

### 0.1 基础工具安装

```bash
# macOS
brew install opam sdl2 sdl2_ttf sdl2_image sqlite3 pkg-config

# Ubuntu/Debian
sudo apt install opam libsdl2-dev libsdl2-ttf-dev libsdl2-image-dev libsqlite3-dev pkg-config

# Windows：本机实测为 Windows 10 + opam 原生 switch + Cygwin64（不是 WSL）
# 完整构建/运行步骤见 [build-windows.md](build-windows.md)
```

### 0.2 OCaml 环境初始化

> **Windows 实测**：本机使用 OCaml 4.14.2 + dune 3.19.1。下面的 5.2.0 是原设计目标，未在 Windows 上验证；Windows 请直接按 [build-windows.md](build-windows.md) 操作。

```bash
# 初始化 opam（首次使用）
opam init

# 创建项目专用 switch（锁定 OCaml 版本）
opam switch create ebook-reader 5.2.0
eval $(opam env)

# 安装项目依赖
opam install dune bogue tsdl sqlite3 cohttp-lwt-unix yojson \
            ocaml_plugin findlib.dynload
```

### 0.3 验证安装

```bash
ocamlc --version    # Windows 实测 4.14.2；macOS/Linux 可用 5.2.0
dune --version      # Windows 实测 3.19.1；要求 >= 3.0
```

---

## 一、阶段一：核心骨架

**目标**：一个可启动的桌面应用，能打开 EPUB 文件、渲染内容、做高亮和批注，并使用静态 Functor 组合插件。

### 1.1 初始化项目结构

#### 操作步骤

```bash
mkdir -p ebook-reader
cd ebook-reader

# 创建目录结构
mkdir -p kernel loader plugins/reader plugins/notes plugins/quiz
mkdir -p gui storage main assets/icons assets/fonts
```

#### 文件：`dune-project`

```ocaml
(lang dune 3.15)
(name ebook_reader)
(package
  (name ebook_reader)
  (synopsis "A textbook-as-a-platform ebook reader")
  (depends
    bogue
    tsdl
    sqlite3
    cohttp-lwt-unix
    yojson))
```

#### 文件：`dune-workspace`

```ocaml
(lang dune 3.15)
```

#### 文件：`kernel/dune`

```ocaml
(library
  (name kernel)
  (libraries bogue))
```

---

### 1.2 定义 PLUGIN 接口

#### 文件：`kernel/plugin_intf.mli`

这是整个插件系统的基石，所有插件都必须实现此签名：

```ocaml
(** 书籍句柄 —— 代表当前打开的书籍 *)
type book_handle = {
  id : string;
  title : string;
  author : string;
  file_path : string;
  total_pages : int;
}

(** 页码类型 *)
type page_number = int

(** 全局上下文，内核维护、插件只读 *)
type context = {
  (* 当前书籍状态 *)
  mutable current_book : book_handle option;
  mutable current_page : page_number;

  (* 用户选中文本 *)
  mutable selected_text : string option;
  mutable selection_range : (int * int) option;  (* 选中段落的起止字节偏移 *)

  (* 用户设置 *)
  mutable theme : [ `Light | `Dark ];
  mutable font_size : int;
  mutable sidebar_visible : bool;

  (* 页面跳转请求（插件在 on_book_open 中设置，内核读取后跳转并清除） *)
  mutable target_page : int option;

  (* 事件总线引用（见 1.4） *)
  event_bus : Event_bus.t;
}

(** 插件标识信息 *)
module type PLUGIN_INFO = sig
  val name : string
  val version : string
  val description : string
end

(** 完整的插件签名 —— 每个插件模块必须满足 *)
module type PLUGIN = sig
  include PLUGIN_INFO

  (* ── 生命周期钩子 ── *)
  val on_load   : context -> unit
  val on_unload : unit -> unit
  val on_book_open   : book_handle -> unit
  val on_page_change : page_number -> unit
  val on_text_select : string -> int -> int -> unit
  val on_app_close   : unit -> unit  (* 退出时保存数据 *)

  (* ── UI 贡献点 ── *)
  val sidebar_widget  : context -> Bogue.Layout.t option
  val toolbar_buttons : unit -> (string * (unit -> unit)) list
  val menu_items      : unit -> (string * (unit -> unit)) list

  (* ── 数据导出（供其他插件通过内核查询） ── *)
  val handle_request  : string -> string option
    (** 接受请求字符串如 "get_highlights:page=42"，返回 JSON 或 None *)
end
```

#### 关键设计决策

- `context` 中的 `mutable` 字段：由内核在合适的时机写入（如翻页时更新 `current_page`），插件通过钩子参数读取当前状态
- `handle_request`：简单的字符串协议，用于插件间请求/响应，避免硬编码依赖
- `on_text_select`：独立钩子，与 `on_page_change` 解耦，只有选中文本时才触发

---

### 1.3 实现 Context 上下文

#### 文件：`kernel/context.ml`

```ocaml
open Plugin_intf

(** 创建一个初始化好的 context 对象 *)
let create (eb : Event_bus.t) : context =
  {
    current_book    = None;
    current_page    = 1;
    selected_text   = None;
    selection_range = None;
    theme           = `Light;
    font_size       = 16;
    sidebar_visible = true;
    target_page     = None;
    event_bus       = eb;
  }

(** 快捷更新方法 —— 由内核调用，确保原子性 *)
let update_book (ctx : context) (book : book_handle) =
  ctx.current_book <- Some book;
  ctx.current_page <- 1

let update_page (ctx : context) (page : page_number) =
  ctx.current_page <- page

let update_selection (ctx : context) (text : string) (start_off : int) (end_off : int) =
  ctx.selected_text <- Some text;
  ctx.selection_range <- Some (start_off, end_off)

let clear_selection (ctx : context) =
  ctx.selected_text <- None;
  ctx.selection_range <- None

let toggle_theme (ctx : context) =
  ctx.theme <- (match ctx.theme with `Light -> `Dark | `Dark -> `Light)

let set_target_page (ctx : context) (page : page_number) =
  ctx.target_page <- Some page

let take_target_page (ctx : context) : page_number option =
  let p = ctx.target_page in
  ctx.target_page <- None;
  p
```

#### 文件：`kernel/context.mli`

```ocaml
open Plugin_intf

val create : Event_bus.t -> context
val update_book      : context -> book_handle -> unit
val update_page      : context -> page_number -> unit
val update_selection : context -> string -> int -> int -> unit
val clear_selection  : context -> unit
val toggle_theme     : context -> unit
val set_target_page  : context -> page_number -> unit
val take_target_page : context -> page_number option
```

---

### 1.4 实现 EventBus 事件总线

#### 文件：`kernel/event_bus.ml`

使用 `Hashtbl` 替代设计文档中 O(n) 的关联列表，支持多订阅者：

```ocaml
(** 事件处理函数类型：接收 topic 和 payload（JSON 字符串） *)
type handler = string -> string -> unit

(** 事件总线内部状态 *)
type t = (string, handler list) Hashtbl.t

let create () : t =
  Hashtbl.create 16

let publish (bus : t) (topic : string) (payload : string) : unit =
  match Hashtbl.find_opt bus topic with
  | None -> ()
  | Some handlers ->
      List.iter (fun h ->
        (* 每个 handler 用 try...with 包裹，单个插件异常不影响其他订阅者 *)
        try h topic payload
        with exn ->
          Printf.eprintf "[EventBus] handler for '%s' raised: %s\n%!"
            topic (Printexc.to_string exn)
      ) handlers

let subscribe (bus : t) (topic : string) (h : handler) : unit =
  let existing = Option.value (Hashtbl.find_opt bus topic) ~default:[] in
  Hashtbl.replace bus topic (h :: existing)

let unsubscribe (bus : t) (topic : string) (h : handler) : unit =
  match Hashtbl.find_opt bus topic with
  | None -> ()
  | Some handlers ->
      let filtered = List.filter (fun f -> f != h) handlers in
      if filtered = [] then
        Hashtbl.remove bus topic
      else
        Hashtbl.replace bus topic filtered
```

#### 文件：`kernel/event_bus.mli`

```ocaml
type handler = string -> string -> unit
type t

val create      : unit -> t
val publish     : t -> string -> string -> unit
val subscribe   : t -> string -> handler -> unit
val unsubscribe : t -> string -> handler -> unit
```

#### 设计要点

- `try...with` 包裹每个 handler：这是**关键的安全措施**——一个插件的崩溃不会影响其他插件
- `Hashtbl` 替代关联列表：subscribe/publish 均为 O(1) 摊销开销
- payload 使用 JSON 字符串（`Yojson` 库编解码），约定 `{"key": "value", ...}` 格式

---

### 1.5 实现内核 Kernel

内核负责：插件注册、生命周期调度、UI 组装。阶段一使用**静态 Functor**（编译时组合插件）。

#### 文件：`kernel/kernel.ml`

```ocaml
open Plugin_intf

(** 已注册的插件记录 *)
type registered_plugin = {
  info    : (module PLUGIN_INFO);
  plugin  : (module PLUGIN);
  enabled : bool ref;
}

(** 内核状态 *)
type t = {
  ctx      : context;
  plugins  : (string, registered_plugin) Hashtbl.t;
  order    : string list ref;  (* 按注册顺序排列的插件名列表 *)
}

(** 创建内核 *)
let create () : t =
  let eb = Event_bus.create () in
  {
    ctx     = Context.create eb;
    plugins = Hashtbl.create 8;
    order   = ref [];
  }

(** 注册插件（阶段一：编译时静态注册） *)
let register (k : t) (module P : PLUGIN) : unit =
  let entry = {
    info   = (module P : PLUGIN_INFO);
    plugin = (module P : PLUGIN);
    enabled = ref true;
  } in
  Hashtbl.replace k.plugins P.name entry;
  k.order := P.name :: !(k.order);
  (* 立即调用 on_load *)
  P.on_load k.ctx

(** 启用 / 禁用插件 *)
let set_enabled (k : t) (name : string) (flag : bool) : unit =
  match Hashtbl.find_opt k.plugins name with
  | None -> ()
  | Some rp ->
      rp.enabled := flag;
      if flag then begin
        let (module P : PLUGIN) = rp.plugin in
        P.on_load k.ctx
      end

(** 生命周期分发 —— 遍历所有已启用插件，调用对应钩子 *)
let dispatch_to_enabled (k : t) (f : (module PLUGIN) -> unit) : unit =
  List.iter (fun name ->
    match Hashtbl.find_opt k.plugins name with
    | Some rp when !(rp.enabled) ->
        let (module P : PLUGIN) = rp.plugin in
        (try f (module P) with exn ->
          Printf.eprintf "[Kernel] plugin '%s' hook raised: %s\n%!"
            name (Printexc.to_string exn))
    | _ -> ()
  ) !(k.order)

(** 打开书籍 *)
let open_book (k : t) (book : book_handle) : unit =
  Context.update_book k.ctx book;
  dispatch_to_enabled k (fun (module P) -> P.on_book_open book);
  (* 检查是否有插件请求跳转到特定页（如恢复上次阅读进度） *)
  (match Context.take_target_page k.ctx with
   | Some page -> go_to_page k page
   | None -> ())

(** 翻页 *)
let go_to_page (k : t) (page : page_number) : unit =
  Context.update_page k.ctx page;
  dispatch_to_enabled k (fun (module P) -> P.on_page_change page)

(** 选中文本 *)
let select_text (k : t) (text : string) (start_off : int) (end_off : int) : unit =
  Context.update_selection k.ctx text start_off end_off;
  dispatch_to_enabled k (fun (module P) ->
    P.on_text_select text start_off end_off)

(** 清除选中 *)
let clear_selection (k : t) : unit =
  Context.clear_selection k.ctx

(** 切换主题 *)
let toggle_theme (k : t) : unit =
  Context.toggle_theme k.ctx

(** ── UI 组装（供 GUI 层调用）── *)

(** 收集所有插件的侧边栏 widget *)
let collect_sidebar_widgets (k : t) : (string * Bogue.Layout.t) list =
  List.filter_map (fun name ->
    match Hashtbl.find_opt k.plugins name with
    | Some rp when !(rp.enabled) ->
        let (module P : PLUGIN) = rp.plugin in
        (try
           match P.sidebar_widget k.ctx with
           | Some layout -> Some (P.name, layout)
           | None -> None
         with exn ->
           Printf.eprintf "[Kernel] plugin '%s' sidebar_widget raised: %s\n%!"
             name (Printexc.to_string exn);
           None)
    | _ -> None
  ) !(k.order)

(** 收集所有插件的工具栏按钮 *)
let collect_toolbar_buttons (k : t) : (string * (unit -> unit)) list =
  List.concat_map (fun name ->
    match Hashtbl.find_opt k.plugins name with
    | Some rp when !(rp.enabled) ->
        let (module P : PLUGIN) = rp.plugin in
        (try P.toolbar_buttons () with exn ->
          Printf.eprintf "[Kernel] plugin '%s' toolbar_buttons raised: %s\n%!"
            name (Printexc.to_string exn);
          [])
    | _ -> []
  ) !(k.order)

(** 收集所有插件的菜单项 *)
let collect_menu_items (k : t) : (string * (unit -> unit)) list =
  List.concat_map (fun name ->
    match Hashtbl.find_opt k.plugins name with
    | Some rp when !(rp.enabled) ->
        let (module P : PLUGIN) = rp.plugin in
        (try P.menu_items () with exn ->
          Printf.eprintf "[Kernel] plugin '%s' menu_items raised: %s\n%!"
            name (Printexc.to_string exn);
          [])
    | _ -> []
  ) !(k.order)

(** 请求/响应：向指定插件发送请求 *)
let request (k : t) (target_plugin : string) (req : string) : string option =
  match Hashtbl.find_opt k.plugins target_plugin with
  | Some rp when !(rp.enabled) ->
      let (module P : PLUGIN) = rp.plugin in
      (try P.handle_request req with exn ->
        Printf.eprintf "[Kernel] plugin '%s' handle_request raised: %s\n%!"
          target_plugin (Printexc.to_string exn);
        None)
  | _ -> None

(** 获取内核上下文（只读访问，供 GUI 层读取状态） *)
let get_ctx (k : t) : context = k.ctx

(** 运行时发布事件（供插件通过 Context 调用） *)
let publish_event (k : t) (topic : string) (payload : string) : unit =
  Event_bus.publish k.ctx.event_bus topic payload

(** 应用退出时的清理 *)
let shutdown (k : t) : unit =
  dispatch_to_enabled k (fun (module P) -> P.on_app_close ());
  dispatch_to_enabled k (fun (module P) -> P.on_unload ())
```

#### 文件：`kernel/kernel.mli`

```ocaml
type t

val create     : unit -> t
val get_ctx    : t -> context
val register   : t -> (module PLUGIN) -> unit
val set_enabled : t -> string -> bool -> unit

(* 生命周期入口 *)
val open_book      : t -> book_handle -> unit
val go_to_page     : t -> page_number -> unit
val select_text    : t -> string -> int -> int -> unit
val clear_selection : t -> unit
val toggle_theme   : t -> unit
val shutdown       : t -> unit

(* UI 组装 *)
val collect_sidebar_widgets : t -> (string * Bogue.Layout.t) list
val collect_toolbar_buttons : t -> (string * (unit -> unit)) list
val collect_menu_items      : t -> (string * (unit -> unit)) list

(* 通信 *)
val request        : t -> string -> string -> string option
val publish_event  : t -> string -> string -> unit
```

---

### 1.6 实现存储层 Storage

使用 SQLite3 存储：书籍元信息、笔记/高亮、用户设置、阅读进度。

#### 文件：`storage/db.ml`

```ocaml
(** 数据库句柄 *)
type t = Sqlite3.db

(** 初始化数据库及表结构 *)
let init (db_path : string) : t =
  let db = Sqlite3.db_open db_path in

  (* 启用 WAL 模式提升并发读性能 *)
  let _ = Sqlite3.exec db "PRAGMA journal_mode=WAL;" ~cb:(fun _ _ -> ()) in

  (* 建表 *)
  let schema = {sql|
    CREATE TABLE IF NOT EXISTS books (
      id          TEXT PRIMARY KEY,
      title       TEXT NOT NULL,
      author      TEXT DEFAULT '',
      file_path   TEXT NOT NULL,
      total_pages INTEGER DEFAULT 0,
      last_page   INTEGER DEFAULT 1,
      added_at    TEXT DEFAULT (datetime('now'))
    );

    CREATE TABLE IF NOT EXISTS highlights (
      id          INTEGER PRIMARY KEY AUTOINCREMENT,
      book_id     TEXT NOT NULL REFERENCES books(id) ON DELETE CASCADE,
      page        INTEGER NOT NULL,
      start_offset INTEGER NOT NULL,
      end_offset   INTEGER NOT NULL,
      text        TEXT NOT NULL,
      color       TEXT DEFAULT '#FFFF00',   -- 高亮颜色
      created_at  TEXT DEFAULT (datetime('now'))
    );

    CREATE TABLE IF NOT EXISTS notes (
      id          INTEGER PRIMARY KEY AUTOINCREMENT,
      book_id     TEXT NOT NULL REFERENCES books(id) ON DELETE CASCADE,
      page        INTEGER NOT NULL,
      highlight_id INTEGER REFERENCES highlights(id) ON DELETE SET NULL,
      content     TEXT NOT NULL,
      created_at  TEXT DEFAULT (datetime('now')),
      updated_at  TEXT DEFAULT (datetime('now'))
    );

    CREATE TABLE IF NOT EXISTS bookmarks (
      id          INTEGER PRIMARY KEY AUTOINCREMENT,
      book_id     TEXT NOT NULL REFERENCES books(id) ON DELETE CASCADE,
      page        INTEGER NOT NULL,
      label       TEXT DEFAULT '',
      created_at  TEXT DEFAULT (datetime('now'))
    );

    CREATE TABLE IF NOT EXISTS settings (
      key   TEXT PRIMARY KEY,
      value TEXT NOT NULL
    );

    CREATE INDEX IF NOT EXISTS idx_highlights_book_page
      ON highlights(book_id, page);
    CREATE INDEX IF NOT EXISTS idx_notes_book_page
      ON notes(book_id, page);
    CREATE INDEX IF NOT EXISTS idx_bookmarks_book
      ON bookmarks(book_id);
  |sql} in

  let _ = Sqlite3.exec db schema ~cb:(fun _ _ -> ()) in
  db

(** 打开/保存书籍记录 *)
let upsert_book (db : t) (book : Plugin_intf.book_handle) : unit =
  let sql = {sql|
    INSERT INTO books (id, title, author, file_path, total_pages)
    VALUES (?, ?, ?, ?, ?)
    ON CONFLICT(id) DO UPDATE SET
      title=excluded.title, author=excluded.author,
      file_path=excluded.file_path, total_pages=excluded.total_pages
  |sql} in
  let stmt = Sqlite3.prepare db sql in
  Sqlite3.bind stmt 1 (Sqlite3.Data.TEXT book.id);
  Sqlite3.bind stmt 2 (Sqlite3.Data.TEXT book.title);
  Sqlite3.bind stmt 3 (Sqlite3.Data.TEXT book.author);
  Sqlite3.bind stmt 4 (Sqlite3.Data.TEXT book.file_path);
  Sqlite3.bind stmt 5 (Sqlite3.Data.INT (Int64.of_int book.total_pages));
  let _ = Sqlite3.step stmt in
  Sqlite3.finalize stmt

(** 更新阅读进度 *)
let save_progress (db : t) (book_id : string) (page : int) : unit =
  let sql = "UPDATE books SET last_page = ? WHERE id = ?" in
  let stmt = Sqlite3.prepare db sql in
  Sqlite3.bind stmt 1 (Sqlite3.Data.INT (Int64.of_int page));
  Sqlite3.bind stmt 2 (Sqlite3.Data.TEXT book_id);
  let _ = Sqlite3.step stmt in
  Sqlite3.finalize stmt

(** 获取上次阅读进度 *)
let get_progress (db : t) (book_id : string) : int =
  let sql = "SELECT last_page FROM books WHERE id = ?" in
  let stmt = Sqlite3.prepare db sql in
  Sqlite3.bind stmt 1 (Sqlite3.Data.TEXT book_id);
  let result = ref 1 in
  (match Sqlite3.step stmt with
   | Sqlite3.Rc.ROW ->
       (match Sqlite3.column stmt 0 with
        | Sqlite3.Data.INT n -> result := Int64.to_int n
        | _ -> ())
   | _ -> ());
  Sqlite3.finalize stmt;
  !result

(** ── 高亮操作 ── *)

type highlight = {
  h_id : int;
  h_book_id : string;
  h_page : int;
  h_start_offset : int;
  h_end_offset : int;
  h_text : string;
  h_color : string;
  h_created_at : string;
}

let add_highlight (db : t) (book_id : string) (page : int)
                  (start_off : int) (end_off : int) (text : string) (color : string) : int =
  let sql = {sql|
    INSERT INTO highlights (book_id, page, start_offset, end_offset, text, color)
    VALUES (?, ?, ?, ?, ?, ?)
  |sql} in
  let stmt = Sqlite3.prepare db sql in
  Sqlite3.bind stmt 1 (Sqlite3.Data.TEXT book_id);
  Sqlite3.bind stmt 2 (Sqlite3.Data.INT (Int64.of_int page));
  Sqlite3.bind stmt 3 (Sqlite3.Data.INT (Int64.of_int start_off));
  Sqlite3.bind stmt 4 (Sqlite3.Data.INT (Int64.of_int end_off));
  Sqlite3.bind stmt 5 (Sqlite3.Data.TEXT text);
  Sqlite3.bind stmt 6 (Sqlite3.Data.TEXT color);
  let _ = Sqlite3.step stmt in
  Sqlite3.finalize stmt;
  Int64.to_int (Sqlite3.last_insert_rowid db)

let get_highlights_for_page (db : t) (book_id : string) (page : int) : highlight list =
  let sql = {sql|
    SELECT id, book_id, page, start_offset, end_offset, text, color, created_at
    FROM highlights
    WHERE book_id = ? AND page = ?
    ORDER BY start_offset
  |sql} in
  let stmt = Sqlite3.prepare db sql in
  Sqlite3.bind stmt 1 (Sqlite3.Data.TEXT book_id);
  Sqlite3.bind stmt 2 (Sqlite3.Data.INT (Int64.of_int page));
  let results = ref [] in
  let rec loop () =
    match Sqlite3.step stmt with
    | Sqlite3.Rc.ROW ->
        let h = {
          h_id = Int64.to_int (match Sqlite3.column stmt 0 with Sqlite3.Data.INT n -> n | _ -> 0L);
          h_book_id = match Sqlite3.column stmt 1 with Sqlite3.Data.TEXT s -> s | _ -> "";
          h_page = Int64.to_int (match Sqlite3.column stmt 2 with Sqlite3.Data.INT n -> n | _ -> 0L);
          h_start_offset = Int64.to_int (match Sqlite3.column stmt 3 with Sqlite3.Data.INT n -> n | _ -> 0L);
          h_end_offset = Int64.to_int (match Sqlite3.column stmt 4 with Sqlite3.Data.INT n -> n | _ -> 0L);
          h_text = match Sqlite3.column stmt 5 with Sqlite3.Data.TEXT s -> s | _ -> "";
          h_color = match Sqlite3.column stmt 6 with Sqlite3.Data.TEXT s -> s | _ -> "#FFFF00";
          h_created_at = match Sqlite3.column stmt 7 with Sqlite3.Data.TEXT s -> s | _ -> "";
        } in
        results := h :: !results;
        loop ()
    | _ -> ()
  in
  loop ();
  Sqlite3.finalize stmt;
  List.rev !results

let remove_highlight (db : t) (highlight_id : int) : unit =
  let sql = "DELETE FROM highlights WHERE id = ?" in
  let stmt = Sqlite3.prepare db sql in
  Sqlite3.bind stmt 1 (Sqlite3.Data.INT (Int64.of_int highlight_id));
  let _ = Sqlite3.step stmt in
  Sqlite3.finalize stmt

(** ── 笔记操作 ── *)

type note = {
  n_id : int;
  n_book_id : string;
  n_page : int;
  n_highlight_id : int option;
  n_content : string;
  n_created_at : string;
  n_updated_at : string;
}

let add_note (db : t) (book_id : string) (page : int)
             (highlight_id : int option) (content : string) : int =
  let sql = {sql|
    INSERT INTO notes (book_id, page, highlight_id, content)
    VALUES (?, ?, ?, ?)
  |sql} in
  let stmt = Sqlite3.prepare db sql in
  Sqlite3.bind stmt 1 (Sqlite3.Data.TEXT book_id);
  Sqlite3.bind stmt 2 (Sqlite3.Data.INT (Int64.of_int page));
  (match highlight_id with
   | Some hid -> Sqlite3.bind stmt 3 (Sqlite3.Data.INT (Int64.of_int hid))
   | None -> Sqlite3.bind stmt 3 Sqlite3.Data.NULL);
  Sqlite3.bind stmt 4 (Sqlite3.Data.TEXT content);
  let _ = Sqlite3.step stmt in
  Sqlite3.finalize stmt;
  Int64.to_int (Sqlite3.last_insert_rowid db)

let get_notes_for_page (db : t) (book_id : string) (page : int) : note list =
  let sql = {sql|
    SELECT id, book_id, page, highlight_id, content, created_at, updated_at
    FROM notes
    WHERE book_id = ? AND page = ?
    ORDER BY created_at DESC
  |sql} in
  let stmt = Sqlite3.prepare db sql in
  Sqlite3.bind stmt 1 (Sqlite3.Data.TEXT book_id);
  Sqlite3.bind stmt 2 (Sqlite3.Data.INT (Int64.of_int page));
  let results = ref [] in
  let rec loop () =
    match Sqlite3.step stmt with
    | Sqlite3.Rc.ROW ->
        let n = {
          n_id = Int64.to_int (match Sqlite3.column stmt 0 with Sqlite3.Data.INT n -> n | _ -> 0L);
          n_book_id = match Sqlite3.column stmt 1 with Sqlite3.Data.TEXT s -> s | _ -> "";
          n_page = Int64.to_int (match Sqlite3.column stmt 2 with Sqlite3.Data.INT n -> n | _ -> 0L);
          n_highlight_id = (match Sqlite3.column stmt 3 with
                            | Sqlite3.Data.INT n -> Some (Int64.to_int n)
                            | _ -> None);
          n_content = match Sqlite3.column stmt 4 with Sqlite3.Data.TEXT s -> s | _ -> "";
          n_created_at = match Sqlite3.column stmt 5 with Sqlite3.Data.TEXT s -> s | _ -> "";
          n_updated_at = match Sqlite3.column stmt 6 with Sqlite3.Data.TEXT s -> s | _ -> "";
        } in
        results := n :: !results;
        loop ()
    | _ -> ()
  in
  loop ();
  Sqlite3.finalize stmt;
  List.rev !results

let update_note (db : t) (note_id : int) (content : string) : unit =
  let sql = "UPDATE notes SET content = ?, updated_at = datetime('now') WHERE id = ?" in
  let stmt = Sqlite3.prepare db sql in
  Sqlite3.bind stmt 1 (Sqlite3.Data.TEXT content);
  Sqlite3.bind stmt 2 (Sqlite3.Data.INT (Int64.of_int note_id));
  let _ = Sqlite3.step stmt in
  Sqlite3.finalize stmt

(** ── 书签操作 ── *)

let add_bookmark (db : t) (book_id : string) (page : int) (label : string) : unit =
  let sql = "INSERT INTO bookmarks (book_id, page, label) VALUES (?, ?, ?)" in
  let stmt = Sqlite3.prepare db sql in
  Sqlite3.bind stmt 1 (Sqlite3.Data.TEXT book_id);
  Sqlite3.bind stmt 2 (Sqlite3.Data.INT (Int64.of_int page));
  Sqlite3.bind stmt 3 (Sqlite3.Data.TEXT label);
  let _ = Sqlite3.step stmt in
  Sqlite3.finalize stmt

let get_bookmarks (db : t) (book_id : string) : (int * string * string) list =
  let sql = "SELECT page, label, created_at FROM bookmarks WHERE book_id = ? ORDER BY page" in
  let stmt = Sqlite3.prepare db sql in
  Sqlite3.bind stmt 1 (Sqlite3.Data.TEXT book_id);
  let results = ref [] in
  let rec loop () =
    match Sqlite3.step stmt with
    | Sqlite3.Rc.ROW ->
        let page = match Sqlite3.column stmt 0 with Sqlite3.Data.INT n -> Int64.to_int n | _ -> 1 in
        let label = match Sqlite3.column stmt 1 with Sqlite3.Data.TEXT s -> s | _ -> "" in
        let created = match Sqlite3.column stmt 2 with Sqlite3.Data.TEXT s -> s | _ -> "" in
        results := (page, label, created) :: !results;
        loop ()
    | _ -> ()
  in
  loop ();
  Sqlite3.finalize stmt;
  List.rev !results

(** ── 设置操作 ── *)

let save_setting (db : t) (key : string) (value : string) : unit =
  let sql = {sql|
    INSERT INTO settings (key, value) VALUES (?, ?)
    ON CONFLICT(key) DO UPDATE SET value=excluded.value
  |sql} in
  let stmt = Sqlite3.prepare db sql in
  Sqlite3.bind stmt 1 (Sqlite3.Data.TEXT key);
  Sqlite3.bind stmt 2 (Sqlite3.Data.TEXT value);
  let _ = Sqlite3.step stmt in
  Sqlite3.finalize stmt

let load_setting (db : t) (key : string) : string option =
  let sql = "SELECT value FROM settings WHERE key = ?" in
  let stmt = Sqlite3.prepare db sql in
  Sqlite3.bind stmt 1 (Sqlite3.Data.TEXT key);
  let result = ref None in
  (match Sqlite3.step stmt with
   | Sqlite3.Rc.ROW ->
       (match Sqlite3.column stmt 0 with
        | Sqlite3.Data.TEXT s -> result := Some s
        | _ -> ())
   | _ -> ());
  Sqlite3.finalize stmt;
  !result

(** 关闭数据库 *)
let close (db : t) : unit =
  Sqlite3.db_close db
```

#### 文件：`storage/dune`

```ocaml
(library
  (name storage)
  (libraries sqlite3))
```

---

### 1.7 实现 Reader 插件

Reader 是核心插件，负责 EPUB 解析和页面渲染。EPUB 本质是一个 ZIP 包，内部是 XHTML + CSS。

#### EPUB 解析策略

EPUB 3 规范的核心解析流程：
1. 解压 ZIP → 找到 `META-INF/container.xml` → 定位 `content.opf`
2. 解析 `content.opf` → 提取元数据（书名、作者）和 spine（阅读顺序）
3. 按 spine 顺序加载每个 XHTML 文件
4. 渲染时将 HTML 内容按段落拆分 → 按当前字体大小和窗口宽度计算分页

#### 文件：`plugins/reader/epub_parser.ml`

```ocaml
(** EPUB 解析结果 *)
type epub_data = {
  title       : string;
  author      : string;
  chapters    : chapter list;
  total_chars : int;      (* 预估总字符数，用于进度计算 *)
}

and chapter = {
  c_title   : string;
  c_paragraphs : paragraph list;
}

and paragraph = {
  p_text : string;
  p_tag  : string;  (* "p", "h1", "h2", "h3", "blockquote" *)
}

(** 解析 EPUB 文件，返回结构化数据 *)
val parse : string (* file_path *) -> (epub_data, string) result
```

#### 实现要点（伪代码级说明，实际需引入 `zip` 和 `markup` 库）

```
解压文件 → 读取 container.xml → 找到 .opf 路径
→ 解析 OPF (XML) → 提取 <dc:title>, <dc:creator>, <spine>
→ 按 spine 顺序逐个解析 XHTML → 提取纯文本段落
→ 返回 epub_data 结构
```

具体实现中，建议使用 OCaml 的 `zip` 库解压，`markup` 库解析 HTML/XML。

#### 文件：`plugins/reader/paginator.ml`

将解析后的段落按屏幕尺寸分页：

```ocaml
type page = {
  page_num : int;
  paragraphs : paragraph list;  (* 本页包含的段落 *)
  chapter_title : string;       (* 所属章节标题 *)
}

(** 根据窗口高度、字体大小，将全部段落切分为页 *)
val paginate :
  paragraphs:paragraph list ->
  chapter_title:string ->
  line_height:int ->          (* 每行像素高度 *)
  lines_per_page:int ->       (* 每页最多行数 *)
  page list
```

#### 分页算法

```
初始化 pages = [], current_page_lines = 0, current_page_paras = []
for each paragraph:
    para_lines = ceil(paragraph_width / window_width)  (* 段落所需行数 *)
    if current_page_lines + para_lines > lines_per_page:
        push current_page → pages
        current_page_lines = para_lines
        current_page_paras = [paragraph]
    else:
        current_page_lines += para_lines
        add paragraph to current_page_paras
```

#### 文件：`plugins/reader/reader.ml`

Reader 插件的核心逻辑——实现 `PLUGIN` 签名：

```ocaml
open Plugin_intf
open Epub_parser
open Paginator
open Storage.Db

(** 插件内部状态 *)
type state = {
  mutable db : Db.t option;
  mutable epub : epub_data option;
  mutable pages : page list;
  mutable highlights : highlight list;
  mutable current_color : string;  (* 当前选中的高亮颜色 *)
  mutable book_id : string;        (* 当前打开的书籍 ID，用于 DB 查询 *)
  mutable current_page : int;      (* 跟踪当前页码，供 handle_request 使用 *)
}

let st = {
  db = None;
  epub = None;
  pages = [];
  highlights = [];
  current_color = "#FFFF00";  (* 默认黄色 *)
  book_id = "";
  current_page = 1;
}

(** 注入数据库句柄 —— 由 main.ml 在注册前调用 *)
let set_db (db : Db.t) =
  st.db <- Some db

let name = "Reader"
let version = "0.1.0"
let description = "EPUB 电子书阅读器核心插件"

(** ── 生命周期钩子 ── *)

let on_load (ctx : context) =
  (* Reader 插件加载时无需特殊操作 *)
  ()

let on_unload () =
  st.epub <- None;
  st.pages <- [];
  st.highlights <- []

let on_book_open (book : book_handle) =
  st.book_id <- book.id;
  (* 解析 EPUB 文件 *)
  (match Epub_parser.parse book.file_path with
   | Ok epub ->
       st.epub <- Some epub;
       (* 将所有章节的段落打平，然后分页 *)
       let all_paragraphs = List.concat_map (fun ch ->
         ch.c_paragraphs
       ) epub.chapters in
       let first_chapter_title =
         match epub.chapters with
         | [] -> ""
         | ch :: _ -> ch.c_title
       in
       st.pages <- Paginator.paginate
         ~paragraphs:all_paragraphs
         ~chapter_title:first_chapter_title
         ~line_height:20
         ~lines_per_page:40;
       (* 恢复上次阅读进度：设置 target_page 让内核在加载完后跳转 *)
       (match st.db with
        | Some db ->
            let last_page = Db.get_progress db book.id in
            if last_page > 1 then
              (* 不能直接调用 go_to_page，通过 context 请求内核跳转 *)
              (* 注意：这里拿不到 context，实际实现需要在内核 open_book
                 结束后检查书的状态。详见 kernel.ml 的 open_book 实现 *)
              ()
        | None -> ())
   | Error msg ->
       Printf.eprintf "[Reader] failed to parse EPUB: %s\n%!" msg)

let on_page_change (page : page_number) =
  st.current_page <- page;
  (* 翻页时：从 DB 加载当前页的高亮 *)
  (match st.db with
   | Some db ->
       st.highlights <- Db.get_highlights_for_page db st.book_id page
   | _ -> ());
  (* 自动保存进度 *)
  (match st.db with
   | Some db ->
       Db.save_progress db st.book_id page
   | _ -> ())

let on_text_select (text : string) (start_off : int) (end_off : int) =
  (* 选中文本时不做持久化，由用户点击"高亮"按钮触发 *)
  ()

let on_app_close () =
  (* 退出时保存最终进度 *)
  (match st.db with
   | Some db ->
       Db.save_progress db st.book_id st.current_page
   | _ -> ())

(** ── UI 贡献点 ── *)

let sidebar_widget (ctx : context) : Bogue.Layout.t option =
  (* 返回目录列表作为侧边栏 widget *)
  match st.epub with
  | None -> None
  | Some epub ->
      (* 遍历 epub.chapters，为每章创建一个可点击的标签 *)
      (* Bogue 伪代码：
         let items = List.map (fun ch ->
           let label = Bogue.Widget.label ch.c_title in
           let button = Bogue.Widget.button label
             ~action:(fun () ->
               (* 跳转到该章节第一页 *)
               (* 查找 ch 对应的起始页码... *)
             ) in
           button
         ) epub.chapters in
         Some (Bogue.Layout.flat ~name:"toc" items)
      *)
      (* 实际实现需要计算每个章节对应的起始页码 *)
      None  (* 占位 *)

let toolbar_buttons () : (string * (unit -> unit)) list =
  [
    ("书签", fun () ->
       match st.epub, st.db with
       | Some epub, Some db ->
           (* 获取当前页号并保存书签 *)
           ()
       | _ -> ());
    ("高亮", fun () ->
       match st.db with
       | Some db ->
           (* 将当前选中文本保存为高亮 *)
           ()
       | _ -> ());
  ]

let menu_items () : (string * (unit -> unit)) list =
  [
    ("打开...", fun () ->
       (* 触发文件选择对话框，打开 EPUB *)
       ());
    ("导出笔记...", fun () ->
       (* 导出所有笔记为 Markdown *)
       ());
  ]

(** ── 数据导出 ── *)

let handle_request (req : string) : string option =
  match String.split_on_char ':' req with
  | ["get_current_page"] ->
      (match st.epub with
       | Some _ -> Some (string_of_int st.current_page)
       | None -> None)
  | ["get_toc"] ->
      (match st.epub with
       | Some epub ->
           let toc = List.map (fun ch ->
             Printf.sprintf {|{"title":"%s"}|} ch.c_title
           ) epub.chapters in
           Some ("[" ^ String.concat "," toc ^ "]")
       | None -> None)
  | _ -> None

(** ── 将 Reader 包装为 PLUGIN 模块 ── *)
(* 这个包装在 reader_plugin.ml 中完成 *)
```

#### 文件：`plugins/reader/reader_plugin.ml`

薄包装层，导出满足 `PLUGIN` 签名的模块：

```ocaml
(** 阶段一：静态 Functor 组合用 *)
(** 供 Dynlink 动态加载时查找的值 *)
let plugin : (module Plugin_intf.PLUGIN) = (module Reader)

(** 不加签名限定，暴露 Reader 的全部函数（含 set_db 等初始化钩子） *)
module P = struct
  include Reader
end
```

**注意**：阶段一只需 `reader_plugin.ml` 导出模块签名。阶段二动态加载时，需要在此文件中额外导出 `(module PLUGIN)` 供 `Dynlink` 使用。

#### 文件：`plugins/reader/dune`

```ocaml
(library
  (name reader)
  (libraries kernel storage zip markup))
```

---

### 1.8 实现 Notes 插件

#### 文件：`plugins/notes/notes.ml`

```ocaml
open Plugin_intf
open Storage.Db

type state = {
  mutable db : Db.t option;
  mutable notes : Db.note list;      (* 当前页的笔记 *)
  mutable book_id : string;
  mutable current_page : int;
}

let st = {
  db = None;
  notes = [];
  book_id = "";
  current_page = 1;
}

let name = "Notes"
let version = "0.1.0"
let description = "段落批注和高亮笔记插件"

(** 注入数据库句柄 —— 由 main.ml 在注册前调用 *)
let set_db (db : Db.t) =
  st.db <- Some db

(* ── 生命周期 ── *)

let on_load (ctx : context) = ()

let on_unload () =
  st.notes <- []

let on_book_open (book : book_handle) =
  st.book_id <- book.id

let on_page_change (page : page_number) =
  st.current_page <- page;
  (* 从 DB 加载当前页的笔记 *)
  (match st.db with
   | Some db ->
       st.notes <- Db.get_notes_for_page db st.book_id page
   | None -> ())

let on_text_select (_text : string) (_start_off : int) (_end_off : int) =
  (* 文本选中时不自动做任何事，等待用户点击"添加批注" *)
  ()

let on_app_close () = ()

(* ── UI ── *)

let sidebar_widget (ctx : context) : Bogue.Layout.t option =
  (* 返回笔记列表作为侧边栏标签页 *)
  if st.notes = [] then None
  else
    (* Bogue 伪代码：创建一个垂直排列的笔记卡片列表
       let items = List.map (fun note ->
         let text = Bogue.Widget.rich_text note.n_content in
         let card = Bogue.Widget.frame ~style:`Raised text in
         card
       ) st.notes in
       Some (Bogue.Layout.flat ~name:"notes_list" items)
    *)
    None  (* 占位 *)

let toolbar_buttons () : (string * (unit -> unit)) list =
  [
    ("添加批注", fun () ->
       match st.db with
       | Some db ->
           (* 弹出批注输入框，保存到 DB *)
           ()
       | None -> ());
  ]

let menu_items () : (string * (unit -> unit)) list =
  [
    ("导出笔记 (Markdown)", fun () ->
       (* 导出当前书籍所有笔记为 Markdown 文件 *)
       ());
    ("导出笔记 (PDF)", fun () ->
       ());
  ]

(* ── 数据导出 ── *)

let handle_request (req : string) : string option =
  match String.split_on_char ':' req with
  | ["get_highlights"; page_str] ->
      let page = int_of_string_opt page_str |> Option.value ~default:st.current_page in
      (match st.db with
       | Some db ->
           let highlights = Db.get_highlights_for_page db st.book_id page in
           let json_items = List.map (fun h ->
             Printf.sprintf {|{"id":%d,"text":"%s","color":"%s"}|}
               h.h_id h.h_text h.h_color
           ) highlights in
           Some ("[" ^ String.concat "," json_items ^ "]")
       | None -> None)
  | ["get_notes"; page_str] ->
      let page = int_of_string_opt page_str |> Option.value ~default:st.current_page in
      (match st.db with
       | Some db ->
           let notes = Db.get_notes_for_page db st.book_id page in
           let json_items = List.map (fun n ->
             Printf.sprintf {|{"id":%d,"content":"%s"}|}
               n.n_id n.n_content
           ) notes in
           Some ("[" ^ String.concat "," json_items ^ "]")
       | None -> None)
  | _ -> None
```

#### 文件：`plugins/notes/notes_plugin.ml`

```ocaml
(** 供 Dynlink 动态加载时查找的值 *)
let plugin : (module Plugin_intf.PLUGIN) = (module Notes)

(** 不加签名限定，暴露 Notes 的全部函数（含 set_db 等初始化钩子） *)
module P = struct
  include Notes
end
```

#### 文件：`plugins/notes/dune`

```ocaml
(library
  (name notes)
  (libraries kernel storage))
```

---

### 1.9 实现 GUI 层

GUI 层负责：创建 Bogue 窗口、组装三栏布局、响应键盘/鼠标事件、模式切换。

#### 文件：`gui/styles.ml`

```ocaml
(** 主题定义 *)
type theme = {
  bg_color       : int * int * int;   (* RGB *)
  text_color     : int * int * int;
  accent_color   : int * int * int;
  sidebar_bg     : int * int * int;
  statusbar_bg   : int * int * int;
  highlight_colors : string list;     (* 可选高亮颜色 *)
}

let light_theme = {
  bg_color       = (255, 255, 255);
  text_color     = (30, 30, 30);
  accent_color   = (70, 130, 180);    (* 钢蓝色 *)
  sidebar_bg     = (245, 245, 245);
  statusbar_bg   = (240, 240, 240);
  highlight_colors = ["#FFFF00"; "#FFB6C1"; "#90EE90"; "#87CEEB"];
}

let dark_theme = {
  bg_color       = (30, 30, 30);
  text_color     = (220, 220, 220);
  accent_color   = (100, 160, 220);
  sidebar_bg     = (40, 40, 40);
  statusbar_bg   = (50, 50, 50);
  highlight_colors = ["#B8860B"; "#CD5C5C"; "#228B22"; "#4682B4"];
}

let get_theme (mode : [`Light | `Dark]) : theme =
  match mode with
  | `Light -> light_theme
  | `Dark  -> dark_theme

(** 布局常量 *)
let default_leftbar_width  = 200
let default_rightbar_width = 250
let toolbar_height         = 40
let statusbar_height       = 30
let min_sidebar_width      = 150
let max_sidebar_width      = 400
```

#### 文件：`gui/main_window.ml`

```ocaml
open Styles

(** 布局模式 *)
type layout_mode =
  | Reading       (* 模式一：沉浸阅读，三栏 *)
  | NoteTaking    (* 模式二：笔记模式，双栏 *)
  | Classroom     (* 模式三：课堂模式 *)

(** 主窗口状态 *)
type window_state = {
  mutable mode : layout_mode;
  mutable left_visible : bool;
  mutable right_visible : bool;
  mutable left_width : int;
  mutable right_width : int;
}

(** 创建主窗口布局 *)
let build_layout (kernel : Kernel.t) (state : window_state) : Bogue.Layout.t =
  let ctx = Kernel.get_ctx kernel in
  let theme = get_theme ctx.Plugin_intf.theme in

  (* ── 菜单栏 ── *)
  let menu_items = [
    ("文件", [
      ("打开...", fun () -> ());
      ("关闭", fun () -> Kernel.shutdown kernel; exit 0);
    ]);
    ("视图", [
      ("沉浸阅读", fun () -> state.mode <- Reading);
      ("笔记模式", fun () -> state.mode <- NoteTaking);
      ("课堂模式", fun () -> state.mode <- Classroom);
    ]);
    ("插件", Kernel.collect_menu_items kernel);
  ] in
  let menubar = (* Bogue.Menu.create menu_items *) () in

  (* ── 工具栏 ── *)
  let toolbar_buttons =
    ("🌙", fun () -> Kernel.toggle_theme kernel) ::
    Kernel.collect_toolbar_buttons kernel
  in
  let toolbar = (* Bogue.Layout.flat (List.map make_button toolbar_buttons) *) () in

  (* ── 主体三栏 ── *)
  let left_panel =
    if not state.left_visible then None
    else
      let tabs = Kernel.collect_sidebar_widgets kernel in
      (* Bogue.Layout.tabs tabs *)
      None  (* 占位 *)
  in

  let center_reader =
    (* 阅读区域 —— Reader 插件独占
       Bogue.Layout 占满剩余空间 *)
    None  (* 占位 *)
  in

  let right_panel =
    if not state.right_visible then None
    else
      (* 笔记上下文面板 —— Notes 插件贡献
         Bogue.Layout.split 上下分屏 *)
      None  (* 占位 *)
  in

  (* ── 状态栏 ── *)
  let statusbar =
    let page_info = match ctx.Plugin_intf.current_book with
      | Some book ->
          Printf.sprintf "第 %d / %d 页   %s"
            ctx.Plugin_intf.current_page book.total_pages book.title
      | None -> "未打开书籍"
    in
    (* Bogue.Widget.label page_info *)
    ()
  in

  (* 组合所有区域 *)
  (* Bogue.Layout.split 嵌套：
     Layout.tower [
       menubar;
       toolbar;
       三栏主体;
       statusbar;
     ]
  *)
  failwith "TODO: Bogue layout assembly"
```

#### 实际 Bogue 实现参考

Bogue 使用 immediate-mode 风格，典型的主循环结构：

```ocaml
(* 伪代码 —— Bogue 的主循环结构 *)
let run_app (kernel : Kernel.t) =
  (* 创建窗口 *)
  let open Bogue in
  let width, height = (1200, 800) in
  let _ = Sdl.init [`Video] in  (* tsdl 的 SDL 初始化 *)
  (* Bogue 的 mainloop:
     let rec loop () =
       let event = Bogue.poll_event () in
       match event with
       | `Quit -> Kernel.shutdown kernel
       | `Key (`Page_down) -> (* 翻下一页 *)
       | `Key (`Page_up)   -> (* 翻上一页 *)
       | _ -> ();
       (* 每帧重新构建布局（immediate mode） *)
       let layout = build_layout kernel in
       Bogue.refresh layout;
       loop ()
     in
     loop ()
  *)
  ()
```

#### 文件：`gui/dune`

```ocaml
(library
  (name gui)
  (libraries bogue tsdl kernel))
```

---

### 1.10 实现主入口

#### 文件：`main/main.ml`

阶段一使用静态 Functor 组合，直接在代码中 `register` 所有插件：

```ocaml
open Kernel
open Reader_plugin
open Notes_plugin

(** 获取数据目录路径（跨平台） *)
let get_data_dir () =
  match Sys.getenv_opt "EBOOK_READER_DATA" with
  | Some p -> p
  | None ->
      (* Windows: %APPDATA%/ebook-reader
         macOS:   ~/Library/Application Support/ebook-reader
         Linux:   ~/.local/share/ebook-reader *)
      let home = Sys.getenv "HOME" in
      Filename.concat home ".local/share/ebook-reader"

let () =
  (* 初始化数据库 *)
  let data_dir = get_data_dir () in
  (* Windows 上 mkdir_p 不可用时可改用 Sys.command "mkdir ..." *)
  let _ = try Unix.mkdir_p data_dir 0o755
          with _ -> Sys.command (Printf.sprintf "mkdir -p \"%s\"" data_dir) |> ignore
  in
  let db_path = Filename.concat data_dir "data.db" in
  let db = Storage.Db.init db_path in

  (* 关联数据库到各插件（set_db 必须在 register 之前调用） *)
  Reader.P.set_db db;
  Notes.P.set_db db;

  (* 创建内核 *)
  let kernel = Kernel.create () in

  (* 静态注册插件 *)
  Kernel.register kernel (module Reader.P);
  Kernel.register kernel (module Notes.P);
  (* 未来阶段一可继续添加 Quiz.P *)

  (* 恢复上次设置 *)
  (match Storage.Db.load_setting db "theme" with
   | Some "dark" -> Kernel.toggle_theme kernel
   | _ -> ());

  (* 启动 GUI *)
  Gui.Main_window.run_app kernel
```

#### 文件：`main/dune`

```ocaml
(executable
  (name main)
  (libraries kernel reader notes gui storage))
```

---

### 1.11 阶段一验证清单

完成以下所有项，阶段一才算结束：

| # | 验证项 | 方法 |
|---|--------|------|
| 1 | `dune build` 编译无错误 | 终端运行 `dune build` |
| 2 | 应用窗口能正常启动 | `dune exec main` |
| 3 | 菜单栏和工具栏正常渲染 | 目视检查 |
| 4 | 三栏布局正常显示（默认 200 + ~800 + 250） | 目视检查 |
| 5 | 能通过"文件 → 打开"选择并打开 EPUB | 操作验证 |
| 6 | EPUB 内容正确渲染在阅读区 | 目视检查 |
| 7 | ← → 翻页、PageUp/PageDown 切章、滚轮翻页、F10/F11/F12 | 操作验证 |
| 8 | 底部状态栏正确显示页码和总页数 | 目视检查 |
| 9 | 鼠标拖选文本 → 弹出高亮/批注迷你工具栏 | 操作验证 |
| 10 | 高亮后关闭应用再打开，高亮仍在 | 持久化验证 |
| 11 | 批注保存后关闭应用再打开，批注仍在 | 持久化验证 |
| 12 | 侧栏一键收起 / 展开功能正常 | 操作验证 |
| 13 | 暗色模式切换正常（🌙 按钮） | 操作验证 |
| 14 | 关闭应用不崩溃、数据不丢失 | 反复启动/关闭 |

---

## 二、技术验证（PoC）

在投入阶段二之前，完成以下两项验证。**每项都应在一个独立的小项目中验证，不要混入主项目。**

### 2.1 PoC-A：动态加载分发体积验证

#### 目标

实测 `ocaml_plugin` 分发方案的实际体积，决定走字节码还是原生代码路线。

#### 步骤

```bash
# 1. 创建独立测试项目
mkdir /tmp/plugin-poc && cd /tmp/plugin-poc

# 2. 创建一个最小插件（10 行代码）
cat > plugin.ml << 'EOF'
let name = "test_plugin"
let version = "0.1.0"
let description = "poc"
let on_load () = print_endline "loaded"
let on_unload () = print_endline "unloaded"
EOF

# 同时创建 .mli 接口文件
cat > plugin.mli << 'EOF'
val name : string
val version : string
val description : string
val on_load : unit -> unit
val on_unload : unit -> unit
EOF

# 3. 编译为字节码，测量体积
ocamlc -c plugin.mli plugin.ml
# 记录 .cmo 文件大小

# 4. 编译为原生码，测量体积
ocamlopt -c plugin.mli plugin.ml
# 记录 .cmx + .o 文件大小

# 5. 模拟"用户机器"环境：只装 ocamlrun（~2MB）vs ocamlopt（~200MB+）
# 在干净的 Docker 镜像中测试
docker run -it --rm ocaml/opam:ubuntu-22.04-ocaml-5.2 bash
# 在容器中测试两种加载方式
```

#### 通过标准

- 字节码方案：运行时总依赖 < 10MB，能在仅有 `ocamlrun` 的机器上运行
- 原生码方案：能在仅有 `ocamlrun` + `dynlink` 的机器上加载预编译的 `.cmxs`
- **如果两者均不满足**（如必须完整编译器），则退回静态 Functor 方案

### 2.2 PoC-B：PDF 渲染可行性验证

#### 目标

确认 OCaml 能否以可接受的成本渲染 PDF 页面。

#### 步骤

```
方案 1 —— 绑定 Poppler：
1. 写一个最小 CTypes 绑定：打开 PDF → 渲染第 N 页 → 返回 RGBA 像素数组
2. 将像素数组喂给 Bogue 的 Image/Texture 组件显示
3. 评估：绑定工作量、跨平台可用性

方案 2 —— 调用系统 PDF 阅读器：
1. macOS: open -a Preview file.pdf
2. Linux: xdg-open file.pdf / evince file.pdf
3. Windows: start file.pdf
4. 评估：用户体验是否可接受

方案 3 —— WebView + pdf.js：
1. 调查 OCaml 是否有可用的 WebView 绑定
2. 如果没有，评估自行绑定的工作量
```

#### 通过标准

- 方案 1：能在屏幕上显示至少一页 PDF，且绑定代码量 < 500 行 OCaml
- 方案 2：作为降级方案接受，但需文档明确说明
- 方案 3：如果有现成绑定则优先

---

## 三、阶段二：动态加载

**前置条件**：PoC-A 通过。

### 3.1 为每个插件增加导出函数

在已有的 `*_plugin.ml` 文件中，增加供 `Dynlink` 使用的导出：

#### 修改：`plugins/reader/reader_plugin.ml`

```ocaml
(** 这个值供 Dynlink.loadfile 查找 *)
let plugin : (module Plugin_intf.PLUGIN) = (module Reader.P)

(* 保留原有模块供阶段一兼容 *)
module P : Plugin_intf.PLUGIN = struct
  include Reader
end
```

`notes_plugin.ml` 同理。

### 3.2 实现 Dynamic_loader 模块

#### 文件：`loader/dynamic_loader.ml`

```ocaml
(** 扫描并加载 plugins/ 目录下的所有插件 *)
val scan_and_load : plugin_dir:string -> kernel:Kernel.t -> unit

(** 编译单个 .ml 源文件并动态加载 *)
val compile_and_load : source_path:string -> kernel:Kernel.t ->
                       (module Plugin_intf.PLUGIN, string) result

(** 卸载指定插件 *)
val unload_plugin : name:string -> kernel:Kernel.t -> unit

(** 监听 plugins/ 目录的文件系统变化，自动热加载 *)
val watch_directory : plugin_dir:string -> kernel:Kernel.t -> unit
```

#### 实现策略

```ocaml
let compile_and_load ~source_path ~kernel =
  (* 1. 调用 ocaml_plugin 编译 .ml → .cmo / .cmxs *)
  (* 2. 使用 Dynlink.loadfile 加载编译产物 *)
  (* 3. 从加载的模块中提取 plugin 值（(module PLUGIN)）*)
  (* 4. 调用 Kernel.register 注册 *)
  (* 5. 刷新 UI *)

let scan_and_load ~plugin_dir ~kernel =
  (* 1. 列出 plugin_dir 下所有子目录 *)
  (* 2. 每个子目录检查是否有 plugin.ml 或已编译的 plugin.cmxs *)
  (* 3. 未编译的 → 调用 compile_and_load *)
  (* 4. 已编译且未修改 → 直接 loadfile *)
  (* 5. 已编译但源码有更新 → 重新编译 *)
```

#### 热加载实现

```ocaml
let watch_directory ~plugin_dir ~kernel =
  (* 使用 inotify (Linux) / FSEvents (macOS) / ReadDirectoryChangesW (Windows)
     监听 plugins/ 目录变化 *)
  (* OCaml 生态中可用 irmin-watcher 或直接调用 OS API *)
  (* 检测到新文件 → compile_and_load *)
  (* 检测到文件修改 → 提示用户重启或自动重载 *)
```

#### 文件：`loader/dune`

```ocaml
(library
  (name loader)
  (libraries ocaml_plugin dynlink findlib.dynload kernel))
```

### 3.3 修改主入口支持双模式

#### 修改：`main/main.ml`

```ocaml
(** 编译时通过环境变量控制模式 *)
let mode =
  match Sys.getenv_opt "EBOOK_READER_MODE" with
  | Some "dynamic" -> `Dynamic
  | _ -> `Static

let () =
  let data_dir = get_data_dir () in
  let _ = try Unix.mkdir_p data_dir 0o755
          with _ -> Sys.command (Printf.sprintf "mkdir -p \"%s\"" data_dir) |> ignore
  in
  let db = Storage.Db.init (Filename.concat data_dir "data.db") in
  let kernel = Kernel.create () in

  (match mode with
   | `Static ->
       Reader.P.set_db db;
       Notes.P.set_db db;
       Kernel.register kernel (module Reader.P);
       Kernel.register kernel (module Notes.P);
   | `Dynamic ->
       let plugin_dir = Filename.concat data_dir "plugins" in
       Dynamic_loader.scan_and_load ~plugin_dir ~kernel;
       Dynamic_loader.watch_directory ~plugin_dir ~kernel);

  Gui.Main_window.run_app kernel
```

### 3.4 阶段二验证清单

| # | 验证项 |
|---|--------|
| 1 | 将 reader 插件编译为 `.cmxs` 放入 `plugins/`，启动应用后自动加载 |
| 2 | 在应用运行时，将一个新插件 `.cmxs` 复制到 `plugins/`，UI 自动更新 |
| 3 | 插件加载失败时（语法错误/依赖缺失），应用不崩溃，显示错误提示 |
| 4 | 卸载插件后，其 UI 组件立即从界面移除 |

---

## 四、阶段三：插件市场与分发

### 4.1 插件市场 UI

#### 新建：`plugins/marketplace/` 目录

```ocaml
(** 作为内置插件实现，随应用分发 *)
module Marketplace : Plugin_intf.PLUGIN = struct
  let name = "Marketplace"
  let version = "1.0.0"
  let description = "浏览和安装社区插件"

  (* ── 生命周期钩子 ── *)
  let on_load _ctx = ()
  let on_unload () = ()
  let on_book_open _book = ()
  let on_page_change _page = ()
  let on_text_select _text _start _end_off = ()
  let on_app_close () = ()

  (* ── UI 贡献点 ── *)
  let sidebar_widget _ctx = None
  let toolbar_buttons () = []

  let menu_items () = [
    ("插件市场", fun () ->
       (* 弹出模态窗口，显示插件列表 *)
       ());
  ]

  (* ── 数据导出 ── *)
  let handle_request _req = None
end
```

#### 市场 UI 布局

```
┌─────────────────────────────────────────────┐
│  插件市场                           [✕ 关闭] │
├─────────────────────────────────────────────┤
│  🔍 搜索插件...                              │
├──────────────────┬──────────────────────────┤
│  可用插件列表      │  插件详情                 │
│                  │                          │
│  📖 Reader       │  名称：AI Assistant       │
│    已安装 v1.0   │  版本：0.2.0              │
│                  │  作者：@someone           │
│  📝 Notes        │                          │
│    已安装 v1.0   │  在侧边栏嵌入 AI 问答面板   │
│                  │  支持本地模型和云端 API     │
│  🤖 AI Assistant │                          │
│    [安装]        │  [安装]  [查看源码]        │
│                  │                          │
│  📊 Analytics    │                          │
│    [安装]        │                          │
└──────────────────┴──────────────────────────┘
```

### 4.2 插件下载器

#### 文件：`loader/plugin_downloader.ml`

```ocaml
(** 从远程仓库下载插件源码包 *)
val download_plugin : repo_url:string -> plugin_name:string -> version:string ->
                      (string, string) result
  (** 返回下载到本地的路径 *)

(** 验证校验和 *)
val verify_checksum : path:string -> expected_sha256:string -> bool

(** 解压 tar.gz / zip *)
val extract_package : archive_path:string -> dest_dir:string -> unit
```

实现依赖 `cohttp-lwt-unix` 进行 HTTP 下载，下载后验证 SHA256，防止篡改。

### 4.3 插件缓存与版本管理

#### 文件：`loader/plugin_cache.ml`

```ocaml
(** 插件元数据缓存 *)
type cache_entry = {
  name : string;
  version : string;
  installed_at : float;
  source_hash : string;
  compiled_path : string;
  dependencies : (string * string) list;  (* (name, version_constraint) *)
  enabled : bool;
}

(** 检查更新 *)
val check_updates : repo_url:string -> installed:cache_entry list ->
                    (string * string * string) list  (* (name, current_ver, latest_ver) *)

(** 回滚到上一版本 *)
val rollback : name:string -> unit
```

### 4.4 跨平台打包

#### macOS `.app` Bundle

```bash
# 目录结构
ebook-reader.app/
└── Contents/
    ├── Info.plist
    ├── MacOS/
    │   └── ebook_reader          # 主可执行文件
    ├── Frameworks/
    │   ├── libSDL2.dylib
    │   ├── libSDL2_ttf.dylib
    │   └── libsqlite3.dylib
    └── Resources/
        ├── assets/
        └── plugins/               # 预装插件

# Info.plist 关键项
# NSHighResolutionCapable = true  （Retina 适配）
```

#### Windows 安装包

使用 NSIS 或 WiX 打包：
- `ebook_reader.exe`
- `SDL2.dll`, `SDL2_ttf.dll`, `sqlite3.dll`
- `plugins/` 目录

#### Linux

- AppImage（推荐，单文件分发）
- 或 deb/rpm 包

### 4.5 阶段三验证清单

| # | 验证项 |
|---|--------|
| 1 | 插件市场窗口能打开并显示远程插件列表 |
| 2 | 点击"安装"后自动下载、编译、加载插件 |
| 3 | 已安装插件检测到新版本，提示更新 |
| 4 | SHA256 校验失败时拒绝安装 |
| 5 | 至少在一个平台（macOS 优先）成功打包并运行 |

---

## 五、阶段四：课堂生态

### 5.1 Sync 同步插件

```ocaml
(** 通信协议：WebSocket（基于 cohttp + websocket 库的实时连接）*)

(* 教师端：发布定位信标 *)
type beacon = {
  teacher_id : string;
  book_id : string;
  page : int;
  highlight_ranges : (int * int * string) list;  (* (start, end, color) *)
  timestamp : float;
}

(* 学生端：接收信标 → 自动跳转 + 渲染同步高亮 *)
let on_beacon_received (b : beacon) =
  Kernel.go_to_page kernel b.page;
  (* 以浮层渲染教师的高亮 *)
  render_overlay_highlights b.highlight_ranges
```

#### 实现要点

- WebSocket 客户端使用 `websocket` 库（搭配 `cohttp` + `lwt`，通过 HTTP Upgrade 建立连接）
- 教师端：每次翻页/高亮 → 自动广播 beacon
- 学生端：收到 beacon → 检查 `book_id` 是否匹配 → 跳转 + 浮层渲染
- 断线重连机制：指数退避，最多重试 5 次

### 5.2 AI 助手插件

```ocaml
(** AI 问答插件架构 *)

(* 支持两种后端 *)
type ai_backend =
  | Local of { model_path : string }      (* 本地 GGUF 模型 *)
  | Cloud of { api_key : string; endpoint : string }

(* 问答流程 *)
let ask (ctx : context) (question : string) =
  let context_text = get_paragraphs_around (ctx.current_book, ctx.current_page) in
  let prompt = Printf.sprintf
    "你是一个学习助手。以下是一本教材的段落：\n\n%s\n\n学生的问题：%s\n\n请基于教材内容回答。"
    context_text question
  in
  send_to_ai_backend prompt
```

#### 右键菜单集成

选中文本 → 右键 → "问 AI 这本书" → 触发 `ask(context, selected_text)`

### 5.3 Quiz 测验插件（增强）

```ocaml
(** 题型支持 *)
type question =
  | SingleChoice of { options : string list; answer : int }
  | MultiChoice  of { options : string list; answers : int list }
  | TrueFalse    of { answer : bool }
  | FillBlank    of { answer : string; tolerance : string option }

(** 测验结果统计 *)
type quiz_result = {
  total : int;
  correct : int;
  time_spent : float;
  incorrect_questions : (question * string) list;  (* (题目, 用户答案) *)
}
```

#### 数据存储

测验数据以 JSON 文件形式加载（教师分发），学生答案保存到 SQLite。

### 5.4 WebSocket 服务器（可选）

如果需要本地课堂通信：

```ocaml
(** 使用 Cohttp + Lwt 搭建轻量 WebSocket 服务器 *)
(* 教师端启动服务器，学生端通过局域网 IP 连接 *)

(* 协议：JSON over WebSocket *)
type message =
  | Beacon of beacon
  | QuizStart of { quiz_id : string; questions : question list }
  | QuizAnswer of { quiz_id : string; student_id : string; answers : int list }
  | Discussion of { student_id : string; message : string; page : int }
```

---

## 附录 A：常用命令速查

```bash
# 开发
dune build                           # 编译全部
dune build --watch                   # 监听模式，自动重编译
./_build/default/main/main.exe       # Windows 运行（构建后先按 build-windows.md 拷 DLL）
dune utop kernel                     # 在 REPL 中加载 kernel 模块

# 测试
dune runtest                         # 运行所有测试
dune build @doc                      # 生成文档

# 格式化
opam install ocamlformat
dune build @fmt --auto-promote       # 自动格式化所有代码

# 打包
dune build --profile=release         # 优化编译
```

## 附录 B：依赖库版本锁定

```bash
# 在 opam switch 中锁定依赖版本
opam pin add bogue 0.2.0
opam pin add tsdl 1.1.0
opam pin add sqlite3 5.1.0
```

## 附录 C：常见坑

1. **Bogue 窗口大小改变时**：不能依赖 Bogue 的 tower/flat 比例缩放（多级嵌套后子房间会停在初始尺寸，`resize` 比例失效）。当前实现（`gui/main_window.ml` 的 `build_layout`）手动计算菜单栏、工具栏、正文行、状态栏及正文区各部件的像素尺寸/位置，挂在 `body_row` 的 `on_resize` 上；拖动时每 50ms 即时重排当前章节，停止 250ms 后全书防抖重排。`refresh_toc` 会通过 `Layout.replace_room` 换掉目录房间，而 `replace_room` 不复制旧房间尺寸：替换后要再次调用 `apply_window_layout`，且布局时必须用 `Layout.get_rooms body_row` 取当前子房间，不能缓存替换前的目录引用。不要按旧方案在 resize 回调里 `Layout.replace_room` 替换阅读区（会丢失位置和回调链，正文空白），也不要换掉 `body_row` 的 resize 回调。
2. **状态栏（窗口最底行）**：不用 `Widget.label`（单行，长书名会被右边缘裁掉），改用阅读引擎画布（`Engine.create_canvas` + `Engine.render_page`）。`apply_window_layout` 先按窗口宽度让 `Engine.layout_text` 逐字换行，状态栏高度 = 行数 × `line_skip`（最小 30），再据此计算正文行高度；`refresh_statusbar` 发现高度变化时调用 `relayout_ref` 重新布局。状态栏字体用阅读区字体（`reader_font_path ()`），不要用 `Engine.ui_font_path`：`assets/fonts/NotoSansSC-Regular.ttf` 是截断文件（表目录里 `glyf`/`gvar` 偏移超过文件末尾），SDL_ttf 能加载并返回正确尺寸的 surface，但字形全是透明的，状态栏会显示为空白。换字体文件后可以再考虑用内置 UI 字体。
3. **工具栏（Bogue `flat` 嵌套）**：`Layout.flat` 创建时会把它子房间的 `resize` 换成比例缩放，`Layout.disable_resize` 必须在外层 flat 包装完成之后再调用一次，否则窗口缩放时工具栏控件会被拉宽。组间分隔线用 `Widget.label "|"` 而不是 `Widget.box`：Box 的纹理在窗口缩放后可能不重绘，Label 会正常重绘。`toolbar_row` 的布局背景在缩放后也可能失效，`apply_window_layout` 里用 `Layout.set_background` 重新设置一次以强制重绘。
4. **EPUB 编码**：部分 EPUB 使用 GB2312/Latin-1 编码，需要检测并转码为 UTF-8
5. **SQLite3 线程安全**：OCaml 的 `sqlite3` 绑定通常是单线程模式。如果未来引入 Lwt 异步，需要用 `sqlite3` 的串行化模式或给每个线程独立连接
6. **macOS 签名**：分发时需要 `codesign` + 公证（notarization），否则 Gatekeeper 会拦截
7. **Windows 路径**：`/` 和 `\` 的混用问题，始终用 `Filename.concat` 拼接路径
