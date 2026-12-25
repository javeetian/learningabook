# 书籍格式静态插件工作计划

**状态**：阶段 0–3 已完成（2026-12-21）；MOBI / AZW / KF8、FB2、RTF、HTML、MD、TXT、Org mode、PDF（PDFium 后端）、CBZ 与 CBR 静态格式插件已接入；固定版式阅读链路全部完成
**最后更新**：2026-12-25（格式插件统一接入内核插件框架：通过 `Format_plugin` 适配器 `Kernel.register` 注册，可启停/持久化/在插件管理展示；`plugins/notes` 死代码已移除，笔记 UI 由 GUI 插件 NotesPanel 提供）

## 一、目标

把书籍格式解析从当前写死在 Reader 插件里的 EPUB 解析，改造成**编译期静态注册的格式插件**机制：

1. 第一阶段只迁移现有 EPUB 解析器，不新增格式、不改变现有 EPUB 阅读体验。
2. 以后新增可重排文本类格式（TXT / HTML / FB2 / RTF / MD、MOBI / AZW / KF8 的文本抽取等）时，只需新增格式插件库并在入口注册，不再修改 Reader 与 GUI 主流程。
3. 文件选择框按格式注册表过滤扩展名，新增格式后自动可被选中打开。
4. 保留未来接入动态加载的可能：动态插件仍可实现同一套格式接口，但本阶段不做动态加载。

## 二、现状与问题

- `plugins/reader` 是应用插件（现已注册为内核核心服务 `Reader`，实现 [plugin_intf.mli](../kernel/plugin_intf.mli) 的 `PLUGIN` 接口）；笔记 UI 已整合为 GUI 插件 [notes_panel_plugin.ml](../gui/notes_panel_plugin.ml)（NotesPanel），原 `plugins/notes` 死代码已移除。
- 当前 [main.ml](../main/main.ml) 在 native 构建下静态注册 `Reader` / `Search` / `Thumbnails` 核心服务与各 GUI 插件；字节码 `.cmo` 动态加载只是未随发行版构建的遗留骨架。
- [reader.ml](../plugins/reader/reader.ml) 的 `on_book_open` 无条件调用 `Epub_parser.parse`，没有格式分派。
- [main_window.ml](../gui/main_window.ml) 固定向名为 `"Reader"` 的插件发送 `get_chapter_texts`、`get_all_text`、`get_toc`、`get_cover_image`、`get_cover_chapter`、`get_cover_front` 请求。
- [file_dialog.ml](../gui/file_dialog.ml) 的 `looks_like_epub` 只接受 `.epub`，界面文案也写死为“打开 EPUB”。

因此目前不改代码无法加入新格式。先做静态格式插件，是在当前 native exe + MSI/MSIX 发布方式下改动最小、最稳定的方案。

## 三、总体设计

### 3.1 两层插件

| 层次 | 接口 | 作用 | 注册方式 |
|------|------|------|----------|
| 应用插件 | `Plugin_intf.PLUGIN` | Reader / Notes 等应用服务，负责生命周期、请求和 UI | 编译期静态注册到 `Kernel` |
| 格式插件 | `Book_format.PARSER`（新增） | 每种书籍格式的解析器，输出统一文档模型 | 编译期静态注册到 `Book_format` 注册表 |

### 3.2 格式插件接口（草案）

在 `kernel` 中新增 `Book_format` 模块（`book_format.mli` / `book_format.ml`），提供统一文档模型、解析器签名与注册表：

```ocaml
type paragraph = {
  p_text : string;
  p_tag : string;
}

type chapter = {
  c_title : string;
  c_paragraphs : paragraph list;
  c_depth : int;       (* 目录层级，0 为顶级 *)
  c_is_cover : bool;   (* 是否为独立封面章节 *)
}

type document = {
  title : string;
  author : string;
  chapters : chapter list;
  total_chars : int;
  cover_image : (string * string) option;  (* (扩展名, 图片字节) *)
}

module type PARSER = sig
  val name : string
  val version : string
  val description : string
  val extensions : string list  (* 小写、带前导点，如 [".epub"] *)
  val parse : string -> (document, string) result
end

val register : (module PARSER) -> unit
val parsers : unit -> (module PARSER) list
val supported_extensions : unit -> string list
val looks_like_supported : string -> bool
val find_for_path : string -> (module PARSER) option
val parse_file : string -> (document, string) result
```

约定：

- 段落正文继续兼容现有图片约定：
  - `\001IMG:路径\002`：块级图片，前后由换行包围；
  - `\001IMGI:路径\002`：随文字排列的行内图片。
- 解析器只负责读取文件并返回 `document`，不访问 GUI、数据库、Reader 状态；异常由注册表捕获并转成 `Error`。
- 扩展名匹配统一转为小写；同名解析器后注册的覆盖先注册的。
- 同一本书记忆/笔记使用文件内容 MD5 作为 ID（现有 `make_book_handle` 逻辑不变，与格式无关）。

### 3.3 静态插件组织与注册

每个格式一个独立目录和 dune library，例如：

```
plugins/formats/epub/
  dune              # library format_epub，wrapped false
  epub_parser.ml    # 现有解析实现（从 plugins/reader 迁入）
  epub_parser.mli
  epub_format.ml    # 实现 Book_format.PARSER，extensions = [".epub"]
```

入口注册流程（`main.ml`）：

1. 创建 Kernel 并注册核心服务（Reader / Search / Thumbnails）
2. 通过统一插件框架注册格式插件：
   - `Kernel.register kernel (module Format_plugin.Make_text (Epub_format))`
   - 固定版式格式使用 `Format_plugin.Make_fixed (Pdf_format)`
3. 注册 GUI 功能插件并恢复启用状态
4. 启动 GUI

`Format_plugin` 适配器在启用（`on_load`）时调用 `Book_format.register` / `register_fixed` 把解析器加入活动注册表，禁用/卸载（`on_unload`）时调用 `Book_format.unregister` 注销；因此格式插件与其它内核插件共享元数据、启停、持久化（`plugin.kernel.<FORMAT>`）与插件管理弹窗，插件描述通过 `plugin.format.text.desc` / `plugin.format.fixed.desc` 本地化。

新增格式时需要触碰的位置固定为：

- 新增 `plugins/formats/<格式>/` 库；
- 在 [main/dune](../main/dune) 的 `libraries` 加入该库；
- 在 [main.ml](../main/main.ml) 增加一行 `Kernel.register kernel (module Format_plugin.Make_text (Xxx_format))`（固定版式用 `Make_fixed`）。

### 3.4 Reader 与 GUI 边界

- Reader 内部状态从 `epub_data` 改为通用的 `Book_format.document`。
- `Reader.on_book_open` 改为调用 `Book_format.parse_file book.file_path`，按扩展名自动选择格式解析器；解析失败只记录日志，保持现有容错方式。
- Reader 对 GUI 的请求协议保持不变：
  - `get_chapter_texts`：NUL 分隔的各章文本（各段用空行连接）；
  - `get_all_text`：全书纯文本；
  - `get_toc`：章节标题、起始页、深度的 JSON 数组；
  - 封面相关请求：`get_cover_image` / `get_cover_chapter` / `get_cover_front`。
- 封面临时文件写入与清理仍由 Reader 负责，格式解析器只返回 `cover_image` 字节。
- 文件选择框的过滤条件改为 `Book_format.looks_like_supported`；默认打开对话框改为通用“打开电子书”，空状态/提示/i18n 文案同步去掉 EPUB 限定。
- 现有排版（`Engine`）、分页、笔记、高亮、位置锚点、窗口/主题逻辑无需改动。

### 3.5 固定版式文档架构（PDF / CBZ / CBR）

PDF 等固定版式格式不适合强行压成 `document` 章节纯文本，因此在 `Book_format` 中与可重排模型并列新增固定版式模型，不改变现有 8 个文本格式与 Reader 文本阅读路径：

- `Book_format` 新增：
  - `fixed_outline_entry`（`fo_title` / `fo_page`（0-based）/ `fo_depth`）
  - `fixed_page_info`（`fp_index` / `fp_width` / `fp_height`（pt）/ `fp_label` / `fp_text` 可选文本层）
  - `fixed_page_image`（`fi_ext` / `fi_data` / `fi_width` / `fi_height`）
  - `fixed_document`（`fd_title` / `fd_author` / `fd_pages` / `fd_outline` / 按需渲染闭包 `fd_render_page ~page ~max_width ~max_height` / `fd_close` / 可选文本布局闭包 `fd_page_layout` / 可选主题渲染闭包 `fd_render_page_theme` / 可选链接回调 `fd_page_links`）
  - `fixed_text_box` / `fixed_text_layout`：每个字符的 `fp_text` 字节偏移与归一化页面矩形（左上原点 [0,1]），用于固定页划词、选区绘制与高亮/笔记定位
  - `parsed_document = Reflow_document of document | Fixed_document of fixed_document`
  - `FIXED_PARSER` 接口（`open_document : string -> (fixed_document, string) result`）、`register_fixed`、`fixed_parsers`、`parse_file_any`
  - 原 `PARSER` / `register` / `parse_file` 保持文本格式兼容；文件框通过统一 `supported_extensions` 自动识别固定版式扩展名。
- 固定版式解析器契约：
  - 解析阶段只读取元数据/页表/目录，不预渲染全部页面；
  - 页面渲染按需惰性执行，`fd_render_page` 可被多次以不同包围盒调用并保持页面宽高比；
  - `fd_close` 幂等释放原生后端资源。
- Reader 固定版式模式（`plugins/reader/reader.ml`）：
  - `on_book_open` 改用 `Book_format.parse_file_any`，按 `Reflow_document` / `Fixed_document` 分流；换书/卸载时调用 `fd_close` 并清理临时缓存；
  - 固定模式以页为 `current_page`，进度保存/恢复复用现有数据库；`get_toc` 由 `fd_outline` 生成（页码 1-based）；
  - 新增请求协议：`get_document_kind`（text/fixed）、`get_fixed_page_count`、`get_fixed_page_info:<page>`（JSON 尺寸/标签）、`get_fixed_page_text:<page>`、`get_fixed_page_render:<page>:<max_w>:<max_h>` 与 `get_fixed_page_render_theme:<page>:<max_w>:<max_h>:<bg_r>:<bg_g>:<bg_b>:<fg_r>:<fg_g>:<fg_b>`（按需调用后端渲染并写入临时缓存目录 `learningabook_fixed_<book_id>`，LRU 保留最多 24 张，返回图片文件路径；主题化渲染缓存键包含主题颜色）。
- GUI / Engine 固定页显示：
  - `Engine.render_fixed_page` 负责把页面图片绘制到现有阅读画布，支持 `Fit_page` / `Fit_width` / `Fit_actual` / `Fit_zoom of float` 及偏移；
  - `main_window` 打开固定版式书籍时进入固定模式（`fixed_mode_ref` / `fixed_page_count_ref` / `fixed_fit_ref` / `fixed_view_rect_ref`），`render_cur` 请求当前页图片并绘制，`Engine.render_fixed_page` 返回页面显示矩形并支持 `fixed_overlay` 半透明叠加层（选区/闪烁/高亮/笔记范围）；状态栏、目录栏、←/→ 翻页、滚轮、PageUp/PageDown 目录跳转、缩放窗口重绘与阅读进度均复用现有流程；固定页文本划词通过鼠标位置归一化后请求 Reader `get_fixed_char_offset`，选区/高亮/笔记矩形由 `get_fixed_range_rects` 返回并按当前显示矩形映射绘制；DB 中固定页笔记/高亮以 `chapter_index = 页索引(0-based)`、字节偏移为 `fp_text` 偏移保存，右键高亮/新建笔记、右侧笔记卡片编辑/删除/跳转与重启持久化均复用现有流程。
- PDF 插件架构（`plugins/formats/pdf/`）：
  - `pdf_backend.mli` 定义 `Pdf_backend.S`：`type doc`、`name`、`available`、`open_document`、`page_count`、`page_info`、`outline`、`metadata`、`render_page`、`close`；
  - `pdf_parser.ml` 将任意后端适配为 `Book_format.fixed_document`（补齐页索引、回退文件名/Unknown 元数据、异常时关闭资源、幂等 `fd_close`）；
  - 已接入 PDFium 后端：`pdfium_stub.c` 运行时 `LoadLibraryA("pdfium.dll")` 动态解析 `FPDF_*` 符号（不依赖导入库），调用 `FPDF_LoadDocument` / `FPDF_GetPageSizeByIndexF` / `FPDFBookmark_*` / `FPDF_GetMetaText` / `FPDF_GetPageLabel` / `FPDFText_LoadPage` / `FPDFText_CountChars` / `FPDFText_GetText` / `FPDF_RenderPageBitmap`，用 `stb_image_write.h` 把 BGRA 位图编码为 PNG；`pdf_backend_pdfium.ml` 实现 `Pdf_backend.S`，`pdf_format.ml` 实现 `Book_format.FIXED_PARSER` 并在 `main.ml` 调用 `register_fixed (module Pdf_format)` 注册 `.pdf`。
  - PDFium 二进制由 `tools/fetch-pdfium.sh` 固定下载 `bblanchon/pdfium-binaries` 的 `chromium/8218` x64 `pdfium.dll`（约 7.6 MB，校验 SHA256）到 `~/.cache/learningabook/`，`tools/build-windows.sh` 自动复制到构建目录，MSI/MSIX 打包时随包分发并在根目录附带 `PDFIUM_LICENSE.txt` 许可声明。
- CBZ / CBR 图片页插件（`plugins/formats/comic` 共用 `Comic_common`）：
  - 共用自然排序（`page2` 排在 `page10` 前）、图片扩展名过滤（jpg/jpeg/png/gif/bmp/webp/tif/tiff/avif）、隐藏文件/`__MACOSX`/资源分叉文件跳过、常见图片头像素尺寸解析；
  - CBZ（`plugins/formats/cbz`）使用 camlzip 直接按条目按需读取图片字节，不整体解压到磁盘；
  - CBR（`plugins/formats/cbr`）调用 `7z.exe` 解包 RAR 到临时目录后按页惰性读取，`fd_close` 清理临时目录；7-Zip 从应用目录/系统安装目录/PATH 查找，MSI/MSIX 随包附带 `7z.exe`、`7z.dll` 与 `7ZIP_LICENSE.txt` 许可声明；
  - CBZ/CBR 复用固定版式翻页、状态栏、窗口缩放、阅读进度与首页封面显示；无文本层，固定页划词/高亮/笔记暂不适用（`fd_page_layout = None`）。
- 固定版式架构验证（临时 `.fxt` 固定测试插件，验证后移除）：3 页图片按需渲染、目录层级/跳转、状态栏页码、←/→/PageUp/PageDown 翻页、窗口缩放重绘、重启恢复上次页、文本格式回归均正常。
- CBZ / CBR 验证：CBZ 测试包含 `page1.png`、`page2.png`、`page10.jpg` 及 `readme.txt`/`__MACOSX` 干扰项，识别为 3 页且按 1→2→10 顺序显示；CBR 测试使用真实 RAR 图片包（5 张 PNG），通过随包/系统 7-Zip 解包正常显示并翻页，临时目录正常清理。
- PDF 阅读视图（1.1.1.0）：工具栏（选择/手形、放大、缩小、旋转、适合页面、适合宽度、连续滚动）、手形平移、滚轮滚动/边界翻页、Ctrl+滚轮缩放、旋转坐标映射与按书视图状态持久化已完成并验证；连续垂直滚动模式按各页 `fp_width/fp_height` 堆叠页面（`Engine.render_fixed_continuous` 仅绘制视口内页面及对应叠加层），支持滚轮/手形拖动/缩放/旋转/Home/End/目录跳转、可见页文本选择与高亮/笔记叠加，滚动时同步当前页与状态栏，连续模式与缩放/旋转/工具状态一并持久化，CBZ/CBR 仍保持单页显示。PDF 内容主题化：非亮色主题通过 `fd_render_page_theme` 与 `get_fixed_page_render_theme` 按主题背景色/文字色渲染（C 端逐像素亮度-色度映射，大尺寸彩色图片对象区域保留原色，小图/图标与黑白扫描随主题映射），亮色主题与非 PDF 格式保持原始渲染。PDF 链接跳转（1.1.2.0）：PDFium 后端通过 `FPDFLink_Enumerate`/`FPDFLink_GetAnnotRect`/`FPDFLink_GetDest`/`FPDFLink_GetAction`/`FPDFAction_GetURIPath` 读取链接注释并转换为 `fixed_link`（`Fl_goto`/`Fl_uri`，归一化页面坐标），Reader 提供 `get_fixed_page_links:<page>`；GUI 按页缓存并在选择/手形工具单击（未拖动）时命中：内部链接跳转目标页，外部 `http/https/mailto/ftp/ftps` URI 用系统默认程序打开（Windows `ShellExecuteW`，其他平台 `open`/`xdg-open`），拖动划词/平移不误触发，支持旋转与连续滚动页面坐标换算。PDF 双页并排（1.1.2.0）：按 2 页一组并排渲染（`fixed_spread_ref`/`spread_metrics`/`spread_geometry`/`render_fixed_spread_cur`），支持旋转、缩放、适合页面/宽度、手形平移、滚轮滚动与两页划词/右键高亮笔记/链接点击，翻页跨 2 页，状态栏显示页码范围；通过 PDF 工具栏「连续滚动 / 双页」切换按钮在单页/连续滚动/双页并排间切换（仅 PDF 显示），模式随每本书持久化。
- PDFium 后端验证：10 页 A4 表格 PDF、128 页英文手册、204 页带多级中文书签/封面的 PDF 均正常打开、显示封面与正文、目录层级正确、状态栏书名/作者/页码正确、翻页与窗口缩放正常；文本层通过 `FPDFText_*` 提取到 `fixed_page_info.fp_text`（204 页中文 PDF 提取 203 页 / 702,391 字节文本，128 页英文手册 128/128 页 / 132,471 字节，10 页表格 PDF 10/10 页 / 22,569 字节，UTF-16LE 转 UTF-8 并规范化换行），Reader 的 `get_fixed_page_text` / `get_chapter_texts` / `get_all_text` 均可读取；固定页支持鼠标拖选（选区与原文矩形对齐）、右键复制/高亮/取消高亮/新建笔记/删除笔记，高亮和笔记以半透明色块显示，保存/编辑/删除并重启持久化已通过 10 页中文 PDF 实测。

### 3.6 静态功能插件（Feature Plugin）规划

搜索、缩略图、书签/笔记、翻译、导出等**通用阅读功能**不属于书籍格式，建议作为第三层「静态功能插件」接入，和格式插件一样静态编译进 exe：

- 现状：`Plugin_intf.PLUGIN` 提供应用插件生命周期与请求，`Kernel.register` 注册；但主窗口侧栏/工具栏/overlay 仍多为硬编码，插件贡献接口尚未抽象。
- 规划补充：
  - 插件能力声明（`searchable` / `fixed_pages` / `outline` / `links` / `password_required`）；
  - UI 贡献点：侧栏标签页注册、工具栏按钮组注册、模态弹窗注册、统一 overlay provider；
  - 统一请求/事件：`Reader` 暴露文本页/页面布局/选区矩形等通用请求，事件总线发送 `book_opened` / `page_changed` / `theme_changed` / `language_changed` / `selection_changed`；
  - 静态注册方式保持「新增插件库 + 加入 `main/dune` + `main.ml` 注册」，不打乱现有 native/MSI/MSIX 发布链路。
- 首个试点 **Search 静态功能插件** 已在 1.1.2.0 实现：`plugins/features/search/` 注册为 `Search`（`Kernel.request kernel "Search" "search:<hex_query>"`），内部向 Reader 请求 `get_chapter_texts` 缓存并搜索章节/固定页文本，返回 `{"total":N,"results":[{chapter,start,end,snippet}]}`（最多 200 条）；GUI 在左栏搜索模式下提供搜索输入框（× 关闭）、结果列表/计数/上一个/下一个（独立「搜索」菜单、Ctrl+F、Esc、F3、Shift+F3、Enter、点击跳页并闪烁高亮）。
- 第二个静态功能插件 **Thumbnails** 已在 1.1.2.0 实现：`plugins/features/thumbnails/` 注册为 `Thumbnails`，请求 `get:<page>:<max_w>:<max_h>` / `get_theme:<page>:<max_w>:<max_h>:<br>:<bg>:<bb>:<fr>:<fg>:<fb>` 转发给 Reader 固定页渲染并维护 48 项 LRU 路径缓存；GUI 在固定版式书籍（PDF/CBZ/CBR）左栏顶部增加「目录 / 缩略图」页签，使用 Bogue `Long_list` 只在可见区域附近生成项、每项首次显示时才请求缩略图，当前页高亮并自动滚动跟随，点击跳页，PDF 缩略图跟随主题着色；后续可继续把 Notes/书签/导出整理为功能插件。
- 详细功能清单、优先级与实施步骤见 [work.md](work.md#pdf-阅读器功能与静态功能插件规划2026-12-22)。

## 四、分阶段工作计划

### 阶段 0：计划与文档（本次）

- [x] 编写本工作计划并链接到 `docs/work.md`。
- [x] 明确接口草案、迁移范围、验证清单与后续格式路线。

### 阶段 1：格式插件基础设施

- [x] 在 `kernel` 新增 `Book_format` 模块（文档模型、`PARSER` 签名、注册表）。
- [x] 实现扩展名规范化、按路径查找解析器、`parse_file` 异常包装。
- [x] 实现 `supported_extensions` / `looks_like_supported` 供文件选择框使用。
- [x] 确认 `Book_format` 在静态库与动态包装库（`plugins_dist`）中都可被引用。

### 阶段 2：EPUB 迁移为第一个静态格式插件

- [x] 将 `plugins/reader/epub_parser.ml/.mli` 迁到 `plugins/formats/epub/`，解析结果改用 `Book_format.document`（`chapter` / `paragraph`）。
- [x] 新增 `Epub_format` 模块实现 `Book_format.PARSER`（`extensions = [".epub"]`）。
- [x] 新增 `plugins/formats/epub/dune`（library `format_epub`，依赖 `kernel camlzip markup`）。
- [x] 更新 `plugins/reader/dune`：移除 `camlzip` / `markup` 依赖，Reader 只依赖 `kernel storage`。
- [x] 更新 [paginator.ml](../plugins/reader/paginator.ml) / `.mli` 中的类型引用为 `Book_format.paragraph`（该模块当前未被主程序使用，但需保持可编译）。
- [x] 更新 [reader.ml](../plugins/reader/reader.ml)：内部状态改为 `Book_format.document`，`on_book_open` 调用 `Book_format.parse_file`，所有请求解析逻辑保持输出一致。
- [x] 在 [main/dune](../main/dune) 加入 `format_epub`，在 [main.ml](../main/main.ml) 注册 `Epub_format`。
- [x] 更新 [file_dialog.ml](../gui/file_dialog.ml)：`looks_like_epub` 改为注册表判断，`open_epub_dialog` 调整为通用的打开电子书对话框；更新 [main_window.ml](../gui/main_window.ml) 调用。
- [x] 更新中英文 i18n（`file_open.title` / `file_open.empty` / `file_open.hint` / 帮助文案）和 `docs/work.md` 的现状记录。

### 阶段 3：验证与回归

构建：

- [x] `dune build` 通过（Windows 原生 GUI 子系统链接）。
- [x] 重新生成 MSI 与 MSIX。

功能回归（以现有 EPUB 测试书验证）：

- [x] 启动自动打开上次 EPUB，正常显示封面与正文。
- [x] 文件 → 打开：只显示目录与已注册扩展名文件（当前为 `.epub`），过滤框可实时按文件名过滤。
- [x] TOC 层级/展开折叠/跳转正常，章节分页与改造前一致。
- [x] 封面独立章节、封面前置页逻辑正常。
- [x] 正文块级图片与行内图片正常显示。
- [x] 笔记/高亮创建、删除、持久化正常；重启后阅读位置与排版签名精确恢复。
- [x] 修改字号/边距/字间距/行间距触发重排正常。
- [x] 未知扩展名文件的打开行为可预期（文件框不显示；非法/损坏文件记录解析错误日志，不崩溃）。
- [x] 确认界面不再出现写死的“打开 EPUB”文案（辅助说明可保留“当前支持 EPUB”）。

### 阶段 4：后续格式接入路线（规划，不在第一阶段实施）

优先接可重排文本类格式（直接复用当前章节段落排版与笔记锚点）：

| 顺序 | 格式 | 说明 / 依赖 |
|------|------|-------------|
| 1 | TXT | ✅ 已完成（`plugins/formats/txt` 静态插件）：UTF-8/UTF-16LE/BE/GBK/CP936/CP1251 等编码检测与转换、中文章节（第…章/节/回、卷/部/篇/集与序章/楔子/尾声/后记/番外等）及英文章节（Chapter/Part/Book/Volume 等）识别、卷章层级、空白行分段、中文软换行无空格合并、无标题单章回退 |
| 2 | HTML | ✅ 已完成（`plugins/formats/html` 静态插件）：BOM/`<meta charset>` 字符集检测（UTF-8/UTF-16/GBK/GB18030/Big5/Shift-JIS/CP1251/1252 等，Windows API 转 UTF-8）、`<title>`/`<meta name="author">` 元数据、`h1`–`h6` 标题分章与层级、段落/列表/引用/表格/实体、本地相对/绝对路径与 `data:` base64 图片提取 |
| 3 | MD | ✅ 已完成（`plugins/formats/md` 静态插件）：UTF-8/UTF-16LE/BE、YAML front matter、ATX/Setext 标题分章与层级、中文软换行智能合并、列表/引用/围栏代码/GFM 表格/行内格式/链接与实体、本地路径/`data:` base64/引用式图片 |
| 4 | FB2 | ✅ 已完成（`plugins/formats/fb2` 静态插件）：XML 编码识别 UTF-8/UTF-16LE/BE/Windows-1251/Windows-1252、`title-info` 元数据与封面、嵌套 `section` 章节与层级、段落/诗歌/题记/引用/表格/注释 body、`<binary>` base64 内嵌封面与正文插图提取 |
| 5 | RTF | ✅ 已完成（`plugins/formats/rtf` 静态插件）：分组/控制字/控制符号、`\uN` Unicode（含代理对与 `\ucN` 回退跳过）、`\ansicpg`/字体字符集代码页（Windows API 转 UTF-8，支持 GBK/CP936、CP1251 等）、`\info` 元数据（全 `?` 丢失时回退文件名）、`\sN`/`\outlinelevel` 标题分章、表格、`\pict` JPEG/PNG（hex/`\binN`）内嵌图片提取 |
| 6 | MOBI / AZW / KF8 | ✅ 已完成（`plugins/formats/mobi` 静态插件）：仅支持无 DRM 文件；PalmDB/BOOKMOBI header、PalmDOC 无压缩/LZ77、UTF-8/Windows-1252、EXTH 元数据与封面、MOBI 6 HTML 目录分章与图片 `recindex`、KF8/AZW3 FDST + SKEL/DIV 重建 XHTML 与 NCX 目录；DRM 与 HUFF/CDIC 返回错误 |
| 7 | Org mode | ✅ 已完成（`plugins/formats/org` 静态插件）：UTF-8/UTF-16LE/BE、`#+TITLE`/`#+AUTHOR` 元数据、`*` 多级标题分章与层级（清理 TODO/优先级/标签）、段落/列表/表格/块（SRC/EXAMPLE/VERSE/QUOTE/CENTER/COMMENT）、跳过抽屉与计划行、Org 链接与本地 `file:` 图片显示 |

固定版式 / 图片页格式单独设计扩展模型（当前 `document` 章节纯文本+图片 token 模型不足以表达）：

| 格式 | 说明 / 依赖 |
|------|-------------|
| CBZ | ✅ 已完成（`plugins/formats/cbz` 静态固定版式插件，camlzip）：ZIP 内图片按自然顺序排序、过滤目录/隐藏文件/`__MACOSX`/非图片，按需读取图片字节渲染，支持翻页/缩放/进度/首页显示；无文本层与划词 |
| CBR | ✅ 已完成（`plugins/formats/cbr` 静态固定版式插件）：调用 7-Zip CLI 解包 RAR 到临时目录，图片自然排序并按页渲染、关闭时清理临时目录；MSI/MSIX 附带 7-Zip（LGPL+unRAR 限制）及许可声明 |
| PDF | ✅ 已完成（`plugins/formats/pdf` 静态固定版式插件，PDFium 后端）：`pdfium_stub.c` 动态加载 `pdfium.dll` + PNG 编码，支持页数/页尺寸/页面标签、Title/Author 元数据、多级书签目录转换为固定版式 TOC、按页渲染为 PNG、封面首页显示；已在 `main.ml` 注册 `.pdf` 并可被文件选择框选中；文本层已提取到 `fp_text`，支持固定页划词选择、右键高亮/取消高亮/新建笔记/删除笔记、选区与高亮/笔记色块叠加、笔记栏编辑与持久化 |

原则：固定版式采用**并列新增模型**，不改动现有 `document` 字段与 8 个文本格式插件；固定页渲染/缓存/目录/进度统一收敛在 `FIXED_PARSER` + Reader + `Engine.render_fixed_page` 边界内。

## 五、风险与注意事项

1. **接口稳定性**：`Book_format` 一旦接入 Reader/GUI，后续格式都会依赖它；字段命名和图片 token 约定先按现有 EPUB 行为冻结，扩展固定版式时采用新增类型而非改动旧字段。
2. **封面临时文件**：当前 EPUB 解析与 Reader 都会在临时目录写图片文件；迁移时保持现有清理逻辑（`remove_cover_temp_file`），避免泄漏。
3. **解析失败处理**：不支持的格式或损坏文件返回 `Error`，Reader 当前仅打印日志；后续可考虑在状态栏/弹窗提示用户（不属于第一阶段）。
4. **扩展名与内容识别**：第一阶段只按扩展名匹配；后续如需识别伪装扩展名/无扩展名文件，可在 `PARSER` 中增加文件头魔数匹配而不破坏现有注册表。
5. **依赖体积与许可**：静态链接意味着引入的解析库都会增大 exe/MSI/MSIX 体积；PDF/CBR 等库需额外评估许可证与跨平台打包。
6. **DRM**：MOBI/AZW/KF8 的商业 DRM 文件不能直接解析；文档和帮助中需明确仅支持无 DRM 文件。
7. **动态加载兼容**：本阶段明确采用静态注册；未来若启用原生动态加载，可使用 `.cmxs` 实现同一个 `Book_format.PARSER` 接口，不需要改 Reader/GUI 请求协议。

## 六、阶段 1–2 验收标准

- [x] `Reader` 中不再出现 `Epub_parser` 引用，只通过 `Book_format` 获取解析结果。
- [x] 新增格式插件不需要修改 [reader.ml](../plugins/reader/reader.ml) 与 [main_window.ml](../gui/main_window.ml)（固定版式格式除外）。
- [x] 新增格式插件后，其扩展名自动出现在文件选择框过滤结果中。
- [x] 现有 EPUB 功能与排版结果与改造前一致，MSI/MSIX 可正常构建安装运行。

## 七、阶段 1–3 实施与验证记录（2026-12-21）

- 阶段 1：新增 `kernel/book_format.ml/.mli`，提供 `Book_format.PARSER` 接口、统一文档模型与静态注册表；静态库及 `plugins_dist` 字节码包装均可编译引用。
- 阶段 2：`plugins/reader/epub_parser.ml/.mli` 迁入 `plugins/formats/epub/`，新增 `Epub_format` 与 `format_epub` 库；`Reader` 改为只通过 `Book_format.parse_file` 获取文档；`main.ml` 静态注册 `Epub_format`；`File_dialog.open_book_dialog` 按 `Book_format.looks_like_supported` 过滤，界面文案改为通用“打开电子书”。
- 阶段 3：Windows 原生构建、MSI 与 MSIX 重新生成均通过；回归验证通过：
  - 启动日志出现 `[Format] registered static plugin epub 1.0.0 (.epub)`，自动打开上次 EPUB，封面/正文显示正常。
  - 笔记栏读取持久化笔记正常；TOC 层级显示正常；左右翻页与阅读位置（页码 + 排版签名）保存、重启恢复及继续翻页正常。
  - 工具栏修改上边距并回车触发重排正常（页数随边距变化并持久化）。
  - 文件对话框标题为 “Open Book”，仅显示文件夹与 `.epub` 文件（`.TXT` / `.mobi` / `.cbz` / `.pdf` / `.md` 被过滤）。
  - 不支持的扩展名作为上次文件启动时记录 `Unsupported book format` 日志，不崩溃。
  - EPUB 封面与 8 张正文插图临时文件正常提取。
