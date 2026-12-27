# 插件系统设计（外部插件协议 v1 + 原生 .cmxs SDK v1）

**状态**：阶段 1–4 的插件系统规划已实现（2026-12-27）：进程外 JSON-RPC 插件、声明式菜单/工具栏/快捷键/右键菜单/侧栏面板/弹窗表单、插件 i18n、权限授权与权限裁剪、SHA-256 与 Ed25519 包签名、安全 zip 安装与打包/脚手架工具、插件市场（索引/搜索/分类/评分/更新/下载校验/安装）、Windows Job Object 生命周期沙箱与插件数据目录、内置 SDK 模板（Python / Node.js）、插件重载与开发热重载，以及受信任原生 OCaml `.cmxs` 插件 SDK/ABI 校验/桥接。
**相关代码**：`gui/external_plugins.ml`、`gui/external_plugins_plugin.ml`、`gui/native_plugins.ml`、`gui/native_plugins_plugin.ml`、`plugin_sdk/`、`gui/sha256.ml`、`gui/sha512.ml`、`gui/ed25519.ml`、`gui/plugin_signing.ml`、`gui/http_client.ml`、`gui/plugin_market.ml`、`gui/plugin_market_dialog.ml`、`gui/gui_plugin_registry.ml`、`gui/plugin_manager_dialog.ml`、`gui/file_dialog.ml`、`gui/app_chrome.ml`、`gui/win_job_stub.c`、`main/main.ml`、`tools/pack-plugin.py`、`tools/new-plugin.py`、`tools/plugin_signing.py`、`tools/build-market-index.py`、`tools/plugin-template/`、`tools/plugin-template-node/`、`examples/plugins/selection_stats/`

## 一、目标和原则

插件系统要解决的问题：

1. 第三方开发者无需重新编译主程序即可安装/更新/卸载插件；
2. 插件不能因为主程序升级或内部接口变化就整体失效；
3. 插件崩溃、版本不兼容或配置错误不能影响主程序启动和阅读；
4. 尽量复用已经完成的 GUI 插件贡献点与插件管理框架；
5. 为插件市场、hash/签名校验、权限控制提供稳定扩展点。

核心判断：**第三方插件默认不绑定到 Bogue/OCaml 内部 ABI，而是使用独立进程 + 声明式 UI 协议**；原生 `.cmxs` 仅作为受信任深度插件的可选项。

| 层 | 运行方式 | 用途 | 状态 |
|---|---|---|---|
| 内置插件 | 进程内静态注册（`GUI_PLUGIN` / `Kernel` / `Format_plugin`） | 阅读器核心功能、Notes/Translation/DocumentTools 等内置 GUI 插件、全部书籍格式 | 已有，保持 |
| 外部插件 | 独立子进程 + stdin/stdout JSON-RPC（本协议 v1） | 第三方插件：翻译源、词典、统计、导出、TTS、AI、同步等 | 已完成 |
| 原生动态插件（可选） | OCaml `.cmxs` + `Dynlink`（`Plugin_sdk` 稳定门面） | 受信任、需要自定义 Bogue 布局或直接使用 OCaml 库的深度插件 | 已完成（同进程受信任） |

## 二、插件包格式

插件安装目录：

```text
%LOCALAPPDATA%\LearningABook\plugins\<目录名>\
  manifest.json
  plugin.exe              # 或 plugin.py / plugin.js / plugin.cmxs 等入口
  plugin.log              # 运行时由宿主创建，记录插件 stderr
  assets/                 # 可选资源
  i18n/                   # 可选插件自带翻译资源 <lang>.json
  market.json             # 可选市场元数据（打包工具会打入 zip）
```

> 数据目录被 `EBOOK_READER_DATA` 覆盖时，插件目录为 `%EBOOK_READER_DATA%\plugins\`；
> 插件私有数据目录由宿主创建并注入环境变量 `LABB_PLUGIN_DATA`
> （`%LOCALAPPDATA%\LearningABook\plugin-data\<id>\`）。

`manifest.json` 示例：

```json
{
  "id": "com.example.dictionary",
  "name": "Dictionary",
  "version": "1.0.0",
  "description": "Dictionary lookup plugin",
  "author": "Example Author",
  "api_version": 1,
  "min_app_version": "1.2.0.0",
  "runtime": "process",
  "entrypoint": "plugin.exe",
  "args": [],
  "permissions": ["reader.selection", "ui.menu", "ui.toolbar", "ui.shortcut",
                  "ui.selection_menu", "ui.panel", "ui.dialog"],
  "sha256": "可选：entrypoint 本地文件的 SHA-256（64 位小写 hex）",
  "signature": {
    "algorithm": "ed25519",
    "public_key": "64 位小写 hex 公钥",
    "value": "128 位小写 hex 签名"
  }
}
```

字段说明：

- `id`：必填，插件唯一标识；只允许字母、数字、`.`、`_`、`-`，最长 80 字符；设置键为 `plugin.external.<id>`；
- `name` / `version` / `description` / `author`：展示信息（插件可通过 `register` 消息覆盖本地化名称/说明）；
- `api_version`：必填整数，当前只支持 `1`；不匹配的插件被拒绝加载；
- `min_app_version`：可选，四段版本号；大于当前应用版本 `Ui_dialogs.app_version` 时拒绝加载；
- `runtime`：`"process"`（默认，子进程 JSON-RPC）或 `"ocaml-cmxs"`（受信任原生插件）；
- `entrypoint`：相对路径时优先在插件目录下解析（如 `plugin.exe`、`plugin.py`、`plugin.js`、`plugin.cmxs`），否则按命令名交给系统查找；
- `args`：可选参数数组；支持 `${plugin_dir}` 占位符替换为插件绝对目录；
- `abi` / `abi_version`：`runtime = "ocaml-cmxs"` 时必填，必须等于宿主 `Plugin_sdk.abi_version`（当前 `"labb-native-sdk-1"`），否则拒绝加载；
- `permissions`：权限声明；非空时插件默认禁用，启用前由插件管理弹窗列出权限并请求授权，确认后持久化 `plugin.external.<id>.consent`（权限列表签名，权限变化会自动失效并重新要求授权）；声明的权限在宿主端强制裁剪（见下文）；
- `sha256`：可选；填写时必须是 64 位十六进制 SHA-256，宿主启动/安装插件前校验 entrypoint 本地文件的 SHA-256，不匹配则拒绝启动并显示错误（打包工具会自动计算并写入）；
- `signature`：可选 Ed25519 签名；校验失败会拒绝加载/安装；通过后插件管理弹窗显示「已签名」及公钥指纹。

启动环境变量：`LABB_PLUGIN_ID`、`LABB_PLUGIN_DIR`、`LABB_PLUGIN_DATA`、`LABB_API_VERSION`。

### 权限模型（宿主端强制裁剪）

- 权限名：`reader.books`（书名/作者/页码/`book_open`/`book_close`/`page_change`）、`reader.selection`（`selection_change` 与调用上下文中的选中文本）、`ui.menu`（插件菜单项）、`ui.toolbar`（工具栏按钮）、`ui.shortcut`（快捷键）、`ui.selection_menu`（阅读区右键菜单项及该次调用选区文本）、`ui.panel`（左侧/右侧声明式面板）、`ui.dialog`（`notify` / `show_dialog` 指令）、`network`（宿主代取的远程图片等网络资源）；
- 空 `permissions` 列表视为旧版无限制插件（兼容已有插件）；声明了权限的插件仅保留对应能力的贡献点；
- `register` 消息中的贡献按权限裁剪；`book_open`/`page_change`、`selection_change` 等事件只发给具备对应权限的插件；`notify`/`show_dialog` 需要 `ui.dialog`；
- 插件调用上下文（菜单/工具栏/快捷键/面板按钮/右键菜单）中未获授权的 `book`、`page`、`selection` 字段会被清空/置空；
- 弹窗按钮事件 `dialog_button` 仅发送给发起弹窗的插件（不再广播给其它插件）；
- 原生 `ocaml-cmxs` 插件与宿主同进程，权限与签名用于安装前审查和风险提示，不具备 OS 级隔离。

### 插件签名（Ed25519）

- 签名算法为纯 OCaml 实现的 Ed25519（`gui/sha512.ml` + `gui/ed25519.ml`，经 RFC 8032 测试向量验证）；Python 侧 `tools/plugin_signing.py` 为独立纯 Python 实现，可与宿主互相验证；
- 签名负载（与 `tools/plugin_signing.py` 完全一致）：
  ```text
  labb-plugin-signature-v1\n
  <manifest 去掉 signature 字段后的 canonical JSON（键排序、紧凑、无多余空格）>\n
  <插件目录中除 manifest.json 及跳过文件外每个文件的 "sha256  relpath\n"，按 relpath 排序>
  ```
- `tools/plugin_signing.py keygen -o key.json` 生成签名密钥（`seed` 保密，`public_key` 可公开）；`pubkey` 查看公钥；`verify <plugin_dir>` 校验目录；
- `tools/pack-plugin.py <plugin_dir> --key key.json` 打包时写入签名（自动校验文件哈希并生成 manifest.signature）；未用 `--key` 时会保留并校验/移除 manifest 中失效的旧签名；
- 宿主在扫描插件、启动插件、安装 zip 时校验签名；无效签名会导致插件以错误状态出现或安装失败；
- 签名证明包内容未被篡改及发布者公钥；当前未做公钥信任库/吊销（见后续增强）。

### 插件市场

- 设置项 `plugin_market_url`（或环境变量 `EBOOK_PLUGIN_MARKET_URL`）配置市场索引地址；支持 `http://` / `https://` 与本地索引文件路径（便于离线/测试）；
- 索引格式：

```json
{
  "version": 1,
  "plugins": [
    {
      "id": "com.example.plugin",
      "name": "Example Plugin",
      "version": "1.0.0",
      "description": "...",
      "author": "...",
      "api_version": 1,
      "min_app_version": "1.2.0.0",
      "download_url": "plugin-1.0.0.zip",
      "sha256": "<zip 包 SHA-256，64 位 hex>",
      "size": 12345,
      "category": "text-tools",
      "tags": ["selection", "statistics"],
      "rating": 4.5,
      "downloads": 123,
      "homepage": "https://example.com/plugin",
      "changelog": "...",
      "signed": true,
      "signer_public_key": "<64 位 hex，可选>"
    }
  ]
}
```

- `download_url` 可为绝对 URL 或相对索引地址解析；
- 「插件 → 插件市场...」或插件管理弹窗的「插件市场...」打开市场弹窗：
  - URL 输入框 + 刷新按钮；搜索框（按名称/说明/作者/id/分类/标签过滤，回车生效）；
  - 分类按钮（全部 + 索引中的分类），实时过滤列表；
  - 列表显示名称/版本/作者、分类/评分/下载量/签名标记/标签/说明，已安装/可更新/不兼容状态；
  - 安装/更新按钮异步下载 zip，校验索引 `sha256` 后调用 `External_plugins.install_zip`（含签名校验），成功后刷新 UI；
  - 下载/网络请求在后台线程执行，UI 保持响应；失败显示错误信息。

### 发布与索引生成工具

- `tools/build-market-index.py <zip 或 zip 目录>... -o dist/index.json [--base-url URL] [--require-signature]`：
  - 从每个插件 zip 的 `manifest.json` 读取基础字段，从可选的 `market.json`（可同时存在于插件源目录中）读取 `category`/`tags`/`rating`/`downloads`/`homepage`/`changelog`；
  - 计算 zip 的 SHA-256/大小；校验包签名（无效直接失败，`--require-signature` 要求必须有有效签名）；在索引中写入 `signed` 与 `signer_public_key`；
  - 更新已有 `index.json` 时保留其它插件条目及未由 `market.json` 覆盖的元数据；
  - 生成静态 `index.json`，与 zip 一起放到任意静态 HTTP 服务器/GitHub Pages 即可作为插件市场托管（`--base-url` 可写入绝对下载地址前缀）。
- 示例 Metadata：`examples/plugins/selection_stats/market.json`。

### 本地打包、安装与脚手架

- 打包工具 `tools/pack-plugin.py <plugin_dir> [--output dist/<id>-<version>.zip] [--key key.json] [--write-manifest]`：
  - 校验 manifest 基础字段；
  - 仅当 entrypoint 是插件目录内本地文件时计算 SHA-256 写入包内 manifest（目录外解释器路径不写错误哈希）；
  - 支持 `--key` Ed25519 签名；跳过 `plugin.log`、`__pycache__`、`dist`、`.git`、`*.pyc` 等生成文件；
  - 输出可安装的 zip 插件包。
- 应用内安装：「插件 → 内置... → 安装本地插件...」选择 `.zip`：
  - 使用 camlzip 安全解压（拒绝绝对路径、盘符和 `..` 路径穿越，单文件上限 50MB）；
  - 校验 manifest、`sha256` 与 `signature`；
  - 停止旧版本、替换 `plugins/<id>/` 目录、重新扫描插件并重启启用插件；
  - 成功/失败通过信息弹窗提示。
- 插件管理便利项：外部插件条目提供「打开目录」「查看日志」「重新加载」「卸载」按钮：
  - 「打开目录」用系统文件管理器打开 `plugins/<id>/`（`App_chrome.open_folder`，Windows 复用 `ShellExecuteW`）；
  - 「查看日志」弹窗显示 `plugin.log` 末尾最多 200 行（`External_plugins.read_log_tail`，超过 256KB 时只读末尾）；
  - 「重新加载」重新读取 manifest/i18n/签名并重启插件；原生 `.cmxs` 文件变化时提示需要重启应用。
- 脚手架 `tools/new-plugin.py <目标目录> --id <id> [--template python|node] [--name ...] [--version ...] [--description ...] [--author ...] [--permissions "a,b"|none] [--entrypoint ...] [--use-current-python|--use-current-node] [--args "...|..."] [--force]`：
  - `python` 模板：`tools/plugin-template/`，生成 `manifest.json`、`plugin.py`、`i18n/en.json`、`i18n/zh-CN.json`、`README.md`；
  - `node` 模板：`tools/plugin-template-node/`，生成 `manifest.json`、`plugin.js`、`i18n/en.json`、`i18n/zh-CN.json`、`README.md`；
  - 演示菜单/工具栏/右键菜单项、右侧栏页签面板（heading / text / kv / progress / separator / table / button）、弹窗表单控件与 `dialog_button` 事件 `values` 回传；
  - 默认拒绝覆盖非空目录（`--force` 允许）。

## 三、进程协议（v1）

- 宿主与插件通过子进程 `stdin` / `stdout` 通信；
- **每行一个 JSON 对象，UTF-8 编码**；
- `stdout` 只能输出协议 JSON；调试/异常日志必须写 `stderr`，宿主会把 `stderr` 重定向到插件目录下 `plugin.log`；
- 插件收到 `shutdown` 或 stdin EOF 后应退出；宿主禁用/退出插件时发送 `shutdown` 并关闭 stdin，超过 1 秒仍未退出则强制结束并回收。

### 3.1 宿主 -> 插件

`init`（进程启动后发送一次）：

```json
{
  "type": "init",
  "api_version": 1,
  "host_version": "1.2.0.0",
  "language": "zh-CN",
  "theme": "light",
  "plugin_id": "com.example.dictionary",
  "plugin_dir": "C:\\Users\\...\\plugins\\com.example.dictionary",
  "data_dir": "C:\\Users\\...\\LearningABook",
  "i18n": {"key": "value"}
}
```

事件 `event`（字段扁平放在顶层）：

```json
{"type":"event","name":"book_open","book_id":"...","title":"...","author":"...","file_path":"...","total_pages":123}
{"type":"event","name":"book_close"}
{"type":"event","name":"page_change","page":12,"total_pages":123}
{"type":"event","name":"theme_change","theme":"dark"}
{"type":"event","name":"language_change","language":"en","i18n":{...}}
{"type":"event","name":"selection_change","text":"...","range":null}
{"type":"event","name":"dialog_button","plugin_id":"...","dialog_id":"...","button_id":"ok","input_value":"...","values":{"note":"..."}}
```

调用插件贡献项：

```json
{
  "type": "invoke",
  "id": "stats_menu",
  "plugin_id": "com.example.dictionary",
  "context": {
    "book": {"id": "...", "title": "...", "author": "...", "file_path": "...", "total_pages": 123},
    "page": 12,
    "total_pages": 123,
    "fixed_layout": false,
    "selection": {"text": "hello", "range": [0, 5]}
  }
}
```

交互式表格触发 `invoke` 时会在 `context` 顶层附加 `"table"` 对象：

```json
{
  "table": {
    "id": "tbl",
    "action": "sort",
    "column": 1,
    "current_column": -1,
    "current_desc": false
  }
}
```

行点击事件：`"action": "row"`，附带 `"row_index"`、`"column"`、`"cells": ["a", "1"]`；插件可据此重新 `register` 更新表格排序/内容或弹窗显示。

阅读区右键菜单项的 `context.selection` 额外包含：

```json
{
  "text": "...",
  "range": [chapter_index, start_offset, end_offset],
  "highlight": {"id": 1, "color": "#FFE066", "style": "background"},
  "note": {"id": 2, "content": "..."}
}
```

`shutdown`：

```json
{"type":"shutdown"}
```

### 3.2 插件 -> 宿主

`register`（可在收到 `init` 后发送，也可随时重新发送以更新贡献或切换语言）：

```json
{
  "type": "register",
  "name": "选中文本统计",
  "description": "统计选中文字字符数与行数",
  "menu_items": [
    {"id": "stats_menu", "label": "选中文本统计...",
     "label_key": "menu.title", "section": "plugins", "order": 50}
  ],
  "toolbar_items": [
    {"id": "stats_toolbar", "label": "文本统计",
     "label_key": "toolbar.label", "order": 120, "active": false}
  ],
  "shortcuts": [
    {"id": "stats_shortcut", "key": "F4", "ctrl": true, "shift": true}
  ],
  "selection_items": [
    {"id": "stats_selection", "label": "统计选中字符",
     "label_key": "selection.label", "order": 150}
  ],
  "left_sidebar": {
    "id": "stats_left", "title": "选中文本统计", "title_key": "panel.title",
    "items": [
      {"kind": "heading", "text": "当前选择", "text_key": "panel.heading"},
      {"kind": "text", "text_key": "panel.hint"},
      {"kind": "kv", "label": "字符数", "label_key": "panel.chars",
       "value": "12", "value_key": null},
      {"kind": "button", "label": "查看当前选择统计",
       "label_key": "panel.button", "action": "stats_toolbar"}
    ]
  },
  "right_sidebar_tabs": [
    {
      "id": "stats", "title": "选中文本统计", "title_key": "panel.title",
      "items": [
        {"kind": "heading", "text_key": "panel.heading"},
        {"kind": "text", "text_key": "panel.hint"},
        {"kind": "button", "label_key": "panel.button", "action": "stats_toolbar"}
      ]
    }
  ]
}
```

- `section`：`plugins`（默认，顶部「插件」菜单）、`tools`、`file`、`view`、`settings`、`help`；
- `key`：SDL 按键名（如 `F4`、`K`、`space`），由主机 `Sdl.get_key_from_name` 转换；
- `label_key` / `title_key` / `text_key` / `value_key` 等字段为主机解析的插件 i18n 键，优先于对应 raw 文本；找不到时回退 raw 文本/预览；
- `left_sidebar`：在左栏「插件」页签显示一个声明式面板；
- `right_sidebar_tabs`：在右侧栏增加页签（与 NotesPanel 页签并列，多提供者时自动显示页签栏）；
- 面板 `items` 支持以下类型（文本类项支持 `align`: `left`/`center`/`right`）：
  - `heading` / `text` / `kv` / `button`（按钮 `action` 为贡献 id）；
  - `progress`：`label`/`label_key` 可选，`percent` 或数值 `value`（0..100，超界截断）；`animated: true` 使用 Bogue `Avar` 平滑动画到目标值；
  - `table`：`id`、`action`（行点击）、`sortable`、`sort_action`、`sort_column`（当前排序列，-1 无）、`sort_desc`；
    `columns` 支持字符串或 `{label, label_key}`；`rows` 为二维数组，单元格支持字符串/数字/布尔或 `{text, text_key}`；表头和单元格按列宽截断并支持插件 i18n；
    `sortable: true` 时表头可点击（显示 ▲/▼），通过 `invoke` 将 `context.table` 回传插件；设置 `action` 时行单元格可点击；
  - `image`：本地图片使用 `path`（或 `src`，插件目录内相对路径，拒绝绝对路径/盘符/`..` 穿越）；远程图片使用 `url`（http/https，需声明 `network` 权限，后台下载到 `cache/plugin_images/` 并校验文件头，完成后自动刷新面板）；可选 `width`/`height` 与 `label`/`label_key` 说明文字；
  - `separator` / `divider`：分隔线；`spacer`：`size`（或 `height`）固定空白高度；
  - **声明式布局 DSL 容器**（可嵌套，子项在 `items` 数组中）：
    - `row`：水平排列，`gap` 间距（默认 8）；每个子项可用 `flex` 权重分配宽度（默认 1.0）；
    - `column` / `group`：垂直排列，`gap` 间距（默认 4）；
    - `card` / `section`：带标题（`label`/`title` 与对应 `*_key`）、`padding` 内边距（默认 10）与浅色背景的容器。
- 每个贡献项的 `id` 在 invoke 时回传给插件；
- 无 `register` 前不显示任何贡献；禁用/进程退出时宿主清空其贡献并刷新界面。

**插件 i18n 资源**：插件目录下 `i18n/<lang>.json`（如 `en.json`、`zh-CN.json`）由宿主扫描时加载；键形如 `menu.title`，宿主通过 `External_plugins.plugin_tr` 按当前界面语言 → 英文 → fallback 解析并应用 RTL 方向处理。宿主在 `init` 与 `language_change` 事件里附带当前语言合并后的 `i18n` 对象，插件自身也可以用它来生成本地化消息。

`commands` / `response`（宿主执行声明式指令）：

```json
{
  "type": "commands",
  "commands": [
    {"cmd": "notify", "message": "...", "message_key": "notify.key"},
    {
      "cmd": "show_dialog",
      "id": "stats_dialog",
      "title": "选中文本统计",
      "title_key": "dialog.title",
      "message": "...",
      "message_key": "dialog.result",
      "controls": [
        {"kind": "input", "id": "note", "label": "输入内容", "label_key": "dialog.input_label",
         "placeholder": "...", "value": "", "max_chars": 200},
        {"kind": "checkbox", "id": "upper", "label": "转换为大写",
         "label_key": "dialog.upper_label", "checked": false},
        {"kind": "select", "id": "style", "label": "样式", "label_key": "dialog.style_label",
         "value": "plain", "options": [
           {"value": "plain", "label": "原样", "label_key": "dialog.style_plain"},
           {"value": "brackets", "label": "加方括号", "label_key": "dialog.style_brackets"}
         ]},
        {"kind": "multiselect", "id": "tags", "label": "标签", "label_key": "dialog.tags_label",
         "values": ["a"], "options": [
           {"value": "a", "label": "Alpha", "label_key": "dialog.tag_a"},
           {"value": "b", "label": "Beta", "label_key": "dialog.tag_b"}
         ]}
      ],
      "buttons": [
        {"id": "ok", "label": "确定", "label_key": "ok", "primary": true}
      ]
    },
    {"cmd": "refresh"}
  ]
}
```

- `notify`：显示信息弹窗（支持 `message_key`）；
- `show_dialog`：显示声明式弹窗（支持 `title_key` / `message_key` / 按钮 `label_key`）：
  - 表单控件通过 `controls` 数组声明，按顺序渲染，支持四种 `kind`：
    - `input`：单行输入框，字段 `id`（默认 `input`）、`label`/`label_key`、`placeholder`、`value`、`max_chars`（1..500，默认 200）；
    - `checkbox`：复选框，字段 `id`（默认 `checkbox`）、`label`/`label_key`、`checked`（默认 `false`）；
    - `select`：单选选项按钮组（自动换行），字段 `id`（默认 `select`）、`label`/`label_key`、`value`、`options`（字符串或 `{value, label, label_key}`）；默认值不在选项中时回退到第一项；
    - `multiselect`：多选选项按钮组，字段 `id`（默认 `multiselect`）、`label`/`label_key`、`values`（字符串数组，过滤为有效选项并去重）、`options`；
  - 兼容旧的单个 `input` 对象（等价于 `controls` 中 id 为 `input` 的输入框）；
  - 按钮点击后关闭弹窗并向插件发送 `dialog_button` 事件，附带 `values` 对象（各控件 id → 字符串 / 布尔 / 字符串数组）；如果存在输入框（旧 `input` 或 `controls` 中第一个 `input`），同时附带兼容字段 `input_value`；
- `refresh`：请求宿主刷新界面贡献（重新发送 `register` 也会触发刷新，包括侧栏/右侧栏面板）；
- 未识别的指令忽略并记录日志。

## 四、宿主内部实现

- `gui/external_plugins.ml`：插件目录扫描、manifest 解析校验（含 runtime/abi/签名形状）、子进程管理与 Windows Job Object 生命周期沙箱、行 JSON 协议、后台读线程 + 主线程队列、贡献解析与权限裁剪、事件分发（按权限过滤、定向发送）、启停/重载/热重载/卸载 API、远程图片缓存；
- `gui/external_plugins_plugin.ml`：隐藏的内部 `GUI_PLUGIN` 桥接插件：
  - 将外部插件贡献映射到现有 `Gui_plugin_registry` 菜单/工具栏/快捷键/右键菜单/侧栏贡献点；
  - 接收 `register` / `commands` 并调用 `Ui_dialogs` 显示声明式弹窗（含表单控件）；
  - 递归渲染声明式面板/布局 DSL/交互式表格/动画进度/本地与远程图片；
  - 将书籍/翻页/主题/语言/选区生命周期事件转发给外部插件；
  - 用 Bogue `Timeout` 轮询 incoming queue（约 60ms），避免阻塞 UI 线程；
- `plugin_sdk/plugin_sdk.ml`（`Plugin_sdk` 库）：原生 `.cmxs` 插件的稳定门面（context、菜单/工具栏/快捷键/右键菜单/侧栏/右侧栏页签/on_load/on_unload，以及 `empty_plugin`/`menu_item`/`panel` 等构造辅助）；
- `gui/native_plugins.ml`：Dynlink 加载 `.cmxs`、注册钩子捕获、活动插件表、文件变化检测（需重启）、停用/遗忘；
- `gui/native_plugins_plugin.ml`：隐藏的内部 `GUI_PLUGIN` 桥接原生插件贡献到 GUI 贡献点并构造 `Plugin_sdk.context`；
- `gui/gui_plugin_registry.ml`：`register_hidden` 隐藏桥接插件不显示在插件列表/插件管理中，但贡献点照常生效；
- `gui/plugin_manager_dialog.ml`：内置/内核/外部插件分区，外部条目显示状态、权限、签名状态（已签名/未签名及公钥指纹）、启用/禁用、打开目录、查看日志、重新加载、卸载；
- `gui/plugin_market.ml` / `gui/plugin_market_dialog.ml` / `gui/http_client.ml`：市场索引解析（含分类/标签/评分/下载量/签名信息）、URL 解析、HTTP GET（WinHTTP stub，16MB 上限，支持共享）、下载与 SHA-256 校验、市场弹窗（URL/搜索/分类过滤/状态/安装更新）；
- `gui/sha256.ml` / `gui/sha512.ml` / `gui/ed25519.ml` / `gui/plugin_signing.ml`：纯 OCaml 哈希与 Ed25519 签名验证、签名负载 canonical JSON 与目录文件哈希；
- `gui/win_job_stub.c`：Windows Job Object（`JOB_OBJECT_LIMIT_KILL_ON_JOB_CLOSE`）创建/绑定/关闭；
- `main/main.ml`：创建 `plugins` 目录，启动时扫描并恢复 `plugin.external.<id>` 启用状态，注册 ExternalPlugins 与 NativeOcamlPlugins 两个隐藏桥接插件；
- 设置键：`plugin.external.<id>` = `"0"` / `"1"`；`plugin.external.<id>.consent` = 权限签名；`plugin_market_url`；`plugin.dev_watch` = `"1"` 开启开发热重载（或环境变量 `LABB_PLUGIN_DEV_WATCH=1`）。

### 线程与安全注意

- 读插件 stdout 在后台线程执行，只往线程安全队列投递消息；
- 所有状态修改、UI 刷新、插件操作、命令解析都在主线程执行（Bogue Timeout 轮询）；远程图片下载在线程池中完成并通过 `Bogue.Sync.push` 请求刷新；
- 通信内容按 UTF-8 处理（示例/模板插件显式 `reconfigure(encoding="utf-8")`）；
- 已实现：权限提示/授权与宿主端权限裁剪、包与入口 SHA-256 校验、Ed25519 包签名验证、进程停止超时强杀、Windows Job Object 随宿主退出清理子进程树、插件资源路径防穿越、插件私有数据目录、弹窗事件定向发送；
- 外部进程仍以当前用户权限运行，未启用 OS 级文件系统/网络隔离；原生 `.cmxs` 插件在宿主进程内运行，仅应安装受信任插件；完整操作系统沙箱与公钥信任库/吊销属于可选后续增强。

## 五、已实现内容清单

- manifest 字段校验：id 合法性、`api_version` 必须为 1、`min_app_version` 比较、`runtime = process | ocaml-cmxs`、原生 `abi` 校验、entrypoint 必填、`sha256`/`signature` 形状校验；
- 扫描 `data_dir/plugins/*/manifest.json`；非法 manifest 与无效签名以错误状态出现在插件管理列表中；
- 插件启停持久化到 `plugin.external.<id>`；权限非空的插件需要先通过插件管理授权（`plugin.external.<id>.consent` 保存权限签名，权限变化会使授权失效并重新要求授权）；禁用时停止子进程/注销原生插件并清空贡献，重新启用时重启/重新激活；
- 进程外 JSON-RPC v1：init / event / invoke / shutdown / register / commands / response；
- 贡献点：菜单、工具栏、快捷键、阅读区右键菜单项；
- 声明式 UI：`notify` 弹窗、`show_dialog` 弹窗（`input`/`checkbox`/`select`/`multiselect`，`dialog_button` 回传 `values` 与兼容的 `input_value`）；
- 声明式面板：heading / text / kv / button / progress（含动画）/ table（只读与可排序/行点击交互）/ image（本地与远程缓存）/ separator / spacer，以及 row / column / group / card / section 布局 DSL；
- 权限模型：权限授权提示 + 贡献点/事件/指令/上下文按权限裁剪/过滤；`dialog_button` 只发给发起插件；
- 事件转发：开书/关书/翻页/主题/语言/选区变化、弹窗按钮事件（按权限过滤）；
- 插件管理弹窗外部插件分区：名称、版本、说明、作者、签名状态/指纹、错误信息、启停、打开目录、查看日志、重新加载、卸载；
- 插件自带 i18n 资源加载：`i18n/<lang>.json`；贡献项/面板/弹窗支持 `*_key` 字段，宿主按当前语言解析并 RTL 可视化；`init`/`language_change` 向插件下发合并词表；
- SHA-256 入口校验（`gui/sha256.ml`）；Ed25519 包签名（`gui/sha512.ml` + `gui/ed25519.ml` + `tools/plugin_signing.py`，`pack-plugin.py --key`，宿主在扫描/启动/安装时校验，UI 显示签名状态）；
- 本地插件安装：`External_plugins.install_zip` 安全解压、校验 manifest/sha256/签名、替换目录、重新扫描并重启启用插件；
- 打包与脚手架工具：`tools/pack-plugin.py`、`tools/new-plugin.py`、`tools/plugin-template/`（Python）、`tools/plugin-template-node/`（Node.js）、`tools/build-market-index.py`；
- 插件市场：索引解析、分类/搜索过滤、评分/下载量/签名标记展示、异步 HTTP GET 下载/包 SHA-256 校验/安装更新；
- 插件管理便利项：打开目录、查看日志、重新加载；开发热重载（`plugin.dev_watch` / `LABB_PLUGIN_DEV_WATCH`，目录最新 mtime 变化自动重载）；
- 原生 `.cmxs` 插件：`Plugin_sdk` 稳定门面、`runtime = ocaml-cmxs`、`abi` 校验、Dynlink 加载、GUI 贡献桥接、禁用/启用复用已加载模块、文件变化提示重启；
- 示例/模板：`examples/plugins/selection_stats/`（含 `market.json`）、Python 与 Node.js 脚手架模板、测试用原生插件 `tests/native_plugin_test/`；
- 核心测试：manifest/ABI/签名校验、权限裁剪、i18n 解析、贡献注册、面板/布局 DSL/交互表格字段、弹窗控件（含多选）解析、invoke 指令回调、权限 consent 门禁/授权/持久化、禁用/启用/重载、卸载、日志末尾读取、目录修改时间检测、脚手架生成（Python/Node）、非法 manifest 错误展示、SHA-256/SHA-512/Ed25519 测试向量、签名包打包/安装/篡改拒绝、zip 安装/卸载、市场索引解析/元数据/URL 解析/下载 SHA-256 校验、原生 .cmxs 加载/贡献/停用/复用/变更重启提示（当前 677 项通过）。

## 六、可选后续增强（非阻塞）

1. **操作系统级沙箱**：限制插件子进程文件系统/网络访问（当前提供权限裁剪、资源路径限制、Job Object 生命周期隔离与独立数据目录）；
2. **公钥信任库与吊销**：签名校验已实现，后续可增加发布者公钥信任/固定（TOFU/白名单）与密钥吊销列表；
3. **市场服务端**：已提供静态索引生成与托管格式，后续可部署带评分/评论/下载统计后端的市场服务；
4. **更多 SDK 模板**：Python / Node.js 模板已提供，可按需增加其他语言模板；
5. **原生 `.cmxs` 热重载**：受 OCaml Dynlink 不支持卸载模块限制，文件变化后需重启应用（进程外插件已支持开发热重载）。

## 七、实施阶段

1. **阶段 1（已完成）**：manifest + 扫描 + 进程协议 + 贡献桥接 + 声明式弹窗 + 插件管理外部区 + 示例；
2. **阶段 2（已完成）**：插件 i18n、声明式面板（含进度/表格/图片/分隔线/布局 DSL）、弹窗表单控件（输入框/复选框/选择项/多选）、权限授权与权限裁剪、SHA256 入口校验、进程 watchdog、打开目录/日志查看；
3. **阶段 3（已完成）**：打包工具、本地 zip 安装、SHA256 与 Ed25519 签名校验、插件市场（索引/搜索/分类/评分/下载/更新/安装）、索引生成与发布工具、Python/Node.js 脚手架；
4. **阶段 4（已完成）**：原生 OCaml `.cmxs` SDK 门面、ABI 校验、Dynlink 加载与 GUI 贡献桥接、插件重载与开发热重载（原生模块重启限制已文档化）。

## 八、开发者示例

- 进程外插件示例：[examples/plugins/selection_stats/](../examples/plugins/selection_stats/)；
- 脚手架：`tools/new-plugin.py`（`--template python` 默认 / `--template node`）；
- 原生插件 SDK：见 [plugin_sdk/plugin_sdk.mli](../plugin_sdk/plugin_sdk.mli) 与测试插件 [tests/native_plugin_test/native_plugin_test.ml](../tests/native_plugin_test/native_plugin_test.ml)；
- 开发者最小步骤：
  1. `python tools/new-plugin.py myplugin --id com.example.myplugin --name "My Plugin"`（或 `--template node`）；
  2. 复制到 `%LOCALAPPDATA%\LearningABook\plugins\<id>\` 或在插件管理中安装 zip；
  3. 插件日志写 `stderr`（`plugin.log`），可在插件管理弹窗「查看日志」查看；
  4. 打包：`python tools/pack-plugin.py myplugin`；签名：`python tools/plugin_signing.py keygen -o key.json` 后加 `--key key.json`；
  5. 发布：把 zip 与 `python tools/build-market-index.py <zip目录> -o dist/index.json` 生成的索引放到 HTTP 服务器，并把 URL 填入插件市场地址。
