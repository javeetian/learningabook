# 插件系统设计（外部插件协议 v1）

**状态**：阶段 1 MVP、阶段 2 插件 i18n/声明式左右侧栏面板/弹窗输入框/权限授权提示、SHA256 入口校验、插件打包工具与本地 zip 安装、进程退出 watchdog、插件市场（索引获取/下载/更新/安装）、声明式表单控件（输入框/复选框/选择项）与丰富面板项（进度/表格/图片/分隔线）、插件管理打开目录/日志查看、插件脚手架工具已完成（2026-12-27）
**相关代码**：`gui/external_plugins.ml`、`gui/external_plugins_plugin.ml`、`gui/sha256.ml`、`gui/gui_plugin_registry.ml`、`gui/plugin_manager_dialog.ml`、`gui/file_dialog.ml`、`gui/app_chrome.ml`、`main/main.ml`、`tools/pack-plugin.py`、`tools/new-plugin.py`、`tools/plugin-template/`、`examples/plugins/selection_stats/`

## 一、目标和原则

插件系统要解决的问题：

1. 第三方开发者无需重新编译主程序即可安装/更新/卸载插件；
2. 插件不能因为主程序升级或内部接口变化就整体失效；
3. 插件崩溃、版本不兼容或配置错误不能影响主程序启动和阅读；
4. 尽量复用已经完成的 GUI 插件贡献点与插件管理框架；
5. 为后续插件市场、hash/签名校验、权限控制留出稳定扩展点。

核心判断：**第一版不把第三方插件绑定到 Bogue/OCaml 内部 ABI**。

- 原生的 OCaml `.cmxs` 插件要求编译器版本（4.14.2）、依赖库版本、接口 CRC 与主程序完全一致；主程序修改任一 GUI 接口或升级 Bogue 后，第三方插件都会失效；
- `.cmxs` 插件与主程序同进程，拥有完整权限，也无法隔离崩溃；
- 插件作者需要安装完全相同的 OCaml + dune + Bogue 工具链，门槛过高。

因此采用两层架构：

| 层 | 运行方式 | 用途 | 状态 |
|---|---|---|---|
| 内置插件 | 进程内静态注册（`GUI_PLUGIN` / `Kernel` / `Format_plugin`） | 阅读器核心功能、Notes/Translation/DocumentTools 等内置 GUI 插件、全部书籍格式 | 已有，保持 |
| 外部插件 | 独立子进程 + stdin/stdout JSON-RPC（本协议 v1） | 第三方插件：翻译源、词典、统计、导出、TTS、AI、同步等 | 阶段 1 已实现基础 |
| 原生动态插件（可选） | OCaml `.cmxs` + `Dynlink` | 将来仅面向受信任、需要任意 Bogue 自定义布局的深度插件 | 暂不做 |

## 二、插件包格式

插件安装目录：

```text
%LOCALAPPDATA%\LearningABook\plugins\<目录名>\
  manifest.json
  plugin.exe              # 或 plugin.py / 其他可执行文件
  plugin.log              # 运行时由宿主创建，记录插件 stderr
  assets/                 # 可选资源
  i18n/                   # 可选（后续插件自带翻译资源）
```

> 数据目录被 `EBOOK_READER_DATA` 覆盖时，插件目录为 `%EBOOK_READER_DATA%\plugins\`。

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
  "permissions": ["reader.selection", "ui.menu", "ui.dialog", "network"],
  "sha256": "可选：entrypoint 本地文件的 SHA-256（64 位小写 hex）"
}
```

字段说明：

- `id`：必填，插件唯一标识；只允许字母、数字、`.`、`_`、`-`，最长 80 字符；设置键为 `plugin.external.<id>`；
- `name` / `version` / `description` / `author`：展示信息（插件可通过 `register` 消息覆盖本地化名称/说明）；
- `api_version`：必填整数，当前只支持 `1`；不匹配的插件被拒绝加载；
- `min_app_version`：可选，四段版本号；大于当前应用版本 `Ui_dialogs.app_version` 时拒绝加载；
- `runtime`：当前只支持 `"process"`；保留未来 `"ocaml-cmxs"` 等值；
- `entrypoint`：相对路径时优先在插件目录下解析（如 `plugin.exe`、`plugin.py`），否则按命令名交给系统查找；
- `args`：可选参数数组；支持 `${plugin_dir}` 占位符替换为插件绝对目录；
- `permissions`：权限声明；非空时插件默认禁用，启用前由插件管理弹窗列出权限并请求授权，确认后持久化 `plugin.external.<id>.consent`（权限列表签名，权限变化会自动失效并重新要求授权）；后续 enforcement 继续加强；
- `sha256`：可选；填写时必须是 64 位十六进制 SHA-256，宿主启动插件前校验 entrypoint 本地文件的 SHA-256，不匹配则拒绝启动并显示错误（打包工具会自动计算并写入）。

启动环境变量：`LABB_PLUGIN_ID`、`LABB_PLUGIN_DIR`、`LABB_API_VERSION`。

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
      "changelog": "..."
    }
  ]
}
```

- `download_url` 可为绝对 URL 或相对索引地址解析；
- 「插件 → 插件市场...」或插件管理弹窗的「插件市场...」打开市场弹窗：
  - URL 输入框 + 刷新按钮
  - 列表显示名称/版本/作者/描述，已安装/可更新/不兼容当前应用版本状态
  - 安装/更新按钮异步下载 zip，校验索引 `sha256` 后调用 `External_plugins.install_zip`，成功后刷新 UI
  - 下载/网络请求在后台线程执行，UI 保持响应；失败显示错误信息

### 本地打包与安装

- 打包工具 `tools/pack-plugin.py <plugin_dir> [--output dist/<id>-<version>.zip] [--write-manifest]`：
  - 校验 manifest 基础字段；
  - 若 entrypoint 是插件目录内本地文件，自动计算 SHA-256 写入 zip 内 manifest（可选同步源文件）；
  - 跳过 `plugin.log`、`__pycache__`、`dist`、`.git`、`*.pyc` 等生成文件；
  - 输出可安装的 zip 插件包。
- 应用内安装：「插件 → 内置... → 安装本地插件...」选择 `.zip`：
  - 使用 camlzip 安全解压（拒绝绝对路径、盘符和 `..` 路径穿越，单文件上限 50MB）；
  - 校验 manifest 与 `sha256`；
  - 停止旧版本、替换 `plugins/<id>/` 目录、重新扫描插件并重启启用插件；
  - 成功/失败通过信息弹窗提示。
- 插件管理便利项：外部插件条目提供「打开目录」「查看日志」「卸载」按钮：
  - 「打开目录」用系统文件管理器打开 `plugins/<id>/`（`App_chrome.open_folder`，Windows 复用 `ShellExecuteW`）；
  - 「查看日志」弹窗显示 `plugin.log` 末尾最多 200 行（`External_plugins.read_log_tail`，超过 256KB 时只读末尾），便于排查插件 stderr 输出/异常。

### 插件脚手架（SDK 模板）

- 生成器 `tools/new-plugin.py <目标目录> --id <插件 id> [--name ...] [--version ...] [--description ...] [--author ...] [--permissions "a,b"|none] [--entrypoint python|...] [--use-current-python] [--args "...|..."] [--force]`：
  - 模板位于 `tools/plugin-template/`（`plugin.py.tmpl`、`i18n/en.json.tmpl`、`i18n/zh-CN.json.tmpl`、`README.md.tmpl`）；
  - 生成 `manifest.json`、`plugin.py`、`i18n/en.json`、`i18n/zh-CN.json`、`README.md`；
  - 示例插件演示菜单/工具栏/右键菜单项、右侧栏页签面板（heading / text / kv / progress / separator / table / button）、弹窗表单控件（input / checkbox / select）与 `dialog_button` 事件 `values` 回传；
  - `--use-current-python` 将当前 Python 解释器路径写入 manifest `entrypoint`（Windows 上 PATH 无 `python` 时可用）；
  - 目标目录非空时默认拒绝覆盖（`--force` 允许）。
- 生成后可直接用 `tools/pack-plugin.py` 打包；`pack-plugin.py` 仅对插件目录内的 entrypoint 文件计算 `sha256`，目录外的解释器路径不会写入错误的哈希。

## 三、进程协议（v1）

- 宿主与插件通过子进程 `stdin` / `stdout` 通信；
- **每行一个 JSON 对象，UTF-8 编码**；
- `stdout` 只能输出协议 JSON；调试/异常日志必须写 `stderr`，宿主会把 `stderr` 重定向到插件目录下 `plugin.log`；
- 插件收到 `shutdown` 或 stdin EOF 后应退出；宿主禁用/退出插件时发送 `shutdown` 并关闭 stdin。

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
  "data_dir": "C:\\Users\\...\\LearningABook"
}
```

事件 `event`（字段扁平放在顶层）：

```json
{"type":"event","name":"book_open","book_id":"...","title":"...","author":"...","file_path":"...","total_pages":123}
{"type":"event","name":"book_close"}
{"type":"event","name":"page_change","page":12,"total_pages":123}
{"type":"event","name":"theme_change","theme":"dark"}
{"type":"event","name":"language_change","language":"en"}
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
- `label_key` / `title_key` / `text_key` / `label_key` / `value_key` 等字段为主机解析的插件 i18n 键，优先于对应 raw 文本；找不到时回退 raw 文本/预览；
- `left_sidebar`：在左栏「插件」页签显示一个声明式面板；
- `right_sidebar_tabs`：在右侧栏增加页签（与 NotesPanel 页签并列，多提供者时自动显示页签栏）；
- 面板 `items` 支持 `heading` / `text` / `kv` / `button` / `progress` / `table` / `image` / `separator`（或 `divider`）：
  - `progress`：`label`/`label_key` 可选，`percent` 或数值 `value`（0..100，超界截断），显示标题与进度条；
  - `table`：`columns` 支持字符串或 `{label, label_key}`；`rows` 为二维数组，单元格支持字符串/数字/布尔或 `{text, text_key}`；表头和单元格按列宽截断并支持插件 i18n；
  - `image`：`path`（或 `src`）为插件目录内相对路径，拒绝绝对路径/盘符/`..` 穿越；可选 `width`/`height` 与 `label`/`label_key` 说明文字（自适应保持比例）；
  - `separator`：分隔线；
  - 按钮点击向插件发送 `invoke`（`action` 为贡献 id）；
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
  - 表单控件通过 `controls` 数组声明，按顺序渲染，支持三种 `kind`：
    - `input`：单行输入框，字段 `id`（默认 `input`）、`label`/`label_key`、`placeholder`、`value`、`max_chars`（1..500，默认 200）；
    - `checkbox`：复选框，字段 `id`（默认 `checkbox`）、`label`/`label_key`、`checked`（默认 `false`）；
    - `select`：选择项（渲染为可换行的选项按钮组，单选），字段 `id`（默认 `select`）、`label`/`label_key`、`value`、`options`（字符串或 `{value, label, label_key}`）；默认值不在选项中时回退到第一项；
  - 兼容旧的单个 `input` 对象（等价于 `controls` 中 id 为 `input` 的输入框）；
  - 按钮点击后关闭弹窗并向插件发送 `dialog_button` 事件，附带 `values` 对象（各控件 id → 字符串或布尔值）；如果存在输入框（旧 `input` 或 `controls` 中第一个 `input`），同时附带兼容字段 `input_value`；
- `refresh`：请求宿主刷新界面贡献（重新发送 `register` 也会触发刷新，包括侧栏/右侧栏面板）；
- 未识别的指令忽略并记录日志。

## 四、宿主内部实现

- `gui/external_plugins.ml`：插件目录扫描、manifest 解析校验、子进程管理、行 JSON 协议、后台读线程 + 主线程队列、贡献解析、事件分发、启停/卸载 API；
- `gui/external_plugins_plugin.ml`：隐藏的内部 `GUI_PLUGIN` 桥接插件：
  - 将外部插件贡献映射到现有 `Gui_plugin_registry` 菜单/工具栏/快捷键/右键菜单贡献点；
  - 接收 `register` / `commands` 并调用 `Ui_dialogs` 显示声明式弹窗；
  - 将 `on_book_open`、`on_page_change`、`on_theme_change`、`on_language_change`、`on_selection` 转发给外部插件；
  - 用 Bogue `Timeout` 轮询 incoming queue（约 60ms），避免阻塞 UI 线程；
- `gui/gui_plugin_registry.ml`：新增 `register_hidden`，隐藏桥接插件不显示在插件列表/插件管理中，但贡献点照常生效；
- `gui/plugin_manager_dialog.ml`：新增「外部 / External」分区，列出外部插件、状态、错误、启用/禁用、打开目录、查看日志、卸载；
- `main/main.ml`：创建 `plugins` 目录，启动时扫描并恢复 `plugin.external.<id>` 启用状态，注册隐藏桥接插件；
- 设置键：`plugin.external.<id>` = `"0"` / `"1"`。

### 线程与安全注意

- 读插件 stdout 在后台线程执行，只往线程安全队列投递消息；
- 所有状态修改、UI 刷新、插件操作、命令解析都在主线程执行（Bogue Timeout 轮询）；
- 通信内容按 UTF-8 处理（Python 示例插件显式 `reconfigure(encoding="utf-8")`）；
- 外部进程目前以当前用户权限运行，无强制权限隔离；已实现权限提示/授权、包与入口 SHA-256 校验、进程停止超时强杀；后续版本继续加强包签名与目录沙箱。

## 五、阶段 1 MVP 及阶段 2 部分已实现内容

- manifest 字段校验：id 合法性、`api_version` 必须为 1、`min_app_version` 比较、`runtime = process`、entrypoint 必填；
- 扫描 `data_dir/plugins/*/manifest.json`；非法 manifest 会以错误状态出现在插件管理列表中；
- 插件启停持久化到 `plugin.external.<id>`；权限非空的插件需要先通过插件管理授权（`plugin.external.<id>.consent` 保存权限签名，权限变更会使授权失效并重新要求授权）；禁用时停止子进程并清空贡献，重新启用时重启子进程；停止时先发送 `shutdown` 并关闭 stdin，超过 1 秒仍未退出则强制结束进程并回收；
- 进程外 JSON-RPC v1：init / event / invoke / shutdown / register / commands / response；
- 贡献点：菜单、工具栏、快捷键、阅读区右键菜单项；
- 声明式 UI：`notify` 弹窗、`show_dialog` 弹窗（标题/消息/按钮/按钮事件回调）；表单控件支持 `input` 单行输入框、`checkbox` 复选框、`select` 选择项（可换行选项按钮组），兼容旧 `input` 字段；按钮事件回传 `values` 对象与兼容的 `input_value`；
- 权限授权提示：插件管理点击启用权限非空插件时弹出权限列表确认，允许后写入 consent 并启用；
- 事件转发：开书/关书/翻页/主题/语言/选区变化、弹窗按钮事件；
- 插件管理弹窗外部插件分区：名称、版本、说明、作者、错误信息、启停、打开目录、查看日志、卸载；
- 示例插件 `examples/plugins/selection_stats/`（Python 3，插件自带 `i18n/en.json` 与 `i18n/zh-CN.json`，中英文切换）；
- 插件自带 i18n 资源加载：`i18n/<lang>.json`；贡献项/面板/弹窗支持 `*_key` 字段，宿主按当前语言解析并 RTL 可视化；`init`/`language_change` 向插件下发合并词表；
- 声明式侧栏与右侧栏页签：`left_sidebar` 面板显示在左栏「插件」页签；`right_sidebar_tabs` 与既有右侧栏提供者（NotesPanel）并列显示页签；面板项支持 heading / text / kv / button / progress / table / image / separator，按钮点击通过 `invoke` 回调插件；表格单元格/表头支持 i18n 键，图片路径限制在插件目录内；
- SHA-256 入口校验：`gui/sha256.ml` 纯 OCaml 实现；manifest `sha256` 在启动与 zip 安装时校验；
- 本地插件安装：`External_plugins.install_zip` 安全解压、校验、替换目录、重新扫描并重启启用插件；插件管理弹窗增加「安装本地插件...」按钮（复用文件对话框，筛选 `.zip`）；
- 打包与脚手架工具：`tools/pack-plugin.py`（仅在 entrypoint 位于插件目录内时写入 sha256）、`tools/new-plugin.py` + `tools/plugin-template/` 生成可直接运行/打包的示例插件骨架；
- 插件管理便利项：「打开目录」（`App_chrome.open_folder`）与「查看日志」（`External_plugins.read_log_tail` 显示 `plugin.log` 末尾 200 行）；
- 插件市场：`gui/plugin_market.ml`（索引解析/URL 解析/异步 HTTP GET 下载/包 SHA-256 校验）、`gui/plugin_market_dialog.ml`（URL 配置、列表、已安装/可更新/不兼容状态、安装/更新）、`win_http_stub.c` 新增 `caml_http_get`（响应上限提升至 16MB）；「插件」菜单新增「插件市场...」，插件管理弹窗新增市场按钮；
- 核心测试：manifest 校验、i18n 解析、贡献注册、左侧/右侧面板贡献（含 progress/table/image/separator 字段）、声明式弹窗控件解析（input/checkbox/select）、invoke 指令回调、权限 consent 门禁/授权/持久化、禁用/启用、卸载、日志末尾读取、插件脚手架生成、非法 manifest 错误展示、SHA-256 测试向量、sha256 不匹配拒绝、zip 安装/卸载、市场索引解析/URL 解析/下载 SHA-256 校验（当前 617 项通过）。

## 六、尚未实现（后续阶段）

1. **更丰富的声明式 UI**：多选、可交互/可排序表格、进度动画、网络图片与自定义布局 DSL（输入框/复选框/选择项/进度条/只读表格/本地图片/分隔线已实现）；
2. **权限与安全增强**：包签名（如 Ed25519）、目录沙箱、更强权限执行（权限提示/授权、包 SHA-256 与入口 SHA-256 已实现）；
3. **插件生态部署**：托管插件市场索引/包与签名发布流程、评分/分类/更新检查（客户端市场功能已实现）；
4. **插件开发工具**：更多语言 SDK 模板（Python 模板与脚手架、基础打包工具已实现）、调试/热重载辅助；
5. **可选原生 OCaml 插件**：稳定 `Plugin_sdk` 门面 + `.cmxs` + ABI 校验，仅面向受信任插件。

## 七、实施路线

1. **阶段 1（已完成）**：manifest + 扫描 + 进程协议 + 贡献桥接 + 声明式弹窗 + 插件管理外部区 + 示例；
2. **阶段 2（主体完成）**：插件 i18n 资源、声明式侧栏/右侧栏面板（含进度/表格/图片/分隔线）、弹窗输入框/复选框/选择项、权限授权提示、SHA256 入口校验、进程 watchdog、插件管理打开目录/日志查看已实现；剩余多选/交互式控件与布局 DSL；
3. **阶段 3（客户端与基础工具完成）**：打包工具、本地 zip 安装、SHA256 校验、插件市场索引/下载/更新/安装、插件脚手架 `new-plugin.py` + 模板已实现；剩余包签名、服务端索引托管与签名发布流程；
4. **阶段 4**：可选原生 OCaml `.cmxs` SDK（受信任深度插件）与热重载；
5. **阶段 5**：插件市场 UI 增强（评分/分类/更新检查，可选）。

## 八、开发者最小示例

参见 [examples/plugins/selection_stats/](../examples/plugins/selection_stats/) 与脚手架 `tools/new-plugin.py`（模板 `tools/plugin-template/`）：

- `manifest.json` 声明 `entrypoint` 和 `args`；
- `plugin.py` 读取 stdin 每行 JSON，收到 `init` 后发送 `register` 贡献菜单/工具栏/快捷键/右键菜单项/侧栏面板，收到 `invoke` 后发送 `commands`（`notify` / `show_dialog`）；弹窗表单按钮触发 `dialog_button` 事件并回传 `values`；
- 调试日志写 `stderr`（见插件目录 `plugin.log`），不要污染 `stdout`；可在插件管理弹窗中点击「查看日志」。
