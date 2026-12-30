# 课堂模式设计（局域网同步 + 公网中继 + 课堂互动）

**状态**：阶段 1–4 已实现（2026-12-27），包括局域网 TCP 课堂、跟随翻页、教师高亮浮层、课堂讨论、随堂投票、举手、课堂记录导出、连线/排序/数值题型、AI 助手示例插件，以及**纯 OCaml WebSocket 客户端 + 公网中继服务器**（`ws://` 与基于 ocaml-tls 的 `wss://`）；公网中继支持跨网络创建/加入课堂并复用同一课堂消息协议；TLS 客户端支持系统信任库、内置 Mozilla CA bundle 兜底与自定义 CA 文件。**阶段 0 版权与合规改造已实施（2026-12-29）**：高亮正文不再经网络传输、聊天/测验/投票长度限制、应用内合规提示与用户协议/隐私政策/版权投诉入口、中继限流与日志脱敏部署文档（[relay-deploy.md](relay-deploy.md)、[terms-of-service-zh.md](terms-of-service-zh.md)、[privacy-policy-zh.md](privacy-policy-zh.md)）。**阶段 1 运营骨架已实施（2026-12-29）**：`/health` 匿名聚合指标、Docker/Compose 示例、App 创建/加入弹窗中继节点预设（设置/环境变量/内置 `assets/relay_presets.json`，保留手动 URL）与 `tools/relay-loadtest.py` 压测脚本（100/303/505 连接本机回环基线）。**阶段 2 实时语音 MVP 已实施（2026-12-29）**：`audio_*` 控制消息、UDP 单房间音频转发（LAN 教师 UDP 中继 + 公网中继 `--audio-port`）、G.711 μ-law 8kHz、抖动缓冲/混音、SDL2 采集/播放、教师广播/学生申请允许发言/全体与个人静音、语音 UI 与多语言。**阶段 3 核心项已实施（2026-12-29）**：Opus 编解码（动态 libopus + μ-law 回退 + 协商）、轻量 AEC/降噪/AGC、WSS 二进制音频降级、端到端音频加密（X25519 + AES-256-GCM + 成员离开密钥轮换 + token 防泄露）。**阶段 4 可代码化运维收尾已实施（2026-12-29）**：运维/监控/滥用与投诉/升级回滚/灾备手册 [relay-operations.md](relay-operations.md)、`relay-loadtest.py` 音频 UDP/WSS 压测与基线、语音区加密/传输状态显示；详见 [classroom-production-plan.md](classroom-production-plan.md) 4.7、4.8 节。后续实际节点部署、真实声卡验收与剩余人工项见 [classroom-production-plan.md](classroom-production-plan.md)。

## 一、目标与原则

1. 不依赖外网和账号：教师在应用内创建课堂，学生在同一局域网输入地址 + 房间码即可加入；
2. 课堂模式作为内置 GUI 插件 `Classroom` 实现，可在「插件 → 内置...」中启停；
3. 先跑通课堂主链路：模式切换 → 创建/加入 → 跟随教师翻页 → 教师高亮浮层 → 讨论 → 测验；
4. 传输层与消息协议分离：支持局域网 **TCP + JSON Lines** 与 **WebSocket（`ws://` / `wss://`）公网中继** 两种传输，复用同一课堂消息协议；
5. 课堂浮层高亮只存在于内存，不写入学生本地数据库；学生个人笔记/高亮不受影响。

**相关代码**：`gui/classroom_protocol.ml`、`gui/classroom_session.ml`、`gui/classroom_plugin.ml`、`gui/ws_client.ml`、`gui/tls_support.ml`、`gui/tls_transport.ml`、`gui/http_client.ml`、`tools/classroom-relay.py`、`gui/runtime_state.ml`、`gui/window_view_controller.ml`、`gui/menubar.ml`、`gui/window_commands.ml`、`gui/annotation_model.ml`、`gui/right_sidebar.ml`、`main/main.ml`

## 二、界面与模式切换

### 2.1 课堂入口

- 不再单独提供顶部“模式”菜单；课堂入口统一由内置 GUI 插件 `Classroom` 提供：
  - 顶部「插件」菜单中的「课堂模式」：打开课堂入口弹窗（创建课堂 / 加入课堂 / 取消）；若已在课堂中则切回课堂布局与右侧课堂页签；
  - 工具栏「课堂模式」按钮（工具栏显示时）；
  - 右侧栏「课堂模式」页签：未连接时直接显示创建/加入按钮；
- 离开课堂通过「插件」菜单「离开课堂」或右侧课堂页签「离开课堂」按钮，恢复进入前的阅读布局。
- 课堂模式进入时保存阅读布局快照（左右栏可见性、当前右侧页签），退出课堂时恢复。
- 课堂模式布局：
  - 左侧栏：按需自动展开，保留目录/书签/插件页签；课堂成员、讨论、测验等集中在右侧「课堂」页签；
  - 右侧栏：自动展开并选中「课堂」页签（`Classroom:classroom`）；
  - 窗口尺寸/正文区域沿用现有侧栏切换机制，不破坏现有 F5–F12 视图开关；
  - 退出课堂后恢复进入前的侧栏状态和右侧页签。

### 2.2 课堂页签（右侧栏）

课堂插件贡献一个 `Classroom:classroom` 右侧栏页签，显示：

- 连接状态：`未连接 / 连接中 / 已连接 / 重连中 / 已断开`，房间码、成员数量；
- 教师/学生身份、当前课堂教材名称；
- 学生端：「跟随老师」开关、教师当前页码、「回到老师页面」按钮、锁定跟随提示；
- 教师端：房间地址（本机局域网 IP:端口）或中继地址（`Relay: ws://...`）、房间码、学生列表；「开始测验」「结束测验」入口；
- 右侧课堂页签采用卡片分区布局：课堂信息 / 语音 / 课堂互动 / 测验 / 课堂投票 / 其他操作，按钮统一为全宽或双列行；课堂讨论固定在底部独立卡片（消息可滚动、输入框与发送按钮常驻），消息增减不影响上方分区；
- 随堂测验入口（学生端答题、结果；教师端发起/统计）；
- 课堂投票：教师端「发起投票...」创建单选/多选投票，实时显示已投人数与各选项计数，可「查看结果」或「结束投票」；学生端在投票进行中显示「投票」按钮，提交后/结束后显示计数与「查看结果」；
- 举手：学生「举手/放下手」，教师端显示举手名单与「清除」。
- 实时语音（阶段 2）：教师端「开启/关闭语音」「麦克风开/关」（首次点击麦克风弹窗说明用途）、全体静音/取消、允许/收回某学生发言、静音/取消静音、举手学生「允许发言」按钮与正在发言提示；学生端「申请发言/取消申请」、被允许后「麦克风开/关」「结束发言」、音量条与静音/全员静音提示；统一显示耳机避免回声提示；语音不可用时提示中继需启用 `--audio-port`。

### 2.3 课堂入口弹窗

- 角色选择：「创建课堂（教师）」「加入课堂（学生）」「取消」；
- 教师端：
  - 输入自己的显示名称；
  - 服务器地址端口：默认 `0.0.0.0:8765`（可配置），创建后显示本机可用地址与 6 位房间码；
  - 「中继地址（可选）」填写 `ws://host:port/ws` 或 `wss://host:port/ws` 时改用公网中继模式（留空为局域网模式；中继地址保存在设置 `classroom_relay_url`）；下方显示「预设节点」按钮（来自设置 `classroom_relay_presets` / 环境变量 `LABB_RELAY_PRESETS` / 内置 `assets/relay_presets.json`），点击只填入 URL，仍可手动修改；
  - 「CA 证书文件（可选）」填入自定义 CA PEM 文件用于 `wss://` 自签/内网证书（保存到设置 `tls_ca_file`；留空使用系统信任库 + 内置 Mozilla CA bundle）；
- 学生端：
  - 输入显示名称、教师地址（局域网 `IP:端口`，如 `192.168.1.10:8765`；或中继 `ws://host:port/ws` / `wss://host:port/ws`，下方同样提供预设节点按钮，点击填入后可继续手动编辑）、房间码；
  - 可选填写 CA 证书文件（`tls_ca_file`），校验输入并开始连接；
- 连接状态与失败信息显示在右侧课堂页签（连接中/已连接/重连中/失败原因）；
- 同一时间只存在一个课堂会话；创建/加入前若有旧会话先离开。

## 三、通信层与协议

### 3.1 传输

- **局域网模式**：TCP（`Unix.socket`）局域网直连，UTF-8 JSON Lines；
  - 教师端在应用内监听端口，接受多个学生连接（上限 100），为每个连接启动读取线程；
  - 学生端后台线程连接、读取；断线后指数退避最多重试 5 次，关闭/离开时停止重连；
- **公网中继模式**：WebSocket（`ws://` / `wss://`，RFC 6455），教师和学生都主动出站连接中继服务器；
  - 客户端 `gui/ws_client.ml` 为纯 OCaml 实现（`ws://` 纯 TCP；`wss://` 使用 `gui/tls_transport.ml` 的 ocaml-tls 引擎）：握手（SHA-1 + Base64 校验 `Sec-WebSocket-Accept`）、客户端掩码帧、分片重组、Ping/Pong/Close、超时读取；
  - TLS 信任策略（`gui/tls_support.ml`）：优先系统信任库（`ca-certs`：Windows ROOT / macOS Keychain / Linux CA 文件），不可用时回退内置 Mozilla CA bundle（`assets/ca/cacert.pem`），并叠加自定义 CA（设置 `tls_ca_file` 或环境变量 `LABB_CA_FILE` / `OCAML_EXTRA_CA_CERTS`）；
  - 中继服务器 `tools/classroom-relay.py`（Python 标准库，无第三方依赖）：按房间码隔离并转发课堂 JSON 消息；支持 `--cert/--key` 开启 `wss://`；提供每 IP 连接数/房间数/建房频率、全局房间数、消息大小、空闲超时限制与日志脱敏（部署参数见 [relay-deploy.md](relay-deploy.md)）；`/health` 返回匿名聚合计数 `status/rooms/students/connections`；`--audio-port`/`--audio-host` 开启实时语音 UDP 转发（每连接随机 token + `classroom_id` 校验 + 来源地址绑定，hello 登记、按房间转发、离开清理）；
  - **实时语音传输（阶段 2）**：控制消息走现有 TCP/WSS 课堂协议；音频帧走 UDP（公网经中继 `--audio-port`，默认示例 8767；局域网由教师端同端口 UDP 充当本机中继）。客户端先发空载荷 hello 建立 NAT/中继映射并每 3 秒刷新。音频帧固定头 64 字节：magic `LABA`、version(1)、codec(1=pcmu/2=opus)、flags(bit0=hello、bit3=encrypted)、seq(uint32 大端)、ts_ms(uint32)、16 字节 token、32 字节 speaker（课堂成员 id/教师 `teacher`），载荷为 20ms 音频帧（Opus 变长或 μ-law 160 字节）；编解码由 `audio_hello.codecs` 协商，教师汇总全部成员支持情况选择 Opus（libopus 可用且全员支持）否则 μ-law；若中继未启用 `--audio-port` 或 UDP 路径 12 秒未确认，自动降级为 WebSocket 二进制帧（同一 WSS 连接）转发；中继不混音，最多教师 + 一名被允许学生两路，客户端抖动缓冲（目标 80ms，丢包时 Opus PLC 或静音）本地混音；未授权学生发送被会话层拒绝，中继拒绝未知/伪造 token、跨房间、来源地址不匹配帧，并在转发前清零 token；音频帧采用端到端加密（X25519 密钥交换 + HKDF-SHA256 封装房间密钥 + AES-256-GCM，nonce=speaker 哈希+seq，AAD 绑定帧头；成员离开时轮换房间密钥）；客户端默认开启轻量 AEC（NLMS）/降噪（高通+噪声门）/AGC（设置 `classroom_audio_aec/ns/agc=0` 可关闭）；
  - 网络代理：可通过「设置 → 网络代理...」手动输入 HTTP 代理（`http://host:port` 或 `http://user:pass@host:port`），HTTPS/WSS 经 HTTP CONNECT，明文 HTTP 使用绝对 URI；设置保存为 `proxy_url` 或环境变量 `LABB_PROXY_URL`（不自动读取系统代理）；
  - 教师端为每个中继学生维护虚拟连接（`Relay_student`），对会话其余逻辑透明；学生端把中继连接包装为 `Relay_client`，复用全部课堂消息与重连逻辑；
  - 中继只转发消息，不解析教材内容；教师离开时关闭房间并通知所有学生，学生断线时通知教师移除成员；
- 单条消息上限 1MB，超过或非法 JSON 直接断开对应连接，不影响宿主；
- 通过 `Mutex` 保护会话状态；网络线程只更新状态/追加事件，UI 插件用 Bogue `Timeout` 轮询版本号并刷新页面/页签；
- 心跳：每 5 秒发送 `ping`，30 秒无活动视为断开（WebSocket 层支持 Ping/Pong，课堂协议继续兼容 `ping`/`pong`）。

### 3.2 消息类型（v1）

所有消息带 `"v":1` 与 `"type"`：

| 类型 | 方向 | 内容 |
|---|---|---|
| `hello` | 学生→教师 | `role`, `name`, `room`, `book`（教材指纹/标题） |
| `welcome` | 教师→学生 | 房间状态：`teacher`, `book`, `page`, `total_pages`, `locked`, `participants`, `highlights` |
| `participants` | 教师→学生 | 最新成员列表 |
| `beacon` | 教师→学生 | 当前页：`page`, `total_pages`, `book`, `highlights`（当前页教师高亮）, `locked` |
| `chat` | 双向广播 | `id`, `from`, `role`, `text`, `page`, `ts` |
| `hand` / `hands` | 双向 | 学生举手/放下手、教师广播举手名单 |
| `poll_start` | 教师→学生 | `poll`（`id`、`question`、`options`、`multi`） |
| `poll_vote` | 学生→教师 | `poll_id`、`options`（选项索引数组，单选为单元素） |
| `poll_stats` | 教师→学生 | 实时投票统计：题目/选项/各选项计数/已投人数/总学生数/是否多选 |
| `poll_end` | 教师→学生 | 结束投票 |
| `audio_hello` | 学生→教师 | 语音能力协商：`codecs`、`udp_port`（学生收到第一次 `audio_state` 开启时发送） |
| `audio_state` | 教师→学生 | 语音状态：`enabled`、`teacher_muted`、`all_muted`、`allowed_student_id/name`、`speaking`、`codec`、`udp_port`、`muted_ids` |
| `audio_floor_request` | 学生→教师 | 申请发言（同时加入举手列表） |
| `audio_floor_grant` | 教师→学生/全体 | 允许/收回某学生发言（`student_id`、`allowed`） |
| `audio_floor_release` | 学生→教师 | 主动结束发言 |
| `audio_mute` | 教师→学生/全体 | `target_id`（空字符串为全班）、`muted` 静音/取消静音 |
| `quiz_start` | 教师→学生 | `quiz`（题目、选项、时限、`quiz_id`） |
| `quiz_answer` | 学生→教师 | `quiz_id`, `student_id`, `answers` |
| `quiz_stats` | 教师→学生 | 提交人数、每题正确率/选项分布 |
| `quiz_end` | 教师→学生 | 结束测验 |
| `leave` | 双向 | 离开/结束课堂 |
| `ping` / `pong` | 双向 | 心跳 |
| `error` | 教师→学生 | 错误消息（房间码错误、重名、版本过旧等） |

### 3.3 教材指纹

- 打开书时计算：文件大小 + 文件头尾各 64KB 的 SHA-256（对 PDF/EPUB 都很快）；
- 教师广播 `book: {"hash": "...", "title": "...", "author": "..."}`；
- 学生教材 hash 不一致时提示「老师正在使用《XXX》」，不强制跳页；hash 一致才启用跟随和高亮浮层。

### 3.4 房间码

- 6 位大写字母数字（去除易混淆字符 `0/O/1/I`），由教师端生成；
- 学生 `hello` 中携带房间码，教师端校验；不匹配返回 `error` 并断开。

### 3.5 公网中继协议（WebSocket）

中继连接建立后，客户端首先发送 `relay_join`，之后的课堂消息使用原有 v1 协议内嵌在 `payload` 中转发：

| 方向 | 消息 | 内容 |
|---|---|---|
| 教师/学生→中继 | `relay_join` | `role`（`teacher`/`student`）、`room`、`name` |
| 中继→客户端 | `relay_ok` | 加入成功，`role`、`room`、`client_id` |
| 中继→客户端 | `relay_error` | 加入或路由错误（房间不存在、已存在、已满等） |
| 中继→教师 | `relay_joined` | 学生加入，`from`（中继分配的 client id，如 `s1`） |
| 学生→中继→教师 | 学生课堂消息 → `relay_msg` | `from`、`payload`（原课堂消息 JSON） |
| 教师→中继→学生 | `relay_to` | `to`（学生 client id）、`payload`（原课堂消息 JSON） |
| 教师→中继→全部学生 | `relay_broadcast` | `payload`（可选广播） |
| 教师→中继 | `relay_close` | `to`、`reason`；中继通知学生 `relay_closed` 并断开该学生 |
| 中继→教师 | `relay_left` | 学生断开，`from` |
| 中继→学生 | `relay_closed` | 房间关闭/被移出，`message` |

启动公网中继：

```bash
# 默认监听 0.0.0.0:8766，WebSocket 端点任意路径（常用 /ws），/health 返回 JSON 状态
python tools/classroom-relay.py --port 8766

# 可选 TLS（供未来 wss:// 客户端或反向代理/浏览器客户端使用）
python tools/classroom-relay.py --port 8766 --cert cert.pem --key key.pem
```

教师创建课堂时填写 `ws://中继地址:8766/ws` 或 `wss://中继地址:8766/ws`，把房间码发给学生；学生加入时地址填写同一个 URL。中继服务器只需被教师/学生网络可达，不需要教师端公网 IP 或端口映射。公网部署建议使用 `wss://`；自签/内网证书可在创建/加入弹窗填写「CA 证书文件」或设置环境变量 `LABB_CA_FILE`。

## 四、课堂同步行为

### 4.1 教师端

- 开书/翻页：插件通过 `on_book_open`、`on_page_change` 回调更新会话并广播 `beacon`；
- 进入课堂时立即广播当前页与当前页高亮；
- 当前页高亮变化（检测 `Runtime_state.page_highlights` 变化或定时 0.5s 对比）→ 广播 `beacon`；
- 教师当前页高亮在 `beacon.highlights` 中只携带位置与样式（不传教材正文；旧客户端的 `text` 字段解码时忽略，新客户端也不再输出）：
  ```json
  {"chapter":0,"start":120,"end":180,"color":"#FFE066","style":"highlight"}
  ```
- 「锁定跟随」开关：开启后学生端强制跟随教师页（仍可查看自己的笔记）；
- 教师端显示学生列表、连接状态、讨论消息、测验结果。

### 4.2 学生端

- 教材匹配时，收到 `beacon`：
  - 若「跟随老师」开启（默认开启）或教师锁定跟随：调用跳页逻辑跳到教师页；
  - 若学生自己翻页：暂停跟随，课堂页签显示「老师在第 X 页 / 回到老师页面」；
  - 手动点击「跟随老师」重新开启；
- 教师高亮浮层：
  - 会话保存 `remote_highlights`，写入 `Runtime_state.classroom_highlights_ref`；
  - `annotation_model.current_underlines` 在个人高亮之外追加教师高亮的 `Engine.text_annotation`（固定版式按当前页过滤），颜色/样式沿用原高亮，绘制为半透明浮层；不写入数据库；
  - 收到新 beacon 或翻页后调用 `Fixed_page_render.render_underlines_only ()` 立即重绘；
  - 离开课堂/断开连接时清空浮层并重绘；
- 讨论消息只保存在本次会话内存中（最近 100 条）。

## 五、随堂测验

### 5.1 题库文件格式

教师通过「导入测验 JSON」加载题库（UTF-8 JSON）：

```json
{
  "title": "第一章 随堂测验",
  "time_limit": 120,
  "questions": [
    {"id": "q1", "kind": "single", "prompt": "题干",
     "options": ["A", "B", "C"], "answer": 1},
    {"id": "q2", "kind": "multiple", "prompt": "题干",
     "options": ["A", "B", "C"], "answer": [0, 2]},
    {"id": "q3", "kind": "truefalse", "prompt": "题干", "answer": true},
    {"id": "q4", "kind": "fill", "prompt": "题干", "answer": "答案"},
    {"id": "q5", "kind": "match", "prompt": "连线题", "items": ["左1", "左2"],
     "options": ["右A", "右B", "右C"], "answer": [2, 0]},
    {"id": "q6", "kind": "order", "prompt": "排序题",
     "options": ["项目A", "项目B", "项目C"], "answer": [2, 0, 1]},
    {"id": "q7", "kind": "numeric", "prompt": "数值题", "answer": 3.14, "tolerance": 0.01}
  ]
}
```

- 填空题判分：忽略首尾空白和大小写，答案为字符串（字符串数组时取第一项）；
- 连线题（`match`）：`items` 为左列，`options` 为右列，`answer` 为每个左项对应的右列索引（不重复且不越界）；
- 排序题（`order`）：`options` 为显示项目，`answer` 为正确顺序的项目索引排列（`0..n-1` 的排列）；
- 数值题（`numeric`）：答案为数字，可选 `tolerance` 指定允许误差（默认 0，判分含 `1e-9` 浮点容差）；
- 同一会话同一 `quiz_id` 只记录一次提交；
- 测验结果保存在数据目录 `classroom/<room>/<quiz_id>.json`（提交名单、得分、逐题答案），失败不影响界面。

### 5.2 学生答题

- 收到 `quiz_start` 后在课堂页签显示测验入口并自动弹出答题弹窗；
- 弹窗支持：
  - 单选：选项按钮组（互斥）；
  - 多选：选项按钮组（多选切换）；
  - 判断：Yes / No 两个选项；
  - 填空：`Input_field`；
  - 连线：为每个左项选择右列选项（互斥）；
  - 排序：按正确顺序依次点击项目，再次点击已选项目可取消并重新排；
  - 数值：`Input_field` 输入数字，按题目容差判分；
  - 倒计时显示（超时自动提交当前答案）；
- 提交后本地判分显示得分与每题正误，同时把 `quiz_answer` 发给教师；
- 同一测验已提交后再次打开只读显示结果。

### 5.3 教师统计

- 教师端「导入测验 JSON」加载题库后，点击「开始测验」广播 `quiz_start`；
- 收到学生 `quiz_answer` 后记录并更新统计：
  - 已提交人数/总学生数；
  - 每题正确率、平均分、各选项选择人数；
- 教师可查看统计弹窗（可滚动列表）；「结束测验」广播 `quiz_end`。

### 5.4 课堂投票

- 教师端「发起投票...」弹窗：投票问题、6 个选项输入框（留空忽略，至少 2 项）、「允许多选」开关；
- `teacher_start_poll` 广播 `poll_start` 与初始 `poll_stats`（各选项计数为 0）；同一时间保留一个当前投票，新投票覆盖旧投票；
- 学生端显示当前投票问题与「投票」按钮（单选互斥、多选可多选，至少选一项）；同一学生重复投票由教师端拒绝并返回当前统计；
- 每次有效投票后教师端重新计算统计并广播 `poll_stats`（各选项计数、已投人数/学生总数），成员离开时同步更新总学生数；
- 教师端可随时「结束投票」广播 `poll_end`，学生端与教师端继续显示最终计数和「查看结果」弹窗（选项计数、百分比与文本条形图）；
- 中途加入/重连的学生会收到当前 `poll_start`、`poll_stats`、`poll_end`；
- 投票结果写入课堂记录 Markdown 的 `## Poll` 段落，并在保存测验结果 JSON 的 `poll` 字段中保留。

## 六、代码结构

- `gui/classroom_protocol.ml`：纯协议层
  - 消息类型与 JSON 编解码；房间码生成/校验；教材指纹；测验题库解析/判分；单元测试目标；
- `gui/classroom_session.ml`：会话层
  - 教师 TCP 服务端 / 学生客户端、传输类型 `Lan_tcp`/`Relay_ws`、心跳/重连、房间状态、讨论消息、投票、测验收集与保存；
  - 中继教师端通过单一 WebSocket 连接 + 虚拟学生连接（`Relay_student`）复用教师逻辑；学生端 `Relay_client` 复用学生逻辑；
  - 线程安全状态快照与版本号；不直接操作 Bogue 控件；
- `gui/ws_client.ml`：纯 OCaml RFC 6455 WebSocket 客户端（握手/掩码/分片/Ping-Pong/Close/超时读取/URL 解析，`ws://` 纯 TCP，`wss://` 经 `Tls_transport`）；
- `gui/classroom_audio.ml`：语音纯逻辑（G.711 μ-law、Opus/μ-law 编解码帧头、64 字节 UDP 帧头、hello/帧编解码、token 清零、抖动缓冲 `Lost` 丢包事件、PCM 混音与 8k 重采样）；
- `gui/opus_stub.c` / `gui/opus_codec.ml`：动态加载 libopus（8kHz VOIP 编码/解码/PLC，DTX/FEC），无库回退 μ-law；`gui/classroom_crypto.ml`：X25519 + HKDF-SHA256 + AES-256-GCM + Base64；`gui/classroom_dsp.ml`：AGC/降噪/AEC（NLMS）；
- `gui/sdl_audio_stub.c` / `gui/sdl_audio.ml`：动态加载 SDL2 音频设备（采集/播放队列）；`gui/classroom_voice.ml`：采集/播放线程、AEC 参考窗、Opus/μ-law 编码、抖动缓冲/解码/混音管线、麦克风权限检查；
- `gui/relay_presets.ml`：中继节点预设解析（设置 `classroom_relay_presets` → 环境变量 `LABB_RELAY_PRESETS` → 内置 `assets/relay_presets.json`，校验 ws/wss、去重、最多 12 项）；
- `gui/tls_support.ml`：TLS 依赖探测、Mirage_crypto_rng 初始化、系统信任库 + 内置 `assets/ca/cacert.pem` 兜底 + 自定义 CA（`tls_ca_file`/`LABB_CA_FILE`）；
- `gui/tls_transport.ml`：非阻塞 socket + `Tls.Engine` 状态机 + `select` 超时的 TLS 客户端流；
- `gui/http_client.ml`：纯 OCaml HTTP/1.1 客户端（http/https、GET/POST、重定向、chunked）；
- `tools/classroom-relay.py`：公网中继服务器（纯 Python 标准库；房间路由、`relay_to`/`relay_close`、`/health` 匿名聚合指标、`--pid-file`、可选 TLS `--cert`/`--key`、限流与日志脱敏参数）；配套 `tools/classroom-relay.service`、`tools/Caddyfile.example`、`tools/Dockerfile.classroom-relay`、`tools/docker-compose.example.yml`、`tools/relay-loadtest.py` 压测脚本；
- `gui/classroom_plugin.ml`：内置 `GUI_PLUGIN` `Classroom`
  - 注册右侧课堂页签、插件菜单项（创建/加入/离开/导入测验/开始测验/统计）；
  - 创建/加入弹窗支持局域网地址或 `ws://`/`wss://` 中继地址、自定义 CA 文件，右侧页签显示中继地址；课堂入口弹窗与右侧页签提供「版权与合规」入口（用户协议、隐私政策、版权投诉）；
  - 提供与页面生命周期相关回调（开书/翻页/高亮刷新）；
  - 定时轮询会话版本并刷新右侧页签/浮层；
- `gui/runtime_state.ml`：新增 `layout_mode_ref`、`apply_layout_mode_ref`、`classroom_highlights_ref` 等共享状态；
- `gui/window_view_controller.ml`：实现阅读/课堂布局快照切换（显示左右栏、选中课堂右侧页签、退出恢复）；
- `gui/right_sidebar.ml`：新增 `select_tab`（及 `Runtime_state.select_right_tab_ref`）；
- `gui/annotation_model.ml`：追加课堂远端高亮到 `current_underlines`；
- `gui/menubar.ml` / `gui/window_commands.ml`：移除独立“模式”菜单，课堂入口统一由内置 Classroom 插件菜单/工具栏/右侧页签提供；
- `main/main.ml`：注册 `Classroom` 内置 GUI 插件；
- `gui/classroom_plugin.ml` 需要 i18n 键（48 种语言同步）；复用已有键（`classroom.title`、`font.close`、`font.cancel`、`notes.save` 等）。

## 七、实施阶段

1. **阶段 1：模式切换与课堂骨架（已完成）**
   - `layout_mode` 接入布局与快照恢复；独立模式菜单已移除，插件入口接入课堂；
   - `Classroom` 插件骨架：右侧课堂页签、创建/加入弹窗、会话状态（本地自测）；
   - `Classroom_protocol` 类型/编解码/房间码/指纹/测验判分与单测。
2. **阶段 2：局域网同步 MVP（已完成）**
   - TCP JSON Lines 教师服务端与学生客户端、心跳/重连/退出清理；
   - 教师翻页广播、学生跟随/暂停/回到老师页、教材指纹匹配；
   - 教师高亮浮层同步与重绘；
   - 课堂连接状态显示、成员列表。
3. **阶段 3：课堂互动（已完成）**
   - 讨论消息发送/接收；
   - 测验 JSON 导入、发布、学生答题与倒计时、判分、教师统计、结果保存。
4. **阶段 4（已完成）**
   - 已完成：举手/放下手与教师清除举手（`hand`/`hands` 协议消息）、课堂记录 Markdown 导出（`Export Record` 按钮，保存到 `classroom/<room>/record-<ts>.md`）、课堂投票（单选/多选、实时统计、结果弹窗、协议 `poll_*`）、更多题型（连线 `match`、排序 `order`、数值 `numeric`）、AI 助手示例外部插件 `examples/plugins/ai_assistant/`（OpenAI 兼容接口、设置表单保存到插件私有数据目录、选中文本右键提问与「问 AI...」菜单）、WebSocket / 公网中继适配（纯 OCaml `ws://` 客户端与 `tools/classroom-relay.py` 中继服务器，教师/学生出站连接、房间路由、虚拟学生连接、重连同步）；
   - 可选后续：客户端 `wss://` TLS 接入（中继服务端已支持 `--cert/--key`）。

### 已实现说明（2026-12-27）

- 代码落点：`gui/classroom_protocol.ml`、`gui/classroom_session.ml`、`gui/classroom_plugin.ml`；`Runtime_state` 增加 `layout_mode_ref`/`apply_layout_mode_ref`/`select_right_tab_ref`/`classroom_highlights_ref`/`redraw_highlights_ref`；`window_view_controller` 实现进入课堂自动展开左右栏并选中 `Classroom:classroom`、退出恢复阅读布局快照；`annotation_model.current_underlines` 追加课堂远端高亮；`file_dialog` 增加 JSON 题库选择器；`main.ml` 注册内置 `Classroom` 插件；
- 课堂右侧页签：连接状态、房间码、教师地址（本机多网卡 IP 列表）/教师名、当前教材、学生数量与名单、跟随按钮/回到老师页面、教师锁定跟随按钮、讨论消息（最近 8 条显示，内存保留最近 100 条）与输入框、测验导入/开始/统计/结束、学生答题入口与得分、离开课堂；
- 内置 GUI 插件 `Classroom` 在「插件 → 内置...」中可启停；独立“模式”菜单已移除，课堂入口通过「插件 → 课堂模式」、工具栏与右侧课堂页签提供；
- i18n 新增 25 个课堂键（48 种语言同步）；
- 核心测试 `tests/test_core.ml` 新增 `test_classroom`：房间码、教材指纹、全部协议消息编解码往返、测验题库解析/判分/统计、本机回环教师 + 两名学生（加入、beacon/锁定、讨论、测验提交与统计、结果保存、结束、离开）；
- UI 冒烟已实测：创建/加入课堂弹窗、课堂布局与右侧页签、跟随翻页（多页文本）、教师高亮浮层、课堂讨论发送/接收、学生答题弹窗（单选/判断/填空）、提交结果弹窗。
- 阶段 4 增强：`Classroom_session` 增加举手状态（学生举手/放下、教师清空并广播成员）、课堂记录 Markdown 导出；`Classroom_plugin` 右侧页签增加举手与导出按钮；新增 5 个课堂 i18n 键（48 种语言，共 438 键）；新增 AI 助手示例外部插件（`examples/plugins/ai_assistant/`，支持 OpenAI/DeepSeek/Ollama 兼容接口、设置表单持久化到插件数据目录、通过 Python 标准库调用网络）；核心测试新增举手广播/清除与记录导出断言（总 802 项通过）。
- 阶段 4 投票与题型：`Classroom_protocol` 新增 `poll`/`poll_stat` 类型、`poll_start`/`poll_vote`/`poll_stats`/`poll_end` 消息、投票规范化与计数；新增连线 `Q_match`（`A_match`）、排序 `Q_order`（`A_order`）、数值 `Q_numeric`（`A_numeric`，支持 `tolerance`）及对应 JSON 解析/序列化/判分；`Classroom_session` 实现教师发起/结束投票、学生投票、实时统计、重连同步、成员离开更新统计、记录与结果 JSON 导出；`Classroom_plugin` 新增教师投票创建弹窗（问题 + 6 选项 + 允许多选）、学生投票弹窗、投票结果弹窗，以及连线/排序/数值答题控件；新增 15 个 i18n 键（48 种语言，共 438 键）；核心测试扩展投票协议往返/统计、投票回环与三新题型判分（总 802 项通过）；UI 冒烟验证投票投票弹窗/结果面板与连线/排序/数值答题提交；同步更新 `docs/classroom-plan.md`。
- 阶段 4 WebSocket / 公网中继：新增 `gui/ws_client.ml`（纯 OCaml RFC 6455 客户端：SHA-1/Base64 握手校验、客户端掩码、分片、Ping/Pong/Close、超时读取、URL 解析，`ws://`）；新增 `tools/classroom-relay.py`（纯 Python 标准库 WebSocket 中继：房间创建/加入/人数上限、教师 `relay_to`/`relay_broadcast`/`relay_close`、学生消息包装 `relay_msg`、断线 `relay_left`/`relay_closed`、`/health`、`--pid-file`、可选 TLS `--cert/--key`）；`Classroom_session` 新增 `transport`、`create_teacher_relay`、`join_student_relay`、教师中继线程与虚拟学生连接（`Relay_student`）、学生中继连接/重连（`Relay_client`）、会话关闭清理与重连不误删同 id 新成员；`Classroom_plugin` 创建/加入弹窗支持中继地址、右侧页签显示 `Relay: ws://...`、教师连接就绪后自动发布初始 beacon；新增 5 个 i18n 键（`classroom.relay_url`/`relay_hint`/`address_hint`/`relay`/`relay_invalid`，48 种语言，共 438 键）；核心测试新增 RFC 6455 accept key 向量与 `test_classroom_relay`（启动真实中继进程，回环验证教师创建/两名学生加入、beacon、双向讨论、举手、离开与进程清理，总 802 项通过）；UI 冒烟验证教师通过中继地址创建课堂（`/health` rooms 0→1→0）与学生通过 `ws://` 地址加入并显示 Connected/Relay/成员；同步更新 `docs/classroom-plan.md`。
- 阶段 3 语音质量/安全/降级（2026-12-29）：新增 `gui/opus_stub.c`/`gui/opus_codec.ml`（动态 libopus，8kHz 单声道 VOIP，FEC/DTX/PLC；无库回退 μ-law）、`gui/classroom_crypto.ml`（X25519 + HKDF + AES-256-GCM）、`gui/classroom_dsp.ml`（轻量 AGC/降噪/AEC NLMS）；协议新增 `audio_state.encrypted/pubkey`、`audio_hello.pubkey`、`audio_key`，`audio_state` 支持 codec 协商；`Classroom_session` 实现教师/学生密钥封装解封、音频帧加解密与防降级、成员离开密钥轮换、UDP hello 回显确认与 WSS 二进制降级（`Ws_client` 二进制 send/recv_packet、中继接收二进制帧并校验 token/speaker 后清零 token 转发），LAN/中继转发均清零 token；`Classroom_voice` 集成 AEC→NS→AGC→Opus/μ-law 编码与解码/PLC/混音/远端参考窗，设置 `classroom_audio_aec/ns/agc` 可控；`tools/fetch-opus.sh` 下载 libopus DLL，`build-windows.sh`/MSI/MSIX 打包附带 `libopus-0.dll` 与 `licenses/OPUS_LICENSE.txt`；隐私政策/部署文档更新为端到端加密与 WSS 降级说明；核心测试新增加密/Opus/DSP 单测、编解码协商、WSS 音频投递、Opus 帧透传、伪造 WSS token 拒绝、成员离开密钥轮换等（总 944 项通过）。
- 阶段 2 实时语音 MVP（2026-12-29）：`Classroom_protocol` 新增 `audio_hello`/`audio_state`/`audio_floor_request`/`audio_floor_grant`/`audio_floor_release`/`audio_mute`，`Welcome` 增加 LAN 音频 token/port；新增 `gui/classroom_audio.ml`（G.711 μ-law、64 字节 UDP 帧头、抖动缓冲、混音/重采样）与 `gui/sdl_audio_stub.c`/`gui/sdl_audio.ml`/`gui/classroom_voice.ml`（SDL2 动态加载采集/播放、80ms 抖动缓冲、音量估算、权限撤销自动停止）；`Classroom_session` 增加音频 UDP 传输（LAN 教师端同端口 UDP 中继、学生/中继客户端 hello+音频循环）、教师语音状态机（开启/关闭、教师静音、全体静音、个人静音、允许/收回/释放发言、`send_audio_frame`/`poll_audio_frames`）与成员离开清理；`tools/classroom-relay.py` 新增 `--audio-port`/`--audio-host`、每连接音频 token、来源地址绑定与房间转发；`Classroom_plugin` 右侧课堂页签新增语音区与首次麦克风提示弹窗；新增 27 个 i18n 键（48 种语言，共 475 键）；更新隐私政策/用户协议说明实时语音；systemd/Dockerfile/Compose 示例开启 UDP 8767；核心测试新增音频编解码/帧/抖动缓冲、协议往返、LAN 语音 UDP 回环与真实中继 UDP 语音双向/伪造 token/跨教室隔离测试（总 905 项通过）。
- 阶段 1 运营骨架（2026-12-29）：新增 `gui/relay_presets.ml` 与内置 `assets/relay_presets.json`（4 个 `relay-*.example.com` 占位节点），创建/加入课堂弹窗增加「预设节点」按钮（仍可手动编辑地址），支持设置 `classroom_relay_presets` / 环境变量 `LABB_RELAY_PRESETS` 覆盖；中继 `/health` 返回 `status/rooms/students/connections` 匿名指标；新增 `tools/Dockerfile.classroom-relay`、`tools/docker-compose.example.yml` 与 `tools/relay-loadtest.py` 压测脚本；MSI/MSIX 打包复制 `assets/relay_presets.json`（MSI 新增 `RelayPresetsComponent`）；i18n 新增 5 个键（48 种语言，共 448 键）；核心测试新增预设解析/去重/文件覆盖/内置配置与 `/health` 字段断言（总 836 项通过）；本机回环压测 100/303/505 连接及高频场景均 100% 投递、0 错误（见 [relay-deploy.md](relay-deploy.md) 第 9 节）。
- 阶段 0 版权与合规（2026-12-29）：`Classroom_protocol.highlight` 移除 `hl_text`（`highlight_to_json` 不输出 `text`，`highlight_of_json` 忽略旧字段），`Runtime_state.classroom_highlight` 移除 `chl_text`；新增聊天 500 字符、昵称 100 字符、测验题干 1000/选项 500/最多 200 题 20 项、投票问题 500/选项 300/最多 20 项限制并在协议解码与会话发送入口校验；课堂入口弹窗与右侧页签新增「版权与合规」入口（提示与用户协议/隐私政策/版权投诉链接）；中继新增每 IP 连接数/房间数/建房频率、全局房间数、消息大小、空闲超时限制，日志脱敏（不记录聊天/测验内容与关闭原因）；新增 `docs/terms-of-service*.md/html`、`docs/relay-deploy.md`、`tools/classroom-relay.service`、`tools/Caddyfile.example` 并更新隐私政策；i18n 新增 5 个合规键（48 种语言，共 443 键）；核心测试新增高亮正文不序列化、旧 `text` 忽略、长度限制、中继限流/超限/空闲超时与日志脱敏断言（总 824 项通过）。
- 跨平台 TLS 与 HTTP 栈：新增 `gui/tls_support.ml`（ocaml-tls / x509 / ca-certs 依赖探测、系统信任库 + 内置 `assets/ca/cacert.pem` 兜底 + 自定义 CA 设置/环境变量）与 `gui/tls_transport.ml`（非阻塞 socket + `Tls.Engine` 状态机 + `select` 超时，ClientHello/握手/读写/close_notify，不依赖 Lwt/Async）；`gui/ws_client.ml` 增加 `Plain`/`Secure` transport 支持 `wss://`（默认 443）；`gui/http_client.ml` 重写为纯 OCaml HTTP/1.1 客户端（http/https、GET/POST、请求头、Content-Length/chunked/EOF、重定向、超时、16MB 上限），`gui/translate.ml` 改用 `Http_client.post_raw`，移除 `gui/win_http_stub.c` 与 `winhttp` 链接；课堂创建/加入弹窗新增「CA 证书文件（可选）」并保存 `tls_ca_file`，新增 3 个 i18n 键（48 种语言，共 438 键）；MSI/MSIX 打包复制 `assets/ca`；核心测试新增 `test_tls_deps`、`test_http_client` 与 `test_classroom_relay_tls`（纯 OCaml 生成 CA/服务器证书，真实中继 `wss://` 教师+学生回环、HTTP/HTTPS `/health` 请求，总 802 项通过）；同步更新 `docs/tls-plan.md`、`docs/classroom-plan.md`、`docs/work.md`。

## 八、测试与验证

- 核心测试（`tests/test_core.ml`）：
  - 房间码生成/规范化；教材指纹稳定；
  - 所有消息类型编解码往返；
  - 跟随状态机（开启/暂停/锁定/教师翻页）；
  - 测验题库解析（单选/多选/判断/填空/连线/排序/数值）、判分、容差边界、非法题库拒绝、结果统计；
  - 投票校验、单选/多选计数与统计；
  - 会话文件保存与读取；
  - 本机回环：教师会话 + 两个学生会话（`127.0.0.1` 临时端口）验证加入、room_state、beacon、chat、举手、投票发起/投票/重复投票拒绝/统计广播/结束、quiz 提交与统计、结果保存、记录导出、离开；
  - WebSocket 中继回环（`test_classroom_relay`）：RFC 6455 accept key 向量、URL 校验、启动真实 `classroom-relay.py` 进程，教师中继创建 + 两名学生中继加入、beacon、双向聊天、举手、离开与中继进程清理；
  - 手动代理（`test_proxy`）：代理 URL/认证解析、明文 HTTP 绝对 URI 与 `Proxy-Authorization`、HTTPS 经 CONNECT 隧道；
  - 版权与合规（阶段 0）：高亮正文不序列化/旧 `text` 字段忽略、聊天/测验/投票超长拒绝、中继日志不含聊天内容、每 IP 房间数/建房频率限制、超限消息断开、每 IP 连接数限制与空闲超时；
  - 阶段 1 运营骨架：中继预设解析（URL 校验/label_key/字符串数组/去重/上限/文件覆盖/内置配置）与 `/health` 匿名字段；
  - 阶段 2 实时语音：μ-law 符号/误差/混音/重采样、UDP 帧往返与坏帧拒绝、抖动缓冲顺序/丢包/重复/超时重建、`audio_*` 消息往返、LAN 教师/学生 UDP 讲话与静音/撤回/未授权拒绝、中继 UDP 语音双向投递/伪造 token 拒绝/跨教室隔离/离开清理；
  - 阶段 3 语音加密与降级：Base64/AEAD 篡改拒绝/X25519 封装解封/audio nonce 唯一性、Opus 实际编解码与 PLC、AGC/降噪/AEC 合成信号、Opus 编解码协商、LAN/中继密钥就绪、WSS 音频投递、Opus 帧透传、WSS 伪造 token 拒绝、成员离开密钥轮换后继续通信；
  - TLS 回环与 HTTP 栈：`test_tls_deps`（TLS 引擎/CA 信任策略/无效自定义 CA 拒绝）、`test_http_client`（纯 OCaml HTTP POST/请求头/Content-Length/chunked/重定向/404/URL 解析）、`test_classroom_relay_tls`（纯 OCaml 生成测试 CA 与服务器证书，真实中继 `wss://` 教师+学生回环与 HTTP/HTTPS `/health` 请求，验证自定义 CA 设置）。
- UI 冒烟：
  - 插件菜单「课堂模式」创建/加入课堂、左右栏与右侧页签自动切换/恢复；
  - 教师翻页学生跳页、暂停/恢复跟随；
  - 教师高亮浮层显示在阅读区且不写数据库；
  - 讨论消息与测验答题弹窗/结果弹窗截图验证；
  - 投票面板、学生投票弹窗、投票结果面板与连线/排序/数值答题弹窗及提交结果截图验证；
  - 中继模式：创建课堂弹窗中继地址、教师创建课堂后页签显示 Connected/房间码/Relay 地址（中继 `/health` rooms 1→0）、学生用 `ws://` 地址加入并显示 Connected/Relay/成员。
- 安全/健壮性：
  - 超大消息/非法 JSON 断开单连接；错误房间码拒绝；断线重连提示；关闭窗口清理线程/socket。
- 本地手动测试（开发机快速验证）：
  - 启动本地中继、同机两实例通过 `ws://127.0.0.1:8766/ws` 测试文字课堂与实时语音（含 UDP/WSS 降级、端到端加密状态）、本地 `wss://` 自签证书测试及压测命令，详见 [relay-deploy.md](relay-deploy.md) 第 12 节。
  - 双窗口自动化冒烟：`python tests/classroom_ui_smoke.py`（需 pywin32 + Pillow，自动启动随机端口本地中继与两个实例，覆盖创建/加入、语音申请/允许/收回/关闭、聊天、举手、投票、测验导入/答题/结果落盘、心跳保活、错误房间码与重连）。
