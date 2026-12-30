# 课堂长期公网运营、版权合规与实时语音计划

**状态**：阶段 0（版权与合规）、阶段 1 运营骨架、阶段 2 实时语音 MVP、阶段 3 核心项（Opus、轻量 AEC/降噪/AGC、WSS 二进制音频降级、端到端音频加密）与 **阶段 4 可代码化部分（运维/监控/滥用与投诉/升级回滚/灾备手册、语音压测工具与基线、语音加密/传输 UI 状态）** 已实施（2026-12-29）；实际云服务器采购部署、大陆备案与 Microsoft Store 正式提交、真实声卡听感验收、可选录音/字幕等需外部/人工完成项待做。本文档记录课堂模式从“局域网 / 单中继演示”升级为“长期多地区公网服务 + 真实课堂语音互动”的目标、风险、技术方案与实施阶段。
**相关代码**：`gui/classroom_protocol.ml`、`gui/classroom_session.ml`、`gui/classroom_plugin.ml`、`gui/ws_client.ml`、`gui/tls_support.ml`、`gui/http_client.ml`、`tools/classroom-relay.py`、`docs/classroom-plan.md`、`docs/tls-plan.md`

## 一、目标与原则

1. **长期公网服务**：支持中国大陆与海外用户同时使用；多个教室并发；教师可按地区选择中继节点，不依赖单个演示服务器。
2. **版权与隐私优先**：中继只转发课堂控制与互动消息，不传输教材文件、封面、整页图片或大段正文；不持久化消息正文。
3. **真实课堂体验**：增加实时语音，支持教师讲课广播、学生申请/被允许发言、静音管理、说话人提示与基础降噪/抗抖动，尽量接近真实课堂。
4. **可合规运营**：明确用户协议、隐私政策、版权投诉渠道和日志保留策略；大陆/海外分别满足备案与数据保护要求。
5. **渐进实施**：先完成零风险/合规改造与多地区中继部署，再做语音 MVP，最后做 Opus/回声抑制/扩容。

## 二、版权与合规改造（优先于公开运营）

### 2.1 立即移除网络消息中的教材正文片段

当前 `Classroom_plugin.current_page_highlights` 会把本地高亮记录的 `h_text` 填入 `Classroom_protocol.highlight.hl_text`，随 `beacon` / `welcome` 发送到中继；虽然通常只是短片段，但理论上可被用来传播大段正文。

实施要求：

- 教师端发送高亮时 `hl_text` 置空或仅传 `chapter/start/end/color/style`；
- 学生端浮层使用本地同指纹教材按偏移渲染，不依赖远端文本；
- 协议保留字段仅为兼容旧客户端，新客户端忽略；
- 导出课堂记录、测验结果 JSON 不写入远端高亮文本；
- 新增测试：序列化后的 `beacon` / `welcome` 不包含教材正文，`hl_text` 为空；
- 保留教材文件指纹 hash、标题/作者元数据（用于匹配与显示，不是正文传播）。

### 2.2 不传输教材内容

继续严格保持：

- 不传 EPUB/PDF/MOBI 等文件；
- 不传封面、整页渲染图、OCR 全文或 PDF 文本层；
- 不提供内置书源、下载链接或 DRM 绕过；
- 学生必须本地持有同一本书（按文件指纹匹配）才能看到教师高亮浮层。

### 2.3 用户内容与版权责任

- 聊天、讨论、测验题目/选项由师生自行输入；中继只做实时转发，不落盘；
- 限制单条消息大小与聊天/测验长度（已有协议 1MB 上限，可进一步限制聊天 500 字符、测验题干/选项长度）；
- 用户协议/课堂入口提示：师生应各自持有合法教材副本；上传/发送的内容由发送方保证有权使用；
- 提供版权投诉/联系我们入口（邮件或页面），收到有效通知后停止相关房间/服务并配合处理；
- 不把测验题库或课堂记录作为公开内容；课堂记录只保存在用户本地数据目录。

### 2.4 日志与隐私

- `classroom-relay.py` 默认只记录连接/房间/错误等元信息，不记录聊天、测验答案或语音内容；生产环境可 `--quiet` 或仅保留聚合指标；
- 中继房间状态只存在内存，进程重启即清空；不写数据库、不保存消息历史；
- 若未来需要运营统计，仅采集匿名计数（房间数、连接数、错误率），不采集教材信息/正文/语音；
- 准备隐私政策（名称、IP、临时消息、语音均为个人信息；TLS 传输加密；中继在转发期间可读取课堂 JSON，若需要更强隐私需端到端加密）；
- 面向海外用户遵守 GDPR 等要求（最小化收集、保留期限、删除/联系渠道）；面向大陆用户遵守《个人信息保护法》及网络安全相关要求；
- 若以后提供课堂录音/回放，必须默认关闭、显式同意、仅本地保存并给出隐私提示。

### 2.5 中国大陆公开服务合规

- 大陆节点 + 域名对外提供公开 Web/WS 服务通常涉及 ICP 备案/公安备案、实名与安全评估；具体以接入云厂商和当地要求为准；
- 未完成备案前，大陆用户使用香港/新加坡节点；
- 海外节点同时注意支付、税务、内容投诉与数据跨境要求；
- 本文件不构成法律意见，正式对外运营前应由专业人员审核用户协议、隐私政策与侵权处理流程。

### 2.6 阶段 0 实施记录（2026-12-29，已完成）

- **协议与代码**：`Classroom_protocol.highlight` 移除 `hl_text` 字段，`highlight_to_json` 不再输出 `text` 字段，`highlight_of_json` 忽略旧客户端的 `text`；`Runtime_state.classroom_highlight` 同步移除 `chl_text`。`Classroom_plugin.current_page_highlights` 只发送 `chapter/start/end/color/style`；学生端浮层按位置渲染，不依赖远端文本。新增测试确认 `beacon` / `welcome` 序列化结果不包含正文或 `text` 字段。
- **用户内容长度限制**：聊天消息 500 字符（按 Unicode 码点，含 UTF-8 多字节字符）；昵称 100 字符；测验标题 200、ID 100、题干 1000、选项/匹配项 500、最多 200 题 / 20 个选项；投票问题 500、选项 300、最多 20 项；协议解码与 `Classroom_session` 发送入口双重校验。
- **用户协议/隐私/投诉入口**：新增 [terms-of-service.md](terms-of-service.md) / [terms-of-service-zh.md](terms-of-service-zh.md) 及其 HTML；更新 [privacy-policy.md](privacy-policy.md) / [privacy-policy-zh.md](privacy-policy-zh.md) 及其 HTML 以准确描述划词翻译、插件市场、AI 助手插件、课堂局域网/中继（内存转发、不存正文、不传教材文件/正文）、将来语音的数据处理；课堂入口弹窗显示合规提示并提供「版权与合规」弹窗（用户协议、隐私政策、版权投诉入口，调用系统浏览器打开）；右侧课堂页签也提供入口。
- **中继加固与部署文档**：`tools/classroom-relay.py` 新增 `--max-conn-per-ip`、`--max-rooms-per-ip`、`--room-create-limit`/`--room-create-window`、`--max-rooms`、`--max-msg-bytes`、`--idle-timeout`；昵称长度/房间码校验；日志脱敏（去控制字符、截断、不记录聊天/测验内容与关闭原因文本）；新增 [relay-deploy.md](relay-deploy.md)、`tools/classroom-relay.service`、`tools/Caddyfile.example`。
- **测试**：核心测试新增高亮正文不序列化、旧 `text` 忽略、聊天/测验/投票超长拒绝、中继日志不含聊天内容、每 IP 房间数/建房频率限制、超限消息断开、每 IP 连接数限制、空闲超时断言（824 checks，0 failures）。
- **仍需人工完成**：用户协议/隐私政策上线前请法务复核并部署到 GitHub Pages（`https://javeetian.github.io/learningabook/terms-of-service*.html`、`privacy-policy*.html`）；决定官方中继节点与联系方式；大陆节点 ICP/公安备案（如提供大陆公开节点）；正式公开运营前按阶段 1–4 推进多地区部署与语音功能。

## 三、多地区、多教室公网中继部署

### 3.1 拓扑与分片

每个课堂只连接教师创建时选择的一个中继地址，房间状态在中继内存中保存；**不同教室天然按中继节点分片**，不需要全球统一房间表或集中负载均衡。

- 建议初期使用一个区域域名：
  - `wss://relay-hk.example.com/ws`：大陆/港澳台/东南亚
  - `wss://relay-sg.example.com/ws`：东南亚/澳洲备选
  - `wss://relay-eu.example.com/ws`：欧洲
  - `wss://relay-us.example.com/ws`：北美
- App 端后续可在创建/加入课堂弹窗中提供“中继节点”下拉预设，仍允许手动输入任意 `wss://` URL；
- 每个节点独立部署，无需节点间同步；节点故障只影响该节点上的课堂（客户端重连也只能回到原节点）。

### 3.2 容量与规格

- 文本消息很小：1–3Mbps 带宽通常足够几十到上百人同时在线；
- 中继当前是 Python 线程模型（每连接一个线程），瓶颈通常在并发连接数/线程内存，不在带宽；
- **小规模演示/几十人**：1 核 1G 可起步；
- **长期公开服务建议**：2 核 4G 起步，按实际压测决定是否升配或加地区节点；
- 大规模公开使用前必须做并发压测（如 100/300/500 连接与高频广播），必要时将中继改写为 asyncio/Go，或每个地区多实例按房间哈希分片；
- 语音功能上线后带宽与 UDP 包转发会显著增加，需单独估算并压测（见第四节）。

### 3.3 节点选型建议（长期）

- **大陆 + 海外兼顾，先买一台**：新加坡/东京/香港 2 核 4G；香港对大陆延迟较低但海外较远，新加坡/东京更居中；
- **用户量增长后**：欧洲（Hetzner 等）+ 美西/美东各一台小机型；大陆用户多且能备案时增加大陆 2 核 4G；
- **长期续费注意**：不要只看首年促销；优先续费同价/多年套餐或价格透明的按月服务（Vultr、DigitalOcean、Hetzner 等）；
- 每台节点至少需要独立 IPv4、可开 TCP 443（及语音阶段 UDP 端口）、systemd、Caddy 反代。

### 3.4 部署与运维清单

- 中继：`classroom-relay.py --host 127.0.0.1 --port 8766`（由 Caddy 反代 443，不直接暴露 8766）
- Caddy 自动 HTTPS + WebSocket 反代：
  ```caddyfile
  relay-hk.example.com {
      reverse_proxy 127.0.0.1:8766
  }
  ```
- systemd 开机自启/异常退出重启；日志轮转；`/health` 健康检查；
- 防火墙只开 22、80、443；语音阶段再开放 UDP 音频端口；
- 中继加固：
  - 每 IP 连接数/建房频率限制；
  - 房间人数上限（当前默认 100）、单条消息 1MB、空闲连接超时；
  - 非法 JSON / 超限消息关闭单连接；
  - 仅 WSS（生产不开放明文 `ws://`）；`--quiet` 或脱敏日志；
  - 监控：连接数、房间数、错误率、CPU/内存/带宽；
- 建议补充：`tools/classroom-relay.service`、`Caddyfile.example`、Dockerfile/docker-compose（可选）和 `docs/relay-deploy.md` 部署文档。

### 3.5 阶段 1 运营骨架实施记录（2026-12-29，代码已完成；实际节点采购/部署待做）

- **App 中继节点预设**：新增 `gui/relay_presets.ml`，从设置 `classroom_relay_presets` → 环境变量 `LABB_RELAY_PRESETS` → 内置 `assets/relay_presets.json` 加载预设（支持 `{presets:[...]}`、字符串数组、`label_key`/`label`/`url`，校验 ws/wss、去重、最多 12 项）；创建/加入课堂弹窗在地址输入框下方显示「预设节点」按钮，点击只填入 URL，输入框仍可手动编辑任意中继地址；新增 5 个 i18n 键（`classroom.relay_presets` 与 4 个区域名，48 种语言，共 448 键）；MSI/MSIX 打包复制 `assets/relay_presets.json`（MSI 新增 `RelayPresetsComponent`）；默认文件使用 `relay-*.example.com` 占位域名，正式发布前需替换为实际节点。
- **健康指标**：中继 `/health` 扩展为匿名聚合计数 `{"status":"ok","rooms":N,"students":M,"connections":K}`（不含房间码/昵称/消息内容），便于监控接入。
- **Docker / Compose**：新增 `tools/Dockerfile.classroom-relay`（python:3.12-slim、非 root、默认加固参数）与 `tools/docker-compose.example.yml`（只绑定宿主机 `127.0.0.1:8766`、read_only、healthcheck），部署文档补充 Docker 章节。
- **压测脚本与基线**：新增 `tools/relay-loadtest.py`（纯 Python 标准库 asyncio，多教室/多学生并发加入、教师广播与学生消息双向投递统计、延迟分位数、`--json` 输出）；开发机 Windows 回环、明文 ws、关闭每 IP 限流下的参考结果：100 连接/990+990 条 100% 投递/p95 5.16ms、303 连接/1500+1500 条 100% 投递/p95 13.97ms、505 连接/2000+2000 条 100% 投递/p95 29.54ms、101 连接高频（间隔 0.1s）/2800+2800 条 100% 投递/~1527 msg/s；均为 0 错误/0 失败。该数字仅用于验证脚本和趋势，不代表云服务器或公网 TLS 容量。
- **仍需人工完成**：购买/部署实际地区节点（建议 2 核 4G 起），替换 `assets/relay_presets.json` 占位域名；在真实节点用 `wss://` 重新压测 100/300/500 连接并记录 CPU/内存/延迟；确定正式支持邮箱/隐私联系方式与大陆备案策略。

## 四、实时语音（像真实课堂一样）

### 4.1 功能目标

像真实课堂一样，至少包含：

1. **教师讲课广播**：教师麦克风默认可以开启，所有学生实时听到；
2. **学生发言**：学生可举手/申请发言，教师允许后学生发言；默认一次只允许一名学生占用发言麦（教师可随时收回/静音）；
3. **静音控制**：教师一键静音全班、静音某个学生、学生自行闭麦；教师端显示谁在说话、谁被静音；
4. **基础语音体验**：
   - 低延迟（正常网络目标 < 300ms 端到端，含网络与缓冲）；
   - 抖动缓冲、丢包隐藏/静音补偿；
   - 音量指示（当前说话人高亮）；
   - 初步 VAD/噪声门，避免静音时持续发流；
   - 后续可加回声消除（AEC）、降噪（NS）、自动增益（AGC）；
5. **课堂状态联动**：语音状态与课堂成员、举手列表、离开/掉线清理同步；断线重连后恢复房间语音状态；
6. **可选后续**：本地录音（需显式同意）、语音转文字/字幕、多路小组发言、更长时间回放。

### 4.2 建议传输方案

优先采用**控制走现有 WSS，语音帧走中继 UDP 端口**，并保留 WSS 降级路径：

- **控制信令**：继续使用现有 WebSocket 课堂协议（`audio_*` 消息），负责开通语音、发言权/静音/楼层控制、重连同步；
- **音频传输**：
  - 中继新增 UDP 音频端口（例如 `--audio-port 8767`，UDP）；
  - 教师/学生客户端向中继 UDP 端口主动发包（客户端先发包，NAT 创建映射，中继从源地址回发，无需 P2P/STUN；不要求教师有公网 IP）；
  - 中继根据房间内最多两路活跃语音（教师 + 被允许的学生）转发给房间内其他成员，客户端本地混合 2 路即可；不在服务端混音（降低 CPU，也便于后续端到端加密）；
  - 若 UDP 被防火墙/网络阻断，后续提供 WSS 音频帧降级（需要 WebSocket 二进制帧支持与中继转发）；
- **音频安全**：控制通道 WSS 已有 TLS；UDP 初版至少绑定房间/会话随机 token 并校验来源，正式公开服务建议用 `mirage-crypto` 对音频帧做每房间密钥的 AEAD 加密（中继只转发密文，不解密），或按实际需要评估 DTLS/WebRTC。

### 4.3 编解码与音频管线

- **阶段一（MVP，不引入新原生库）**：
  - 16kHz 单声道 16-bit PCM 或 8kHz μ-law/G.711（推荐 μ-law，约 8KB/s/路，OCaml 纯实现简单）；
  - 20ms 一帧（μ-law 8kHz 约 160 字节/帧，或 PCM 16kHz 640 字节/帧）；
  - 采集/播放优先使用项目已依赖的 SDL2 audio 子系统；若 Tsdl 绑定不足，使用小型 C stub 封装 SDL2 音频（Windows/macOS/Linux 声卡统一，打包继续复用现有 SDL2）；
- **阶段二（带宽与音质优化）**：
  - 引入 Opus（BSD 许可，16–24kbps，带 VAD/DTX/PLC）作为默认编解码，G.711/PCM 作为回退；
  - 评估回声消除（WebRTC APM 或平台 AEC）、降噪、自动增益；
  - 客户端抖动缓冲（目标 60–120ms）、乱序/重复/超时包处理、静音插入。

### 4.4 协议扩展草案

在现有 `Classroom_protocol` v1 基础上增加消息（控制仍走 `relay_to` / `relay_msg` 转发）：

| 消息 | 方向 | 内容 |
|---|---|---|
| `audio_hello` | 学生/教师→中继/课堂 | 语音能力协商：编解码列表、UDP 端口/能力 |
| `audio_state` | 教师→学生 | `enabled`、`teacher_muted`、`all_muted`、`allowed_student_id`、`speaking`、`codec`、`udp_port` |
| `audio_floor_request` | 学生→教师 | 申请发言（可复用举手） |
| `audio_floor_grant` | 教师→学生/全体 | 允许/收回某个学生发言 |
| `audio_floor_release` | 学生→教师 | 主动结束发言 |
| `audio_mute` | 教师→学生/全体 | 静音/取消静音指定学生或全班 |

UDP 音频帧建议二进制固定头（小端/网络序）：

- magic/version（识别音频包）
- 房间/会话标识（随机 token，避免裸房间码被猜测）
- 发言者流标识（教师或某个学生）
- 序号（16/32bit）与时间戳（用于抖动缓冲/丢包检测）
- codec/flags（VAD、静音、结束标记等）
- payload（μ-law/PCM/Opus 密文）

中继通过 WebSocket 会话得知 token 与 `client_id` 的映射，在收到首个 UDP 包时绑定 `client_id ↔ 源 IP:端口`；只转发给当前房间成员，离开/断线时清理映射。

### 4.5 客户端与界面改动

- 右侧课堂页签增加「语音」区：
  - 教师：「麦克风开/关」、音量条、正在发言者、全体静音、允许/收回某学生发言；
  - 学生：「申请发言 / 结束发言（或按住说话）」、自己的麦克风开关、静音状态提示、正在发言者；
  - 统一显示「建议佩戴耳机，避免回声」提示；
- 新增音频设置（可选）：输入/输出设备、麦克风增益、是否自动静音；设置持久化到 SQLite `settings`；
- 音频线程与 Bogue 主线程解耦：采集/发送线程、接收/抖动缓冲线程、播放回调；状态通过版本号/轮询刷新 UI；
- 新增 i18n 键（约 15–25 个，48 种语言同步），并加入 `tests/ui_regression.py` 或独立语音 smoke；
- 权限/隐私：首次开启麦克风时提示用途；不默认录音；退出课堂/关闭麦克风立即停止采集与发送；静音/断开时中继清除该成员语音路由。

### 4.6 语音测试与验收

- 核心测试：
  - `audio_*` 消息编解码往返；
  - 楼层控制状态机（申请→允许→释放→收回、沉默成员、重复/越权消息）；
  - UDP 中继房间路由（两个客户端回环：教师→学生、学生→教师、离开清理、token 校验失败丢弃）；
  - μ-law/PCM 编解码回环与帧序列/抖动缓冲单元测试；
  - 伪造/重放/跨房间音频包拒绝。
- 手动/冒烟测试：
  - Windows 两台实例经本地中继语音互通；
  - 静音、全体静音、允许发言/收回、断线重连、成员离开清理；
  - 模拟 1%–5% 丢包与 50–200ms 抖动下的听感与延迟；
- 上线前负载测试：单节点多教室并发语音时的 CPU/带宽/UDP 包转发能力，决定是否加地区节点或改为服务端混音/Opus。

### 4.7 阶段 2 语音 MVP 实施记录（2026-12-29，已完成）

- **协议**：`Classroom_protocol` 新增 `audio_hello`、`audio_state`（enabled/teacher_muted/all_muted/allowed_student_id/allowed_student_name/speaking/codec/udp_port/muted_ids）、`audio_floor_request`、`audio_floor_grant`、`audio_floor_release`、`audio_mute` 消息及编解码；`Welcome` 新增 LAN 音频 token/port 字段（relay 模式为 0，不覆盖中继分配的凭据）；`generate_audio_token` 生成 16 位十六进制 token。
- **音频纯逻辑**：新增 `gui/classroom_audio.ml`：G.711 μ-law（PCMU）编解码、64 字节固定 UDP 帧头（magic `LABA`、version、codec、flags、seq、ts_ms、16 字节 token、最多 32 字节 speaker、payload 最多 1024 字节）、hello 帧标志、抖动缓冲（80ms 起始延迟、乱序按序播放、重复/过期/跳号处理、缺包插入静音、超时/静音后流重建）与 8k→设备采样率线性插值重采样/双路混音。
- **会话层 UDP 与状态机**：`Classroom_session` 新增快照 `snap_audio`/`snap_audio_available` 与音频 UDP 线程：教师 LAN 模式下绑定同端口 UDP 作为本机音频中继（按 conn token/学生 id 校验来源、绑定学生 UDP 地址、转发给其他学生并本地入队）；学生 LAN 与 relay 模式使用临时 UDP 套接字向教师/中继发送 hello 与音频帧、校验来源地址；relay `relay_join` 携带 `student_id`，`relay_ok` 返回 `audio_token/audio_port/audio_codec`。实现 `set_audio_enabled`、`set_teacher_muted`、`set_all_audio_muted`、`mute_audio_student`、`grant_audio_floor`、`request_audio_floor`、`release_audio_floor`、`send_audio_frame`、`poll_audio_frames`；学生离开/成员掉线自动清理发言权/静音/排队。
- **中继（`tools/classroom-relay.py`）**：新增 `--audio-port`（默认 0 关闭）与 `--audio-host`；每个已加入连接分配随机音频 token，校验 token、来源地址绑定与说话者 `classroom_id` 后按房间转发给其他成员；hello 仅登记地址不转发；离开/被踢/房间关闭清理 token 与地址；不记录音频内容。部署示例（systemd/Dockerfile/Compose）已开启 UDP 8767 并更新 [relay-deploy.md](relay-deploy.md)。
- **设备封装与界面**：新增 `gui/sdl_audio_stub.c` + `gui/sdl_audio.ml`（动态加载 SDL2 音频，非阻塞 `SDL_DequeueAudio`/`SDL_QueueAudio`，自动选择设备频率/声道并重采样）与 `gui/classroom_voice.ml`（播放线程拉取会话音频→抖动缓冲→混音→输出；采集线程降采样到 8k 单声道→μ-law→`send_audio_frame`，含音量幅度估算与权限撤销自动停止）；`gui/classroom_plugin.ml` 右侧课堂页签新增「语音」区：教师开启/关闭语音、麦克风开/关（首次弹窗说明用途并保存 `classroom_mic_notice_ack`）、全体静音、允许/收回发言、静音/取消静音被允许学生、举手申请列表；学生申请/取消申请、麦克风开/关、结束发言、静音/全员静音提示、音量条与耳机提示；离开/关闭/断线时停止采集与播放。新增 27 个 i18n 键（48 种语言，共 475 键）。
- **隐私/协议更新**：更新 [privacy-policy.md](privacy-policy.md)/[privacy-policy-zh.md](privacy-policy-zh.md) 与 [terms-of-service.md](terms-of-service.md)/[terms-of-service-zh.md](terms-of-service-zh.md)（当前版本已提供实时语音：用户主动开启才采集、默认不录音、UDP 帧当前未加密、中继不存音频）。
- **测试**：核心测试新增 μ-law 回环/混合/重采样、UDP 帧编解码与异常帧拒绝、抖动缓冲顺序/丢包/重复/超时重置、全部 `audio_*` 协议消息往返、LAN 语音 UDP 回环（教师/学生发言、静音、解除、收回、未授权拒绝）、真实中继 UDP 语音测试（relay 分配 token/端口、教师与学生会话经中继双向转发、伪造 token 丢弃、非允许学生拒绝、跨教室隔离、离开清理发言权），总 **905 checks，0 failures**。
- **当前限制（后续阶段）**：仅 μ-law 8kHz（~8KB/s/路，未上 Opus）；无 AEC/降噪/AGC（建议耳机）；UDP 音频帧未加密；仅支持一个学生发言权；无 WSS 音频降级；无音频设备选择/增益设置 UI；中继语音未做压测与多地区优化；实际声卡采集/播放需在有麦克风/扬声器的机器上手动验收。

### 4.8 阶段 3 核心项实施记录（2026-12-29）

- **Opus 编解码**：新增 `gui/opus_stub.c` + `gui/opus_codec.ml`（动态加载 `libopus-0.dll`/`libopus.so.0`，8kHz 单声道 20ms VOIP 16kbps，启用 VBR/FEC/DTX，提供解码与丢包隐藏 PLC）；`tools/fetch-opus.sh` 下载 MSYS2 Opus 包到缓存（`libopus-0.dll`），`build-windows.sh` 构建时复制、MSI/MSIX 打包随包附带 DLL 与 `licenses/OPUS_LICENSE.txt`；无 libopus 时自动回退 μ-law。`Classroom_audio` 帧头新增 codec 字段（1=pcmu、2=opus、flags bit3=encrypted），支持多编解码帧与 `audio_packet`/`Lost` 抖动缓冲；编解码协商通过 `audio_hello` codecs 完成（教师汇总各成员能力，全部支持 Opus 且本地可用时选 Opus，否则 μ-law；能力变化广播 `audio_state`）。
- **轻量 DSP**：新增 `gui/classroom_dsp.ml` 纯 OCaml 实现：AGC（目标 RMS 3000、平滑增益、上限 4x）、降噪（一阶高通 + 自适应噪声底 + 噪声门）、AEC（NLMS 自适应滤波、双讲保护与泄漏衰减）；`Classroom_voice` 播放线程把混音后的 8k 远端信号写入参考窗，采集线程按 AEC→NS→AGC→编码顺序处理；默认开启，设置 `classroom_audio_aec`/`classroom_audio_ns`/`classroom_audio_agc` 设为 `0` 可关闭（轻量实现，仍建议佩戴耳机，后续可替换 WebRTC APM）。
- **端到端音频加密**：新增 `gui/classroom_crypto.ml`（X25519 + HKDF-SHA256 + AES-256-GCM + Base64）；教师开启语音生成随机 256-bit 房间密钥和 X25519 密钥对，通过 `audio_state.pubkey` 广播公钥，并对每名已上报公钥的学生用 X25519 共享密钥 + HKDF 封装房间密钥（`audio_key` 单播，含随机 nonce 与 AAD 绑定房间/学生 ID）；音频帧使用 nonce=SHA-256(speaker) 前 8 字节 + seq，AAD 绑定 codec/flags/seq/ts/speaker；中继只转发密文；关闭语音清空密钥，成员离开时轮换房间密钥并重新封装给剩余学生；关闭/未就绪密钥时拒绝发送，启用加密时拒绝明文音频帧（防降级）。协议新增 `audio_state.encrypted/pubkey`、`audio_hello.pubkey`、`audio_key` 消息；WebSocket 二进制帧与 LAN 转发均清零 token，防止同房间成员获取他人 token 冒充发送。
- **WSS 音频降级**：`Ws_client` 新增二进制帧发送与 `recv_packet`（文本/二进制统一读取，保留 `recv_text` 兼容），会话 relay 读循环处理二进制音频帧；中继 `recv_packet` 支持二进制帧、`handle_audio_ws` 校验连接 token 与 speaker 后清零 token 转发给同房间其他成员；中继即使未启用 `--audio-port` 也会在 `relay_ok` 下发音频 token，客户端通过 UDP hello 回显确认路径（12 秒无确认/回声自动切换 WSS），WSS 音频同样加密；UDP 转发与回显、中继 token 清理同步完善。
- **测试**：新增 Base64/AEAD 篡改/X25519 封装解封/audio nonce、Opus 编解码与 PLC（libopus 可用时实际编解码）、AGC/降噪/AEC 合成信号断言、编解码协商（opus）、LAN/中继加密密钥就绪、WSS 音频端到端投递、Opus 帧 codec 透传、WSS 伪造 token 拒绝、成员离开密钥轮换后继续通信等测试，总 **944 checks，0 failures**；`build-windows.sh` 自动复制 `libopus-0.dll`。
- **剩余**：实际麦克风/扬声器听感验收（AEC/NS/AGC 参数调优）；真实节点多教室语音压测与容量/服务端混音 or asyncio 评估；可选录音/字幕（需单独隐私与同意设计）；移动端/非 Windows 平台音频库打包与实机验证。

## 五、实施阶段（建议顺序）

### 阶段 0：版权与合规先行（P0）
- 已完成（2026-12-29）：移除 `hl_text` 网络传输并补测试；聊天/测验/投票长度限制；用户协议、隐私政策、版权投诉入口；中继日志脱敏、限流/连接限制与部署文档；详见 2.6 节。
- 仍需人工：法务复核、托管/部署协议与隐私页面、官方节点与备案选择；完成前不公开宣传/开放公众使用。

### 阶段 1：多地区中继与运营骨架（P1）
- 代码/文档骨架已完成（2026-12-29）：systemd/Caddy/Docker/Compose 示例、`/health` 匿名指标（rooms/students/connections）、App 节点预设（设置/环境变量/内置 JSON，占位域名）、`tools/relay-loadtest.py` 与本地回环 100/303/505 连接压测基线，详见 3.5 节；
- 剩余人工：购买 1 个长期节点（建议新加坡/香港/东京 2 核 4G）并部署、替换预设中的 `example.com` 为真实域名、在真实节点上 wss 压测记录容量、按地区增加节点。

### 阶段 2：语音 MVP（P1）
- 已完成（2026-12-29）：WebSocket 控制消息 `audio_*` 与 UDP 音频转发（LAN 教师 UDP 中继 + 公网中继 `--audio-port`）；μ-law 8kHz 单声道帧 + 抖动缓冲/混音/重采样；教师广播、学生申请/允许发言、全体/个人静音、说话人提示；SDL2 音频采集/播放封装与右侧课堂页签语音 UI（首次麦克风提示）；核心/回环/中继测试与隐私协议更新；详见 4.7 节。
- 仍需手动验收：两台 Windows 实例经本地/公网中继真实听感、静音/收回/断线重连、丢包/抖动听感。

### 阶段 3：语音质量与规模（P2）
- 已完成（2026-12-29）：Opus 编解码（动态加载 libopus + 无库回退 μ-law + 协商 + DTX/PLC）、轻量 AEC/降噪/AGC（可配置关闭）、端到端音频加密（X25519 + HKDF + AES-256-GCM + 成员离开密钥轮换 + token 防泄露）、WSS 二进制音频降级（UDP 不可用自动切换）、相应核心/回环/中继测试；详见 4.8 节。
- 剩余：真实声卡听感验收与 DSP 参数调优；多地区音频节点/多教室语音压测、服务端混音或 asyncio/Go 评估；可选录音/字幕（默认关闭、显式同意、本地保存）；非 Windows 平台 libopus 获取与打包验证。

### 阶段 4：公开运营与合规收尾（P2）
- 代码/文档部分已完成（2026-12-29）：
  - 新增 [relay-operations.md](relay-operations.md)：监控与告警阈值、日志/隐私保留、滥用处理与版权投诉流程、中继单节点/多地区升级与回滚、客户端发布注意（不自动提升 Store 版本）、灾难恢复、容量估算、语音压测命令与基线、上线检查清单；
  - `tools/relay-loadtest.py` 增加 `--audio-mode udp|wss`、`--audio-interval`、`--audio-payload`、`--no-chat`，支持教师音频广播 fanout 压测与延迟/投递率统计，并记录 100/303/505 连接本机 UDP/WSS 音频基线；
  - 右侧语音区显示端到端加密状态、密钥建立提示与当前音频传输（UDP / WSS 降级），新增 4 个 i18n 键（48 种语言，共 479 键）；
  - 双窗口 UI 实测补全（后续）：修复中继空闲断线导致无法跟随（客户端每 10 秒 WebSocket Ping 保活）、聊天移到底部独立滚动区域并在刷新时保留输入焦点/草稿、断线语音提示区分「未连接」与「中继不支持」、已结束测验重连补发 `Quiz_end` 且教师端显示「测验已结束」；新增 `tests/classroom_ui_smoke.py` 双窗口 UI 冒烟；右侧课堂页签改为卡片分区布局（课堂信息/语音/课堂互动/测验/课堂投票/其他操作，按钮统一全宽或双列）；i18n 共 483 键。
  - 本地测试步骤（启动中继、同机/局域网双实例文字与语音测试、本地 WSS、压测）写入 [relay-deploy.md](relay-deploy.md) 第 12 节；剩余未完成事项清单写入 [work.md](work.md)「课堂公网运营与实时语音未完成事项」。
- 仍需人工/外部完成：购买并部署真实地区节点、替换 `assets/relay_presets.json` 占位域名；在真实节点用 `wss://` 与真实网络复测文本/语音容量；大陆 ICP/公安备案（如需要）；Microsoft Store Partner Center 正式提交与跨平台打包；法务复核与协议页面托管。

## 六、待确认问题

1. 语音是否必须支持“教师不按住、持续讲课”而不仅是按住说话？（建议教师可切换常开/静音，学生按住/被允许后发言）
2. 学生发言是否只允许一人（建议默认一人，教师可收回；后续再支持小组多路）；
3. 是否需要课堂录音/回放？（涉及隐私与版权，建议默认不做，后续显式同意+本地保存）
4. 大陆公开服务是否需要备案主体/大陆节点，或先以香港/新加坡节点试运行？
5. 语音是否可接受 G.711 音质作为 MVP，后续再上 Opus？
6. 公开运营的预算（单节点 vs 多地区节点）与预期并发教室数量，用于决定服务器规格与是否需要重写中继。
