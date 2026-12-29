# 课堂公网中继部署与加固（阶段 0/1）

本文档说明如何长期、相对安全地部署 Learning A Book 课堂公网中继 `tools/classroom-relay.py`。中继只按房间转发课堂 JSON 消息，不解析教材内容、不保存消息正文；正式对外使用前请同时阅读 [classroom-production-plan.md](classroom-production-plan.md)、[terms-of-service-zh.md](terms-of-service-zh.md) 与 [privacy-policy-zh.md](privacy-policy-zh.md)。

## 1. 推荐拓扑

- 中继只监听 `127.0.0.1:8766`，由 Caddy 在公网 443 终止 TLS 并反向代理 WebSocket；不要直接把 8766 暴露到公网。
- 生产环境只提供 `wss://`，不使用明文 `ws://`。
- 一台服务器可运行多个地区节点；每个节点独立运行，不需要节点间同步。
- 若需要语音（后续阶段），再开放中继 UDP 音频端口，并在防火墙/安全组放行。

```
教师/学生 --wss://relay.example.com/ws--> Caddy(443, 自动 HTTPS) --> 127.0.0.1:8766 classroom-relay.py
```

## 2. 服务器准备

建议 Linux 云服务器（Debian/Ubuntu 22.04+），最低 1 核 1G 用于演示，长期公开服务建议 2 核 4G 起，按压测决定升配。

```bash
sudo apt-get update
sudo apt-get install -y python3 caddy
sudo mkdir -p /opt/learningabook
sudo cp tools/classroom-relay.py /opt/learningabook/
sudo chmod 755 /opt/learningabook/classroom-relay.py
```

> 中继只依赖 Python 3 标准库，不需要额外 pip 包。

## 3. systemd 服务

参考 `tools/classroom-relay.service`：

```ini
[Unit]
Description=Learning A Book classroom WebSocket relay
After=network-online.target
Wants=network-online.target

[Service]
Type=simple
ExecStart=/usr/bin/python3 /opt/learningabook/classroom-relay.py \
  --host 127.0.0.1 --port 8766 --quiet \
  --max-students 100 \
  --max-conn-per-ip 30 \
  --max-rooms-per-ip 10 \
  --room-create-limit 20 \
  --room-create-window 60 \
  --max-rooms 1000 \
  --max-msg-bytes 1048576 \
  --idle-timeout 120 \
  --audio-host 0.0.0.0 --audio-port 8767
Restart=on-failure
RestartSec=3
NoNewPrivileges=true
PrivateTmp=true
ProtectSystem=strict
ProtectHome=true

[Install]
WantedBy=multi-user.target
```

安装并启动：

```bash
sudo cp tools/classroom-relay.service /etc/systemd/system/
sudo systemctl daemon-reload
sudo systemctl enable --now classroom-relay
sudo systemctl status classroom-relay
```

## 4. Caddy 反向代理（自动 HTTPS）

参考 `tools/Caddyfile.example`，将 `relay-hk.example.com` 替换为实际域名（DNS A/AAAA 指向服务器）：

```caddyfile
relay-hk.example.com {
    encode zstd gzip
    reverse_proxy 127.0.0.1:8766
}
```

```bash
sudo cp tools/Caddyfile.example /etc/caddy/Caddyfile
# 编辑域名后：
sudo systemctl reload caddy
curl -fsS https://relay-hk.example.com/health
```

Caddy 会自动为 WebSocket 处理 `Upgrade`/`Connection` 头并申请/续期证书。请勿在 Caddy 中把 `/health` 以外的路径暴露到其他后端；若希望限制 `/health` 仅本机或监控访问，可在 Caddy 中用 `@health path /health` + `respond` 或只返回内部状态。

### 4.1 Docker / Docker Compose（可选）

仓库提供 `tools/Dockerfile.classroom-relay` 与 `tools/docker-compose.example.yml`（镜像只包含 Python 3.12 标准库，无第三方依赖）：

```bash
# 直接构建运行；只映射到宿主机 127.0.0.1，由宿主机 Caddy 终止 TLS
docker build -f tools/Dockerfile.classroom-relay -t learningabook-relay .
docker run -d --name labb-relay -p 127.0.0.1:8766:8766 --restart unless-stopped learningabook-relay

# 或使用 Compose（在仓库根目录）
docker compose -f tools/docker-compose.example.yml up -d --build
```

Compose 示例带 `read_only: true`、`tmpfs: /tmp`、非 root 用户和 `/health` healthcheck；容器内监听 `0.0.0.0:8766` 并开启 UDP `8767`，TCP 宿主端口只绑定 `127.0.0.1`，UDP 8767 按需放行。生产仍建议由宿主机 Caddy 或同网络反向代理对外提供 `wss://`，不要把明文 8766 暴露到公网。若在 Docker 中做本地压测，请把 command 中的每 IP/建房限流参数调大或设为 `0`。

## 5. 防火墙与安全组

- 入站只开放 `22/tcp`（限制来源 IP 更好）、`80/tcp`、`443/tcp`；
- 开启课堂语音时额外开放 `8767/udp`（`--audio-port` 指定的 UDP 端口；语音帧直接走 UDP，不经过 Caddy）；
- 不开放 `8766/tcp`；中继只绑定 `127.0.0.1`；
- 语音阶段再开放对应的 UDP 端口（例如 `8767/udp`），并评估是否需要按来源限速；
- 启用系统自动安全更新，禁用密码登录（SSH 密钥登录），不要使用 root 直接运行中继。

## 6. 中继加固参数

`classroom-relay.py` 提供的限制参数（均可按需调整，`0` 表示不限制）：

| 参数 | 默认 | 说明 |
|---|---|---|
| `--max-students` | 100 | 单个教室最多学生数 |
| `--max-conn-per-ip` | 30 | 单 IP 最大并发 TCP/WS 连接数，超出直接关闭新连接 |
| `--max-rooms-per-ip` | 10 | 单 IP 同时存在的课堂数量上限 |
| `--room-create-limit` | 20 | 单 IP 在时间窗口内最多创建课堂次数 |
| `--room-create-window` | 60 | 建房频率窗口（秒） |
| `--max-rooms` | 1000 | 单节点同时存在的课堂总数 |
| `--max-msg-bytes` | 1048576 | 单帧/单条消息最大字节数（默认 1 MiB） |
| `--idle-timeout` | 120 | 空闲连接超时秒数（客户端心跳约每 5 秒一次） |
| `--audio-port` | 0 | 开启课堂实时语音 UDP 转发端口（如 8767；0 = 关闭，App 显示语音不可用） |
| `--audio-host` | 0.0.0.0 | UDP 音频监听地址（TCP 由 Caddy 反代时仍可让 UDP 直接对外） |
| `--quiet` | 关闭 | 关闭运行日志（仅保留启动输出）；生产建议开启或交由 journald 限制保留时间 |
| `--pid-file` | 空 | 写入进程 pid（测试或自定义进程管理用） |

加固行为说明：

- 每 IP 连接数在 `accept` 阶段检查，超出后立即关闭；不会创建线程；
- 创建课堂会同时检查 `--max-rooms`、`--max-rooms-per-ip` 与 `--room-create-limit`/`--room-create-window`；
- 非法 JSON、非法房间码、超长昵称、超限帧、未掩码客户端帧、空闲超时都会关闭对应连接，不影响其他房间；
- 中继日志只写房间码、学生 id、IP/错误等元信息；**不记录聊天、测验、投票内容、高亮正文或关闭原因文本**；
- 关闭原因和日志文本都会去控制字符/截断，避免日志注入；
- 房间与消息只在内存中保存，进程重启即清空；不写数据库、不保存消息历史。

## 7. 日志、监控与保留

- 中继日志输出到 stderr，由 systemd/journald 收集；生产可使用 `--quiet`，或在 journald 配置 `SystemMaxUse=` / `MaxRetentionSec=` 限制保留时间；
- 需要监控时采集 `/health`：返回匿名聚合计数 `{"status": "ok", "rooms": N, "students": M, "connections": K}`（房间数、学生数、当前连接数；`connections` 包含当前健康检查连接本身，不含任何房间码/昵称/消息内容）；
- 可监控项目：CPU/内存/带宽、443 错误率、`/health` 可用性、连接/建房限流触发次数（journald 中 `connection limit`、`room creation rate limited` 等元信息）；
- 中继不落盘用户消息，因此不提供消息历史查询；如需排查单次连接问题，只查看连接/房间元信息日志；
- 若需要运营统计，只汇总匿名计数（房间数、连接数、错误率），不要采集教材信息、聊天/测验内容或语音。

## 8. App 端中继节点预设

创建/加入课堂弹窗在“中继地址”输入框下方显示节点预设按钮；点击只把 URL 填入输入框，仍可手动编辑或填写任意 `wss://` 地址。预设来源优先级：

1. SQLite 设置 `classroom_relay_presets`（JSON 字符串或文件路径）；
2. 环境变量 `LABB_RELAY_PRESETS`（JSON 字符串或文件路径）；
3. 应用内置 `assets/relay_presets.json`（MSI/MSIX 已打包到 `assets/relay_presets.json`）。

配置格式：

```json
{
  "presets": [
    {"label_key": "classroom.relay_region_hk", "url": "wss://relay-hk.example.com/ws"},
    {"label_key": "classroom.relay_region_sg", "url": "wss://relay-sg.example.com/ws"},
    {"label": "学校自建节点", "url": "wss://relay.school.example/ws"}
  ]
}
```

也支持纯字符串数组 `["wss://...", ...]`。`label_key` 使用 48 种语言内置键（如 `classroom.relay_region_hk/sg/eu/us`），`label` 为自定义显示文本；无效 URL、重复 URL 会被忽略，最多显示 12 项。**发布前请把 `assets/relay_presets.json` 中的 `*.example.com` 替换为实际部署的节点域名**，或为学生分发包含真实地址的配置/设置。

## 9. 基础压测与容量参考

压测脚本 `tools/relay-loadtest.py`（纯 Python 标准库，asyncio）会模拟多个教室：每间教室 1 名教师定时广播 + 每名学生定时向教师发送消息，统计加入耗时、投递率与延迟：

```bash
# 本机/内网压测：启动中继时放宽每 IP 限制（公网节点不要关闭限流）
python tools/classroom-relay.py --host 127.0.0.1 --port 8766 --quiet \
  --max-conn-per-ip 0 --max-rooms-per-ip 0 --room-create-limit 0 --max-rooms 0
python tools/relay-loadtest.py --url ws://127.0.0.1:8766/ws \
  --rooms 3 --students 100 --duration 5 --interval 1.0

# 公网 TLS 节点（需放宽限流或提前申请足够配额；默认每 IP 连接/建房限制会阻挡压测）：
python tools/relay-loadtest.py --url wss://relay-hk.example.com/ws \
  --rooms 1 --students 100 --duration 5 --interval 0.5

# 机器可读汇总（便于记录容量基线）：
python tools/relay-loadtest.py --json ... > loadtest.json
```

注意：每间教室学生数不能超过中继 `--max-students`（默认 100）；`ws://` 仅用于本机/内网压测，公网请使用 `wss://`。`--interval` 是每个发送者两次消息之间的间隔，压测脚本的发送压力随 `rooms × students / interval` 增长。

**2026-12-29 开发机（Windows 本机回环、明文 ws、中继关闭每 IP 限流）参考结果**（仅用于验证脚本与相对趋势，不代表云服务器或公网 TLS 容量，购买节点后请用 `wss://` 复测）：

| 场景 | 连接数 | 持续/间隔 | 加入耗时 | 教师广播投递 | 学生消息投递 | 投递吞吐 | 延迟 p95（广播 / 学生→教师） |
|---|---|---|---|---|---|---|---|
| 1 教室 × 99 学生 | 100 | 5s / 0.5s | 0.058s | 990/990 (100%) | 990/990 (100%) | ~347 msg/s | 5.16ms / 7.55ms |
| 3 教室 × 100 学生 | 303 | 5s / 1.0s | 0.585s | 1500/1500 (100%) | 1500/1500 (100%) | ~477 msg/s | 13.97ms / 6.66ms |
| 5 教室 × 100 学生 | 505 | 4s / 1.0s | 0.629s | 2000/2000 (100%) | 2000/2000 (100%) | ~742 msg/s | 29.54ms / 12.66ms |
| 1 教室 × 100 学生（高频） | 101 | 3s / 0.1s | 0.049s | 2800/2800 (100%) | 2800/2800 (100%) | ~1527 msg/s | 14.41ms / 14.85ms |

以上场景均 0 错误、0 失败。长期公开节点建议 2 核 4G 起，在目标地区 VPS 上用 `wss://` 重新压测 100/300/500 连接并记录 CPU、内存与延迟；若实际使用中线程数或 CPU 成为瓶颈，再考虑 asyncio/Go 重写或按地区增加节点分片。**语音音频压测基线、监控告警、滥用/投诉处理、升级回滚与灾难恢复见 [relay-operations.md](relay-operations.md)**。

### 9.1 实时语音（UDP / WSS 降级与端到端加密）说明

- 语音控制（开启语音、发言权、静音、说话人、密钥分发）走现有 WSS/课堂 JSON 协议；音频帧优先走 `--audio-port` 的 UDP 端口（默认示例 8767），若中继未启用 UDP 或 UDP 长时间不可确认，自动降级为 WebSocket 二进制帧经同一 WSS 连接转发。
- 编解码：客户端在 libopus 可用时协商使用 Opus（8kHz 单声道 20ms，约 16kbps，启用 VAD/DTX/FEC 与丢包隐藏）；任一端不支持时回退 G.711 μ-law（约 8KB/s/路）。编解码由帧头 codec 字段标识，中继不转码。
- 端到端音频加密：教师生成随机 256-bit 房间密钥与 X25519 临时密钥对，通过 `audio_state` 广播教师公钥，并用每名学生的 X25519 公钥封装房间密钥（`audio_key` 单播）；音频帧使用 AES-256-GCM（nonce = SHA-256(speaker) 前 8 字节 + seq，AAD 绑定 codec/flags/seq/ts/speaker），中继只转发密文、无法解密。成员离开时教师轮换房间密钥并重新封装给剩余学生；关闭语音或重连重新生成密钥。客户端还执行轻量 AEC（NLMS）/降噪（高通+噪声门）/AGC（默认开启，可用设置 `classroom_audio_aec`、`classroom_audio_ns`、`classroom_audio_agc` 设为 `0` 关闭）。
- 中继仅按房间转发，不混音、不落盘、不记录音频内容；每个连接在 `relay_ok` 中获得随机 token（同时用于 UDP 与 WSS 音频），中继校验 token 与说话者 ID，并在转发前清零 token 字段（避免同房间成员获知他人 token）；跨房间/伪造 token 音频包丢弃。
- 客户端开启语音后先发送空载荷 hello 包建立 UDP 映射并确认 UDP 路径，之后每 3 秒刷新 NAT/中继映射；中继/UDP 教师端回显 hello 作为路径确认；离开/断线时中继清理 token 与地址。
- LAN 局域网模式由教师端同端口 UDP 充当本机音频中继，同样加密并清零转发的 token；无需公网中继。
- 语音上线后需在防火墙/安全组放行 UDP 音频端口（如 8767/udp）；若只开放 TCP 443，App 会自动走 WSS 二进制音频降级，无需中继额外配置。

## 10. 升级与备份

- 中继不保存状态，升级只需替换 `/opt/learningabook/classroom-relay.py` 后 `sudo systemctl restart classroom-relay`；重启会关闭当前所有课堂，建议在低峰期操作；
- 证书由 Caddy 自动管理，无需手工备份；服务器本身建议定期快照/备份系统配置（`Caddyfile`、systemd unit），不涉及用户消息数据；
- 变更后验证：`systemctl status classroom-relay`、`curl https://<域名>/health`，并在客户端用 `wss://<域名>/ws` 创建/加入测试课堂。

## 11. 合规提醒（正式公开运营前）

- 面向中国大陆公众提供 WebSocket/域名服务可能涉及 ICP 备案、公安备案、实名与安全评估等要求，请以云厂商和当地主管部门要求为准；未完成前可先使用香港/新加坡等节点，并在应用内提示师生遵守当地法律；
- 更新并托管 [用户协议](terms-of-service-zh.md) 与 [隐私政策](privacy-policy-zh.md)（`docs/*.html` 可由 GitHub Pages 托管），保留版权投诉入口；
- 安排版权/隐私负责人处理投诉；收到有效通知后及时停止相关房间或服务并留存必要处理记录；
- 不在中继或应用日志中保存教材正文、聊天/测验全文或语音内容；语音功能上线前另行完成隐私政策更新与开启前提示。
