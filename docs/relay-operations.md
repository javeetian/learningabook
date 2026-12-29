# 课堂公网中继运维、监控与应急手册（阶段 4）

本文档面向长期运营课堂公网中继的运维/管理人员，覆盖监控告警、滥用与版权投诉处理、升级回滚、灾难恢复、容量规划与隐私留存。部署步骤见 [relay-deploy.md](relay-deploy.md)，用户协议/隐私政策见 [terms-of-service-zh.md](terms-of-service-zh.md) / [privacy-policy-zh.md](privacy-policy-zh.md)。本手册不构成法律意见，正式对外运营前请由专业人员复核。

## 1. 运营原则

- 中继只在课堂期间于内存转发课堂消息与加密语音帧，不落盘、不保存聊天/测验/音频内容；
- 默认只记录连接/房间/错误等元信息，生产开启 `--quiet` 或用 journald 限制保留时间；
- 多地区节点相互独立，单节点故障只影响该节点上的课堂，不做跨节点房间同步；
- 客户端默认运行最新稳定版，不要求中继与客户端同版本（协议 v1 向后兼容；仅 `wss://` 对外）；
- 对外只公开 `/health` 匿名聚合计数，不公开房间码、用户列表或任何消息内容。

## 2. 监控与告警

### 2.1 健康检查

- `GET https://<节点域名>/health` 返回：`{"status":"ok","rooms":N,"students":M,"connections":K}`（匿名聚合计数）；
- 由外部拨测（Uptime Kuma、云监控、健康检查脚本等）每 30–60 秒请求一次，检查 HTTP 200 与 `"status":"ok"`；
- 同时检查 UDP 音频端口是否可达（从公网客户端或 `nc -u`/临时探测；若仅提供 WSS 音频可跳过）；
- TLS 证书由 Caddy 自动续期，拨测同时验证 HTTPS 证书有效期。

### 2.2 建议采集指标与告警阈值

| 指标 | 来源 | 建议告警 |
|---|---|---|
| HTTPS `/health` 不可用 | 外部拨测 | 连续 2 次失败 / 2 分钟 |
| TLS 证书剩余有效期 | 外部拨测 | < 14 天（Caddy 正常会自动续期，告警表示续期失败） |
| 进程存活/重启次数 | systemd `NRestarts` | 5 分钟内 > 2 次 |
| CPU 使用率 | 云监控/node_exporter | 5 分钟均值 > 80% |
| 内存使用率 | 云监控/node_exporter | > 85%（Python 线程模型连接多时内存增长明显） |
| 根分区磁盘使用率 | 云监控/node_exporter | > 80% |
| 网络入/出带宽 | 云监控 | 接近实例带宽上限 / 持续 > 70% |
| 连接/建房限流触发 | journald 关键词 `connection limit` / `room creation rate limited` / `relay is full` | 持续出现（说明需要调限流或加节点） |
| 协议/错误日志速率 | journald `[relay]` 中 error/protocol error | 突增（可能是扫描、攻击或客户端异常） |
| UDP 音频端口 | 防火墙计数/拨测 | 丢包或不可达（客户端会自动降级 WSS，但需排查防火墙） |

### 2.3 日志

- 中继日志只包含时间（由 journald 加）、房间码、学生编号、IP、错误类型等元信息；**不包含聊天、测验、投票内容、高亮正文、token、音频或关闭原因文本**；
- 生产建议 systemd 使用 `--quiet`，或配置 journald 限制：在 `/etc/systemd/journald.conf` 设置 `SystemMaxUse=200M`、`MaxRetentionSec=14day`（按合规要求调整）；
- 如需排查某次连接，只根据元信息定位，不要求用户提供聊天/音频内容；
- 监控和日志中不要保存完整 IP 历史；如需统计访问量，只保留聚合计数。

## 3. 滥用处理与版权投诉

### 3.1 已有技术限制

- 每 IP 并发连接数 `--max-conn-per-ip`（默认 30）与同时建房数 `--max-rooms-per-ip`（默认 10）；
- 每 IP 建房频率 `--room-create-limit` / `--room-create-window`（默认 20 次/60 秒）；
- 单节点同时课堂总数 `--max-rooms`（默认 1000）、单教室学生上限 `--max-students`（默认 100）；
- 单条 WebSocket 消息/帧上限 `--max-msg-bytes`（默认 1MB），空闲连接 `--idle-timeout`（默认 120 秒）自动断开；
- 仅 `wss://`（生产），音频帧端到端加密，中继不解析/不记录内容；
- 客户端聊天/测验/投票长度受限（见 `classroom-production-plan.md` 2.6 节），服务端仍应通过限流防止滥用。

### 3.2 处理流程

1. **收到举报/版权投诉**：通过应用内“版权与合规”入口或 GitHub Issues 接收；记录必要信息（中继节点、房间码、大致时间、问题描述、联系方式/权属说明）；
2. **核实**：中继不保存消息内容，通常无法直接回查历史消息；可核对日志中的房间创建/连接元信息与时间是否吻合，不要求也不收集无关用户隐私；
3. **处置**：
   - 单个房间滥用/侵权：通知教师关闭房间，或临时封禁相关 IP（云安全组/iptables/nftables 拒绝该 IP 访问 443/TCP 与 UDP 音频端口）；
   - 大规模滥用：临时调低 `--max-conn-per-ip` / `--max-rooms-per-ip` / `--room-create-limit` 并重启中继（注意会断开当前课堂），或在 Caddy 层按 IP/路径限流/封禁；
   - 严重违法内容：保留必要的处理记录，按适用法律配合主管部门；
4. **回复与记录**：在适用法律期限内回复投诉人，记录处理结果（不保存无关内容）；
5. **复盘**：若为协议/客户端漏洞导致，发布修复版本并更新中继限制。

### 3.3 大陆/海外合规提醒

- 面向中国大陆公众提供公开服务可能涉及 ICP 备案、公安备案、实名与安全评估，按云厂商与当地要求办理；未完成前可先使用香港/新加坡节点并在协议中提示；
- 海外节点按适用法律（如 GDPR）提供隐私联系渠道、数据最小化与删除/投诉处理；
- 正式公开运营前请法务复核用户协议、隐私政策、版权投诉流程与日志保留期限。

## 4. 升级、回滚与发布

### 4.1 中继升级（单节点）

1. 低峰期通知/选择时间窗口（重启会断开当前所有课堂）；
2. 备份当前脚本：`cp /opt/learningabook/classroom-relay.py /opt/learningabook/classroom-relay.py.bak-<日期>`；
3. 复制新脚本并做语法检查：`python3 -m py_compile /opt/learningabook/classroom-relay.py`；
4. 重启：`sudo systemctl restart classroom-relay`，检查 `systemctl status` 与 `/health`；
5. 用 `tools/relay-loadtest.py` 做一次小规模（1 教室 10 学生）连通性与语音冒烟；
6. 观察错误日志与 CPU/内存，确认正常后删除旧备份（或保留最近 1 个版本）。

回滚：恢复 `.bak-<日期>` 为 `classroom-relay.py`，`systemctl restart classroom-relay`，检查 `/health`。

### 4.2 多地区节点升级顺序

- 一次升级一个节点，确认该节点 `/health` 与冒烟通过后再升级下一个；
- 客户端创建课堂时选择的节点预设（`assets/relay_presets.json` 或设置/环境变量）与节点域名独立；若需切换域名，先让新节点可用并在新版本预设里更新，旧节点保留过渡期；
- 客户端的音频/协议变更需保持与旧中继兼容：新增字段向后兼容（旧中继忽略未知字段）；若修改中继协议必须保证新旧客户端/中继至少一个版本兼容或提示升级。

### 4.3 客户端/应用发布

- 客户端版本与中继版本解耦；发布前确认 `./tools/run-tests.sh` 全部通过（当前 944 checks），并在 Windows 上手动验证语音（麦克风/扬声器、静音、WSS 降级、断线重连）；
- Microsoft Store 版本号遵循项目约定：**发布新包时才修改 `STORE_VERSION`**，日常改动不自动提升 Store 版本（见 `packaging/store-identity.env`）；
- 打包 MSIX/MSI 会附带 `assets/relay_presets.json`（正式发布前把 `example.com` 替换为真实节点域名）与 `libopus-0.dll`/许可文件；升级前用 `./tools/build-msix.sh` 或 `./tools/build-msi.sh` 验证产物。

## 5. 灾难恢复

- **中继无持久状态**：房间和消息只在内存，节点故障/重启后当前课堂断开，师生重新创建/加入即可；不需要数据库备份；
- **需要备份的仅是配置**：`Caddyfile`、systemd unit、域名/DNS 记录、TLS 配置（Caddy 自动管理证书）、`assets/relay_presets.json` 版本、监控配置；
- **节点不可用**：
  1. 检查云服务器状态、安全组、Caddy 与中继进程日志；
  2. 若短时间无法恢复，可启用备用地区节点（提前部署同一脚本与域名/DNS 切换），并通过发布更新预设/公告让教师改用备用节点；
  3. 恢复后通过 `/health` 与压测脚本确认；
- **误操作/配置错误**：回滚 Caddyfile 与 unit，`systemctl reload caddy` / `restart classroom-relay`；
- 建议在另一台机器/区域保留一份部署脚本与配置快照（不含用户数据），定期演练恢复。

## 6. 容量规划与语音压测

### 6.1 容量估算

- 文本课堂：1–3Mbps 带宽通常足够几十到上百人同时在线；Python 每连接一线程，主要瓶颈是并发连接数/内存与广播 fanout；
- 音频（单路/接收者）：
  - G.711 μ-law 8kHz：约 8KB/s（20ms/160 字节，加上帧头与加密 tag 约 240 字节/帧 ≈ 12KB/s）；
  - Opus 16kbps：约 2KB/s（加帧头/加密约 3KB/s），显著降低带宽；
  - 教师广播给 N 名学生时，中继出带宽 ≈ 单路码率 × N；例如 100 人 μ-law ≈ 1.2MB/s ≈ 10Mbps，Opus ≈ 2.5Mbps；同一教室最多教师 + 1 名学生两路；
- WSS 音频与文本共用 443 TCP 连接；UDP 音频走独立端口，中继无状态转发不混音；
- 小规模/演示可用 1 核 1G；长期公开节点建议 2 核 4G 起；按压测结果升配或增加地区节点。

### 6.2 压测命令

```bash
# 本机/内网中继（关闭每 IP 限流；--audio-port 用于 UDP 音频压测）
python tools/classroom-relay.py --host 127.0.0.1 --port 8766 --quiet \
  --max-conn-per-ip 0 --max-rooms-per-ip 0 --room-create-limit 0 --max-rooms 0 \
  --audio-host 127.0.0.1 --audio-port 8767

# 文本（教师广播 + 学生消息）
python tools/relay-loadtest.py --url ws://127.0.0.1:8766/ws \
  --rooms 3 --students 100 --duration 5 --interval 1.0

# UDP 音频（教师广播给全班；--no-chat 隔离语音）
python tools/relay-loadtest.py --url ws://127.0.0.1:8766/ws \
  --rooms 3 --students 100 --duration 3 --no-chat \
  --audio-mode udp --audio-interval 0.1 --audio-payload 40

# WSS 音频降级（中继可不启用 --audio-port）
python tools/relay-loadtest.py --url ws://127.0.0.1:8766/ws \
  --rooms 3 --students 100 --duration 3 --no-chat \
  --audio-mode wss --audio-interval 0.1 --audio-payload 40
```

### 6.3 本机回环参考基线（2026-12-29，Windows 开发机）

与阶段 1 文本基线同机、中继关闭每 IP 限流、明文 ws、仅用于验证脚本与趋势，不代表云服务器或公网 TLS 容量：

| 场景 | 连接数 | 音频帧/投递 | 投递吞吐 | 延迟 p95 |
|---|---|---|---|---|
| UDP 音频 1 教室 × 99 学生（10 帧/s） | 100 | 2772/2772 (100%) | ~725 deliveries/s | 6ms |
| UDP 音频 3 教室 × 100 学生（10 帧/s） | 303 | 8500/8500 (100%) | ~1936 deliveries/s | 15ms |
| UDP 音频 5 教室 × 100 学生（10 帧/s） | 505 | 14300/14300 (100%) | ~2908 deliveries/s | 36ms |
| WSS 音频 1 教室 × 99 学生（10 帧/s） | 100 | 2673/2673 (100%) | ~746 deliveries/s | 2ms |
| WSS 音频 3 教室 × 100 学生（10 帧/s） | 303 | 8500/8500 (100%) | ~2019 deliveries/s | 7ms |
| WSS 音频 5 教室 × 100 学生（10 帧/s） | 505 | 14100/14100 (100%) | ~3013 deliveries/s | 9ms |
| UDP 音频高频 1 教室 × 100 学生（≈20ms 帧，实际约 36 帧/s） | 101 | 7300/7300 (100%) | ~2672 deliveries/s | 13ms |

以上均 0 错误、0 失败。真实 20ms 帧率（50 帧/s）在 500 人时的 fanout 约为表中 5 倍；购买节点后请用 `wss://` 与真实网络复测，并观察 CPU/内存/带宽，再决定是否升级规格、按地区分片或改用更高效的中继实现（asyncio/Go）与服务端混音。

## 7. 上线前检查清单

- [ ] 已完成阶段 0 合规改造：无教材正文网络传输；用户协议/隐私政策/版权投诉入口可用；
- [ ] 域名与 HTTPS 证书正常，`/health` 外部拨测通过；
- [ ] 中继只监听 `127.0.0.1:8766`（TCP），UDP 音频端口按需开放且不暴露无关端口；
- [ ] 已启用限流参数与日志脱敏/保留策略；中继进程以非 root 运行；
- [ ] `assets/relay_presets.json` 已替换为真实节点域名（或通过设置/环境变量下发）；
- [ ] 监控告警、备份/回滚脚本、应急联系人已就绪；
- [ ] 已完成真实节点文本与语音压测，并记录容量基线；
- [ ] 大陆/海外合规（ICP/公安备案如适用、隐私政策/投诉流程）已确认。
