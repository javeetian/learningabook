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
  --idle-timeout 120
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

## 5. 防火墙与安全组

- 入站只开放 `22/tcp`（限制来源 IP 更好）、`80/tcp`、`443/tcp`；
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
- 需要监控时采集 `/health`：返回 `{"status": "ok", "rooms": N}`（只含房间计数，不含用户内容）；
- 可监控项目：CPU/内存/带宽、443 错误率、`/health` 可用性、连接/建房限流触发次数（journald 中 `connection limit`、`room creation rate limited` 等元信息）；
- 中继不落盘用户消息，因此不提供消息历史查询；如需排查单次连接问题，只查看连接/房间元信息日志；
- 若需要运营统计，只汇总匿名计数（房间数、连接数、错误率），不要采集教材信息、聊天/测验内容或语音。

## 8. 升级与备份

- 中继不保存状态，升级只需替换 `/opt/learningabook/classroom-relay.py` 后 `sudo systemctl restart classroom-relay`；重启会关闭当前所有课堂，建议在低峰期操作；
- 证书由 Caddy 自动管理，无需手工备份；服务器本身建议定期快照/备份系统配置（`Caddyfile`、systemd unit），不涉及用户消息数据；
- 变更后验证：`systemctl status classroom-relay`、`curl https://<域名>/health`，并在客户端用 `wss://<域名>/ws` 创建/加入测试课堂。

## 9. 合规提醒（正式公开运营前）

- 面向中国大陆公众提供 WebSocket/域名服务可能涉及 ICP 备案、公安备案、实名与安全评估等要求，请以云厂商和当地主管部门要求为准；未完成前可先使用香港/新加坡等节点，并在应用内提示师生遵守当地法律；
- 更新并托管 [用户协议](terms-of-service-zh.md) 与 [隐私政策](privacy-policy-zh.md)（`docs/*.html` 可由 GitHub Pages 托管），保留版权投诉入口；
- 安排版权/隐私负责人处理投诉；收到有效通知后及时停止相关房间或服务并留存必要处理记录；
- 不在中继或应用日志中保存教材正文、聊天/测验全文或语音内容；语音功能上线前另行完成隐私政策更新与开启前提示。
