# 跨平台 TLS 客户端实施计划

目标：为课堂公网中继及其他网络功能提供 `wss://` 客户端支持，Windows / macOS / Linux 共用一套 OCaml 实现，不依赖 WinHTTP/SChannel/SecureTransport 或 OpenSSL 动态库。

## 技术选型

- `tls`（ocaml-tls）2.0.1：TLS 1.2 / 1.3 协议引擎
- `x509` 1.0.6：证书链、有效期、主机名校验
- `ca-certs` 1.0.1：操作系统信任库（Windows `ROOT` 证书存储、macOS Keychain、Linux CA 文件，以及 `OCAML_EXTRA_CA_CERTS` / `SSL_CERT_FILE` 环境变量）
- `mirage-crypto` 2.0.1 系列：加密原语与随机数生成器（含少量 C 原语）
- `domain-name`、`ptime`：域名和证书校验时间

传输层继续沿用"每连接一个同步线程 + 非阻塞/超时 select"的模型：直接用 `Tls.Engine` 状态机包在 socket 上，不引入 Lwt/Async。

## 实施顺序

1. **依赖隔离验证（已完成，Windows 验证）**
   - 在 Windows / OCaml 4.14.2 / MinGW 环境安装并编译 `tls`、`x509`、`ca-certs` 及其依赖（全部通过）
   - `gui/dune` 引入依赖库，新增 `gui/tls_support.ml`（RNG 初始化、系统信任库探测、TLS 客户端配置与 ClientHello 探测）
   - 核心测试新增 `test_tls_deps`
   - macOS / Linux 复用同一套 dune 配置，无平台专用代码；`ca-certs` 原生支持三平台信任库，待各平台 CI 实机验证
2. **Transport 抽象与 `wss://` 接入（已完成）**
   - `gui/ws_client.ml`：`conn.transport` 区分 `Plain`（TCP）与 `Secure`（`Tls_transport.t`）；`parse_url` 支持 `wss://`（默认端口 443）并记录 `pu_secure`；读写、握手、关闭均通过 transport 抽象
   - 新增 `gui/tls_transport.ml`：在非阻塞 socket 上直接驱动 `Tls.Engine` 状态机（ClientHello/握手/`handle_tls`/`send_application_data`/`send_close_notify`），显式 `Unix.select` 超时，不引入 Lwt/Async；证书校验使用 `ca-certs` 系统信任库与 SNI/主机名
   - 现有 `ws://` 路径保持兼容，核心测试新增 ws/wss URL 解析断言
3. **TLS 回环测试（已完成）**
   - 核心测试新增 `test_classroom_relay_tls`：用纯 OCaml（X509 + P-256）生成测试 CA、服务器证书（SAN=DNS:localhost）与私钥，启动带 `--cert/--key` 的真实中继进程
   - 通过 `OCAML_EXTRA_CA_CERTS` 注入测试 CA，教师与学生用 `wss://localhost:.../ws` 连接，回环验证 TLS 握手、beacon、课堂聊天、离开与进程清理
   - 核心测试总数 770，全部通过
4. **CA 信任策略与自定义 CA 设置（已完成）**
   - `Tls_support` 统一 CA 信任策略：优先系统信任库（`ca-certs`：Windows ROOT / macOS Keychain / Linux CA 文件），不可用时回退内置 Mozilla CA bundle（`assets/ca/cacert.pem`），再叠加自定义 CA 文件
   - 自定义 CA 来源：设置项 `tls_ca_file`（课堂创建/加入弹窗「CA 证书文件（可选）」）或环境变量 `LABB_CA_FILE`；`ca-certs` 自带的 `OCAML_EXTRA_CA_CERTS` / `SSL_CERT_FILE` 仍然生效
   - 课堂创建/加入弹窗支持填写 CA 文件并在启动时恢复设置；MSI/MSIX 打包脚本复制 `assets/ca/`，MSI 新增 `CaComponent`
   - 新增 3 个 i18n 键（`classroom.ca_file` / `ca_file_hint` / `ca_file_invalid`，48 种语言，共 438 键），中继示例提示更新为 `wss://`
   - 核心测试扩展到 775 项：验证内置 CA bundle 可找到、自定义 CA 文件校验/生效、无效 CA 文件被拒绝，TLS 回环改用 `tls_ca_file` 等价的自定义 CA 设置
5. **HTTP/TLS 栈统一与文档收尾（已完成）**
   - `gui/http_client.ml` 重写为纯 OCaml HTTP/1.1 客户端（`http://`/`https://`、GET/POST、请求头、Content-Length / chunked / EOF 响应、最多 5 次重定向、超时与 16MB 响应上限），与 `wss://` 共用 `Tls_support` / `Tls_transport`
   - `gui/translate.ml` 从 `caml_http_post` 改用 `Http_client.post_raw`；插件市场、远程图片缓存复用新实现；删除 `gui/win_http_stub.c` 并从 `gui/dune` 移除 `winhttp` 链接依赖
   - 修复 Windows 下非阻塞 connect 失败地址未监听 except fds 导致等待超时的问题（`Ws_client` / `Http_client`）
   - 核心测试扩展到 802 项：新增 HTTP POST/请求头/Content-Length/chunked、重定向、404/非法 scheme、URL 解析、翻译 OpenAI 兼容接口请求、中继 HTTP/HTTPS `/health` 请求；`ws://`、`wss://` 与 TLS 回环全部通过
   - 文档收尾：更新 `docs/classroom-plan.md`、`docs/work.md`、`docs/tls-plan.md`；MSI/MSIX 打包包含 `assets/ca/cacert.pem`
   - 已知限制：不自动读取系统代理、不支持 SOCKS 代理与 OCaml 侧 gzip 解压（请求 `Accept-Encoding: identity`）；手动 HTTP 代理见步骤 6；macOS/Linux 实机需在对应平台 CI 复验

6. **手动 HTTP 代理（补充完成）**
   - 新增 `gui/network_proxy.ml`：解析 `http://host:port` / `http://user:pass@host:port`（百分号解码 + Basic 认证）、全局配置、`LABB_PROXY_URL` 环境变量兜底、HTTP CONNECT 隧道；不自动读取系统代理
   - `Http_client`：明文 HTTP 经代理使用绝对 URI 与 `Proxy-Authorization`；HTTPS 经 CONNECT 隧道后再进行 TLS 握手
   - `Ws_client`：`ws://` / `wss://` 经 CONNECT 隧道
   - 新增「设置 → 网络代理...」弹窗（`gui/proxy_settings_dialog.ml`）与设置 `proxy_url`，启动时加载；新增 5 个 i18n 键（48 种语言，共 438 键）
   - 核心测试新增 `test_proxy` 与 HTTPS-over-proxy 断言（总 802 项通过）；`tests/ui_regression.py` 实测通过（`UI REGRESSION OK`）
