# AI Assistant 示例外部插件

通过 OpenAI 兼容的 Chat Completions 接口（OpenAI、DeepSeek、本地 Ollama 等）回答教材问题或解释选中文字。

## 功能

- 插件菜单：
  - 「AI 设置...」配置 Base URL、API Key、模型（配置保存在插件数据目录 `LABB_PLUGIN_DATA/config.json`）
  - 「问 AI...」弹出问题输入框并发送当前教材书名、选中文本与问题
- 阅读区右键菜单：「问 AI 这段文字」直接解释当前选中文本

## 安装

1. 复制本目录到 `%LOCALAPPDATA%\LearningABook\plugins\ai_assistant\`（或 `EBOOK_READER_DATA%\plugins\ai_assistant\`）。
2. Windows 上如果 `python` 不可用，把 `manifest.json` 的 `entrypoint` 改成实际的 `python.exe` 完整路径。
3. 重启应用，在「插件 → 内置...」中授权并启用（需要 `network` 权限）。
4. 打开「插件 → AI 设置...」填写接口信息后即可使用。

也可以打包为 zip 后通过插件管理安装：

```bash
python tools/pack-plugin.py examples/plugins/ai_assistant
```

## 协议说明

插件演示了外部插件的网络访问（Python 标准库 `urllib`）、设置表单保存到插件私有数据目录、同步调用 AI 后通过声明式弹窗显示结果。`stdout` 仅输出协议 JSON，错误与调试信息写到 `stderr`（`plugin.log`）。
