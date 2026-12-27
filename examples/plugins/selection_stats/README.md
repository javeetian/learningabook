# Selection Stats 示例外部插件

这是一个演示外部插件协议的最小示例（需要本机有 `python` 命令；若 Windows 上 `python` 只是 pyenv/商店别名，请把 `manifest.json` 的 `entrypoint` 改成实际的 `python.exe` 完整路径）：

- 菜单项：插件 → 选中文本统计...
- 工具栏按钮：文本统计
- 快捷键：Ctrl+Shift+F4
- 阅读区右键菜单：统计选中字符
- 声明式弹窗：`show_dialog`

## 安装试用

1. 将整个 `selection_stats` 目录复制到数据目录的 `plugins` 下：
   - Windows 默认：`%LOCALAPPDATA%\LearningABook\plugins\selection_stats\`
   - 或设置了 `EBOOK_READER_DATA` 时：`%EBOOK_READER_DATA%\plugins\selection_stats\`
2. 重启应用。
3. 打开「插件 → 内置...」应能看到 `Selection Stats` 外部插件，可启用/禁用或卸载。
4. 在「插件」菜单或阅读区右键菜单中触发示例插件。

## 打包与本地安装

```bash
python tools/pack-plugin.py examples/plugins/selection_stats --output dist/selection_stats.zip
```

然后在应用「插件 → 内置... → 安装本地插件...」中选择该 zip 即可安装；插件管理弹窗的「外部」分区可启停/卸载。若 entrypoint 是插件目录内的本地可执行文件，打包工具会自动计算 SHA-256 写入包内 manifest，宿主启动/安装时会校验。

插件进程通过 stdin/stdout 每行一个 JSON 对象与宿主通信；`stdout` 不能输出非协议文本，调试信息请写 `stderr`（宿主会把插件的 stderr 记录到插件目录下 `plugin.log`）。
