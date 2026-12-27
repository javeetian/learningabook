#!/usr/bin/env python3
"""示例外部插件：统计当前选中文本的字符数与行数。

协议：宿主与插件通过 stdin/stdout 每行交换一个 JSON 对象；
调试日志写到 stderr，stdout 只用于协议消息。
插件自带 i18n/<lang>.json，宿主在 init / language_change 事件里把
当前语言和合并后的 i18n 词表发送给插件；贡献项同时提供 label_key 等
字段，由宿主按同一词表解析，方便语言切换时即时刷新界面。
"""

import json
import sys

# 协议统一使用 UTF-8；Windows 上 Python 默认可能使用本地代码页
for stream in (sys.stdin, sys.stdout, sys.stderr):
    try:
        stream.reconfigure(encoding="utf-8")
    except Exception:
        pass


def send(obj):
    sys.stdout.write(json.dumps(obj, ensure_ascii=False) + "\n")
    sys.stdout.flush()


class PluginState:
    def __init__(self):
        self.i18n = {}

    def tr(self, key, fallback=""):
        return self.i18n.get(key, fallback or key)

    def register_message(self):
        tr = self.tr
        panel = {
            "id": "stats",
            "title": tr("panel.title"),
            "title_key": "panel.title",
            "items": [
                {
                    "kind": "heading",
                    "text": tr("panel.heading"),
                    "text_key": "panel.heading",
                },
                {
                    "kind": "text",
                    "text": tr("panel.hint"),
                    "text_key": "panel.hint",
                },
                {
                    "kind": "button",
                    "label": tr("panel.button"),
                    "label_key": "panel.button",
                    "action": "stats_toolbar",
                },
            ],
        }
        return {
            "type": "register",
            "name": tr("name", "Selection Stats"),
            "description": tr("description"),
            "menu_items": [
                {
                    "id": "stats_menu",
                    "label": tr("menu.title"),
                    "label_key": "menu.title",
                    "section": "plugins",
                    "order": 50,
                }
            ],
            "toolbar_items": [
                {
                    "id": "stats_toolbar",
                    "label": tr("toolbar.label"),
                    "label_key": "toolbar.label",
                    "order": 120,
                    "active": False,
                }
            ],
            "shortcuts": [
                {
                    "id": "stats_shortcut",
                    "key": "F4",
                    "ctrl": True,
                    "shift": True,
                }
            ],
            "selection_items": [
                {
                    "id": "stats_selection",
                    "label": tr("selection.label"),
                    "label_key": "selection.label",
                    "order": 150,
                }
            ],
            "left_sidebar": panel,
            "right_sidebar_tabs": [panel],
        }

    def stats_message(self, text):
        if not text:
            return self.tr("dialog.empty", "No text is selected.")
        return self.tr("dialog.result").format(
            chars=len(text),
            lines=len([ln for ln in text.splitlines() if ln.strip()]),
            all_lines=len(text.splitlines()),
        )


def main():
    state = PluginState()
    for raw in sys.stdin:
        line = raw.strip()
        if not line:
            continue
        try:
            msg = json.loads(line)
        except Exception as exc:
            print(f"invalid json: {exc}", file=sys.stderr)
            continue
        mtype = msg.get("type")
        if mtype == "init":
            state.i18n = msg.get("i18n", {}) or {}
            send(state.register_message())
        elif mtype == "invoke":
            action = msg.get("id", "")
            ctx = msg.get("context", {}) or {}
            sel = ctx.get("selection", {}) or {}
            text = sel.get("text", "") or ""
            message = state.stats_message(text)
            if action == "stats_menu":
                send({
                    "type": "commands",
                    "commands": [
                        {
                            "cmd": "show_dialog",
                            "id": "selection_stats",
                            "title": state.tr("dialog.title"),
                            "title_key": "dialog.title",
                            "message": message,
                            "buttons": [
                                {
                                    "id": "ok",
                                    "label": state.tr("ok"),
                                    "label_key": "ok",
                                    "primary": True,
                                }
                            ],
                        }
                    ],
                })
            else:
                send({
                    "type": "commands",
                    "commands": [{"cmd": "notify", "message": message}],
                })
        elif mtype == "event":
            name = msg.get("name", "")
            if name == "language_change":
                state.i18n = msg.get("i18n", {}) or {}
                send(state.register_message())
        elif mtype == "shutdown":
            break


if __name__ == "__main__":
    main()
