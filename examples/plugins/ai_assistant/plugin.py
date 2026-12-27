#!/usr/bin/env python3
"""AI assistant example plugin: calls an OpenAI-compatible Chat Completions API.

The API base URL, key and model are stored in the plugin data directory
(LABB_PLUGIN_DATA/config.json), configured via the "AI Settings..." menu item.
"""

import json
import os
import sys
import urllib.error
import urllib.request

for stream in (sys.stdin, sys.stdout, sys.stderr):
    try:
        stream.reconfigure(encoding="utf-8")
    except Exception:
        pass


def send(obj):
    sys.stdout.write(json.dumps(obj, ensure_ascii=False) + "\n")
    sys.stdout.flush()


def plugin_data_dir():
    d = os.environ.get("LABB_PLUGIN_DATA")
    if d:
        return d
    return os.environ.get("LABB_PLUGIN_DIR") or os.path.dirname(os.path.abspath(__file__))


CONFIG_PATH = os.path.join(plugin_data_dir(), "config.json")
DEFAULT_CONFIG = {
    "base_url": "https://api.openai.com/v1",
    "api_key": "",
    "model": "gpt-4o-mini",
}


def load_config():
    cfg = dict(DEFAULT_CONFIG)
    try:
        with open(CONFIG_PATH, "r", encoding="utf-8") as fh:
            data = json.load(fh)
        if isinstance(data, dict):
            for k in DEFAULT_CONFIG:
                v = data.get(k)
                if isinstance(v, str) and v.strip():
                    cfg[k] = v.strip()
    except Exception:
        pass
    return cfg


def save_config(cfg):
    os.makedirs(os.path.dirname(CONFIG_PATH), exist_ok=True)
    with open(CONFIG_PATH, "w", encoding="utf-8", newline="\n") as fh:
        json.dump(cfg, fh, ensure_ascii=False, indent=2)
        fh.write("\n")


def http_post_json(url, api_key, payload, timeout=60):
    data = json.dumps(payload, ensure_ascii=False).encode("utf-8")
    headers = {"Content-Type": "application/json; charset=utf-8"}
    if api_key:
        headers["Authorization"] = "Bearer " + api_key
    req = urllib.request.Request(url, data=data, headers=headers, method="POST")
    try:
        with urllib.request.urlopen(req, timeout=timeout) as resp:
            return resp.status, resp.read().decode("utf-8", errors="replace")
    except urllib.error.HTTPError as exc:
        body = ""
        try:
            body = exc.read().decode("utf-8", errors="replace")
        except Exception:
            pass
        return exc.code, body


def is_local_url(url):
    lower = url.lower()
    return (
        lower.startswith("http://127.0.0.1")
        or lower.startswith("http://localhost")
        or lower.startswith("http://192.168.")
        or lower.startswith("http://10.")
    )


def chat_completion(cfg, system_prompt, user_prompt):
    base = cfg["base_url"].strip().rstrip("/")
    if not (base.startswith("http://") or base.startswith("https://")):
        return None, "Base URL must start with http:// or https://"
    key = cfg["api_key"].strip()
    if not key and not is_local_url(base):
        return None, "API key is not configured"
    endpoint = base
    if not endpoint.endswith("/chat/completions"):
        endpoint += "/chat/completions"
    payload = {
        "model": cfg["model"],
        "messages": [
            {"role": "system", "content": system_prompt},
            {"role": "user", "content": user_prompt},
        ],
    }
    try:
        status, body = http_post_json(endpoint, key, payload)
    except Exception as exc:
        return None, "request failed: %s" % exc
    if status != 200:
        return None, "HTTP %d: %s" % (status, body[:300])
    try:
        data = json.loads(body)
        message = data["choices"][0]["message"]
        content = message.get("content")
        if isinstance(content, list):
            parts = []
            for item in content:
                if isinstance(item, dict) and isinstance(item.get("text"), str):
                    parts.append(item["text"])
                elif isinstance(item, str):
                    parts.append(item)
            content = "".join(parts)
        if not isinstance(content, str) or not content.strip():
            return None, "empty response"
        return content.strip(), None
    except Exception as exc:
        return None, "invalid response: %s" % exc


class Plugin:
    def __init__(self):
        self.i18n = {}
        self.last_context = {}
        self.answer_dialog_seq = 0

    def tr(self, key, fallback=""):
        return self.i18n.get(key, fallback or key)

    def register_message(self):
        tr = self.tr
        return {
            "type": "register",
            "name": tr("name", "AI Assistant"),
            "description": tr("description"),
            "menu_items": [
                {
                    "id": "ai_ask",
                    "label": tr("menu.ask"),
                    "label_key": "menu.ask",
                    "section": "plugins",
                    "order": 80,
                },
                {
                    "id": "ai_settings",
                    "label": tr("menu.settings"),
                    "label_key": "menu.settings",
                    "section": "plugins",
                    "order": 81,
                },
            ],
            "selection_items": [
                {
                    "id": "ai_explain",
                    "label": tr("selection.explain"),
                    "label_key": "selection.explain",
                    "order": 190,
                }
            ],
        }

    def settings_dialog(self):
        tr = self.tr
        cfg = load_config()
        return {
            "cmd": "show_dialog",
            "id": "ai_settings_dialog",
            "title": tr("settings.title"),
            "title_key": "settings.title",
            "message": tr("settings.hint"),
            "message_key": "settings.hint",
            "controls": [
                {
                    "kind": "input",
                    "id": "base_url",
                    "label": tr("settings.base"),
                    "label_key": "settings.base",
                    "placeholder": "https://api.openai.com/v1",
                    "value": cfg["base_url"],
                    "max_chars": 300,
                },
                {
                    "kind": "input",
                    "id": "api_key",
                    "label": tr("settings.key"),
                    "label_key": "settings.key",
                    "placeholder": tr("settings.key_placeholder"),
                    "value": cfg["api_key"],
                    "max_chars": 300,
                },
                {
                    "kind": "input",
                    "id": "model",
                    "label": tr("settings.model"),
                    "label_key": "settings.model",
                    "placeholder": "gpt-4o-mini",
                    "value": cfg["model"],
                    "max_chars": 120,
                },
            ],
            "buttons": [
                {"id": "ok", "label": tr("ok"), "label_key": "ok", "primary": True},
                {"id": "cancel", "label": tr("cancel"), "label_key": "cancel"},
            ],
        }

    def ask_dialog(self):
        tr = self.tr
        return {
            "cmd": "show_dialog",
            "id": "ai_ask_dialog",
            "title": tr("ask.title"),
            "title_key": "ask.title",
            "message": tr("ask.message"),
            "message_key": "ask.message",
            "controls": [
                {
                    "kind": "input",
                    "id": "question",
                    "label": tr("ask.question_label"),
                    "label_key": "ask.question_label",
                    "placeholder": tr("ask.question_placeholder"),
                    "value": "",
                    "max_chars": 500,
                }
            ],
            "buttons": [
                {"id": "ok", "label": tr("ok"), "label_key": "ok", "primary": True},
                {"id": "cancel", "label": tr("cancel"), "label_key": "cancel"},
            ],
        }

    def answer_dialog(self, title, message):
        self.answer_dialog_seq += 1
        return {
            "cmd": "show_dialog",
            "id": "ai_answer_dialog_%d" % self.answer_dialog_seq,
            "title": title,
            "message": message[:6000],
            "buttons": [
                {"id": "ok", "label": self.tr("ok"), "label_key": "ok", "primary": True}
            ],
        }

    def ask_ai(self, question, context):
        tr = self.tr
        cfg = load_config()
        book = (context or {}).get("book") or {}
        selection = (context or {}).get("selection") or {}
        sel_text = (selection.get("text") or "") if isinstance(selection, dict) else ""
        parts = []
        if book.get("title"):
            parts.append(tr("prompt.book").replace("{title}", str(book.get("title"))))
        if sel_text.strip():
            parts.append(tr("prompt.selection").replace("{text}", sel_text.strip()))
        if question.strip():
            parts.append(tr("prompt.question").replace("{question}", question.strip()))
        user_prompt = "\n\n".join(parts)
        system_prompt = tr("prompt.system")
        answer, err = chat_completion(cfg, system_prompt, user_prompt)
        if err is not None:
            return {
                "type": "commands",
                "commands": [
                    self.answer_dialog(tr("error.title"), err)
                ],
            }
        return {
            "type": "commands",
            "commands": [
                self.answer_dialog(tr("answer.title"), answer)
            ],
        }

    def handle_dialog_button(self, msg, values):
        tr = self.tr
        did = msg.get("dialog_id", "")
        bid = msg.get("button_id", "")
        if bid != "ok":
            return
        if did == "ai_settings_dialog":
            cfg = {
                "base_url": str(values.get("base_url", "")).strip()
                or DEFAULT_CONFIG["base_url"],
                "api_key": str(values.get("api_key", "")).strip(),
                "model": str(values.get("model", "")).strip()
                or DEFAULT_CONFIG["model"],
            }
            save_config(cfg)
            send({
                "type": "commands",
                "commands": [{"cmd": "notify",
                              "message": tr("settings.saved")}],
            })
        elif did == "ai_ask_dialog":
            question = str(values.get("question", msg.get("input_value", "")))
            send(self.ask_ai(question, self.last_context))

    def handle_message(self, msg):
        mtype = msg.get("type")
        if mtype == "init":
            self.i18n = msg.get("i18n", {}) or {}
            send(self.register_message())
        elif mtype == "event":
            name = msg.get("name", "")
            if name == "language_change":
                self.i18n = msg.get("i18n", {}) or {}
                send(self.register_message())
            elif name == "dialog_button":
                values = msg.get("values", {}) or {}
                self.handle_dialog_button(msg, values)
        elif mtype == "invoke":
            action = msg.get("id", "")
            context = msg.get("context", {}) or {}
            self.last_context = context
            tr = self.tr
            if action == "ai_settings":
                send({"type": "commands", "commands": [self.settings_dialog()]})
            elif action == "ai_ask":
                send({"type": "commands", "commands": [self.ask_dialog()]})
            elif action == "ai_explain":
                sel = context.get("selection", {}) or {}
                text = (sel.get("text") or "") if isinstance(sel, dict) else ""
                if not text.strip():
                    send({"type": "commands", "commands": [
                        {"cmd": "notify", "message": tr("error.no_selection")}]})
                else:
                    send(self.ask_ai(tr("selection.question"), context))
        elif mtype == "shutdown":
            return False
        return True


def main():
    plugin = Plugin()
    for raw in sys.stdin:
        line = raw.strip()
        if not line:
            continue
        try:
            msg = json.loads(line)
        except Exception as exc:
            print("invalid json: %s" % exc, file=sys.stderr)
            continue
        if not plugin.handle_message(msg):
            break


if __name__ == "__main__":
    main()
