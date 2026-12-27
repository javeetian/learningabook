#!/usr/bin/env python3
"""Scaffold a new Learning A Book external plugin from tools/plugin-template."""

import argparse
import json
import os
import re
import shutil
import sys

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
TEMPLATE_DIRS = {
    "python": os.path.join(ROOT, "tools", "plugin-template"),
    "node": os.path.join(ROOT, "tools", "plugin-template-node"),
}
ID_RE = re.compile(r"^[A-Za-z0-9._-]{1,80}$")
PLACEHOLDER_RE = re.compile(r"\{\{([A-Z_]+)\}\}")


def json_escape(value):
    """Escape a value for use inside a double-quoted JSON/Python string literal."""
    return json.dumps(value, ensure_ascii=False)[1:-1]


def render_template(text, values, escape):
    def repl(match):
        key = match.group(1)
        if key not in values:
            raise KeyError("unknown placeholder: " + key)
        return escape(values[key])

    return PLACEHOLDER_RE.sub(repl, text)


def default_name(plugin_id):
    tail = plugin_id.split(".")[-1]
    tail = re.sub(r"[-_]+", " ", tail).strip()
    return tail.title() if tail else plugin_id


def write_text(path, content):
    os.makedirs(os.path.dirname(path), exist_ok=True)
    with open(path, "w", encoding="utf-8", newline="\n") as fh:
        fh.write(content)


def main(argv=None):
    for stream in (sys.stdout, sys.stderr):
        try:
            stream.reconfigure(encoding="utf-8")
        except Exception:
            pass
    parser = argparse.ArgumentParser(
        description="Create a new external plugin skeleton for Learning A Book."
    )
    parser.add_argument("target", help="directory to create")
    parser.add_argument(
        "--id",
        required=True,
        help="plugin id (letters, digits, . _ -; max 80 chars)",
    )
    parser.add_argument("--name", default=None, help="display name")
    parser.add_argument("--version", default="1.0.0", help="plugin version")
    parser.add_argument(
        "--description",
        default="A Learning A Book external plugin.",
        help="plugin description",
    )
    parser.add_argument("--author", default="", help="author name")
    parser.add_argument(
        "--min-app-version",
        default="1.2.0.0",
        help="minimum app version (default 1.2.0.0)",
    )
    parser.add_argument(
        "--template",
        choices=sorted(TEMPLATE_DIRS.keys()),
        default="python",
        help="plugin template language (default: python)",
    )
    parser.add_argument(
        "--entrypoint",
        default=None,
        help="manifest entrypoint (default: python or node depending on template)",
    )
    parser.add_argument(
        "--use-current-python",
        action="store_true",
        help="use the current Python interpreter path as manifest entrypoint",
    )
    parser.add_argument(
        "--use-current-node",
        action="store_true",
        help="use the resolved node executable path as manifest entrypoint",
    )
    parser.add_argument(
        "--args",
        default=None,
        help="entrypoint arguments separated by '|' (default: ${plugin_dir}/plugin.py or plugin.js)",
    )
    parser.add_argument(
        "--permissions",
        default="reader.selection,ui.menu,ui.toolbar,ui.selection_menu,ui.panel,ui.dialog",
        help="comma-separated permissions; empty or 'none' for no permissions",
    )
    parser.add_argument(
        "--force",
        action="store_true",
        help="allow writing into a non-empty target directory",
    )
    args = parser.parse_args(argv)

    if not ID_RE.match(args.id):
        print(
            "error: invalid plugin id %r (allowed: letters, digits, . _ -, max 80)"
            % args.id,
            file=sys.stderr,
        )
        return 1

    name = args.name or default_name(args.id)
    template = args.template
    template_dir = TEMPLATE_DIRS[template]
    if args.use_current_python and template != "python":
        print("error: --use-current-python requires --template python",
              file=sys.stderr)
        return 1
    if args.use_current_node and template != "node":
        print("error: --use-current-node requires --template node",
              file=sys.stderr)
        return 1
    plugin_filename = "plugin.py" if template == "python" else "plugin.js"
    template_plugin = "plugin.py.tmpl" if template == "python" else "plugin.js.tmpl"
    values = {
        "ID": args.id,
        "NAME": name,
        "DESCRIPTION": args.description,
        "AUTHOR": args.author or "Plugin Author",
        "VERSION": args.version,
    }
    if args.entrypoint is not None:
        entrypoint = args.entrypoint
    elif args.use_current_python:
        entrypoint = sys.executable
    elif args.use_current_node:
        entrypoint = shutil.which("node") or "node"
    else:
        entrypoint = "python" if template == "python" else "node"
    if args.args is None:
        plugin_args = ["${plugin_dir}/" + plugin_filename]
    else:
        plugin_args = [a for a in args.args.split("|") if a != ""]
    perms_raw = args.permissions.strip()
    if perms_raw == "" or perms_raw.lower() == "none":
        permissions = []
    else:
        permissions = [p.strip() for p in perms_raw.split(",") if p.strip()]

    target = os.path.abspath(args.target)
    if os.path.exists(target) and os.listdir(target) and not args.force:
        print(
            "error: target directory is not empty (use --force): %s" % target,
            file=sys.stderr,
        )
        return 1

    manifest = {
        "id": args.id,
        "name": name,
        "version": args.version,
        "description": args.description,
        "author": args.author,
        "api_version": 1,
        "min_app_version": args.min_app_version,
        "runtime": "process",
        "entrypoint": entrypoint,
        "args": plugin_args,
        "permissions": permissions,
    }
    manifest_text = json.dumps(manifest, ensure_ascii=False, indent=2) + "\n"
    write_text(os.path.join(target, "manifest.json"), manifest_text)

    files = [
        (template_plugin, plugin_filename, json_escape),
        ("i18n/en.json.tmpl", os.path.join("i18n", "en.json"), json_escape),
        ("i18n/zh-CN.json.tmpl", os.path.join("i18n", "zh-CN.json"), json_escape),
        ("README.md.tmpl", "README.md", lambda s: s),
    ]
    for src_name, dst_name, escape in files:
        src_path = os.path.join(template_dir, src_name)
        with open(src_path, encoding="utf-8", newline="") as fh:
            template_text = fh.read()
        rendered = render_template(template_text, values, escape)
        write_text(os.path.join(target, dst_name), rendered)

    print("Created plugin %s (%s, %s template) at %s"
          % (args.id, name, template, target))
    print("Files:")
    print("  manifest.json")
    print("  " + plugin_filename)
    print("  i18n/en.json, i18n/zh-CN.json")
    print("  README.md")
    print("Next steps:")
    print("  1. Edit %s" % os.path.join(target, plugin_filename))
    print(
        '  2. Package: python tools/pack-plugin.py "%s"' % target
    )
    print(
        "  3. Install the zip via Plugins -> Built-in... -> Install Local Plugin..."
    )
    return 0


if __name__ == "__main__":
    sys.exit(main())
