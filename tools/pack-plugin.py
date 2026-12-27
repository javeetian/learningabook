#!/usr/bin/env python3
"""Package an external Learning A Book plugin directory into a .zip file.

Usage:
  python tools/pack-plugin.py <plugin_dir> [--output dist/<id>-<version>.zip]
                             [--write-manifest]

Behavior:
  - validates manifest.json basic fields;
  - if entrypoint resolves to a file inside the plugin directory, computes
    its SHA-256 and writes it to manifest.sha256 in the packaged manifest
    (and optionally updates the source manifest with --write-manifest);
  - skips runtime/generated files (plugin.log, __pycache__, dist, .git, *.pyc);
  - writes a zip that can be installed via the app's "Install local plugin..."
    action (which extracts into %LOCALAPPDATA%/LearningABook/plugins/<id>/).
"""

import argparse
import hashlib
import json
import os
import sys
import zipfile

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import plugin_signing

SKIP_DIRS = {"__pycache__", ".git", "dist", ".idea", ".vscode"}
SKIP_FILES = {"plugin.log", ".DS_Store"}


def sha256_file(path):
    h = hashlib.sha256()
    with open(path, "rb") as f:
        for chunk in iter(lambda: f.read(1024 * 1024), b""):
            h.update(chunk)
    return h.hexdigest()


def valid_id(s):
    if not s or len(s) > 80:
        return False
    return all(c.isalnum() or c in "._-" for c in s)


def main():
    ap = argparse.ArgumentParser(description="Pack an external plugin into .zip")
    ap.add_argument("plugin_dir", help="plugin directory containing manifest.json")
    ap.add_argument("--output", "-o", default=None,
                    help="output zip path (default: dist/<id>-<version>.zip)")
    ap.add_argument("--write-manifest", action="store_true",
                    help="also update manifest.json in plugin_dir with computed sha256/signature")
    ap.add_argument("--key", default=None,
                    help="Ed25519 signing key JSON (from tools/plugin_signing.py keygen); signs the packaged manifest")
    args = ap.parse_args()

    plugin_dir = os.path.abspath(args.plugin_dir)
    manifest_path = os.path.join(plugin_dir, "manifest.json")
    if not os.path.isfile(manifest_path):
        sys.exit(f"ERROR: manifest.json not found in {plugin_dir}")
    try:
        with open(manifest_path, "r", encoding="utf-8") as f:
            manifest = json.load(f)
    except Exception as exc:
        sys.exit(f"ERROR: cannot parse manifest.json: {exc}")
    if not isinstance(manifest, dict):
        sys.exit("ERROR: manifest.json root must be an object")

    pid = str(manifest.get("id", "")).strip()
    if not valid_id(pid):
        sys.exit("ERROR: manifest id missing or invalid (letters, digits, . _ -)")
    version = str(manifest.get("version", "0.0.0")).strip() or "0.0.0"
    entrypoint = str(manifest.get("entrypoint", "")).strip()
    if not entrypoint:
        sys.exit("ERROR: manifest entrypoint is required")
    if manifest.get("api_version") != 1:
        sys.exit("ERROR: manifest api_version must be 1")
    if manifest.get("runtime", "process") != "process":
        sys.exit("ERROR: only runtime=process is supported")

    entry_path = entrypoint if os.path.isabs(entrypoint) else os.path.join(plugin_dir, entrypoint)
    try:
        inside_plugin = (
            os.path.commonpath(
                [os.path.realpath(entry_path), os.path.realpath(plugin_dir)]
            )
            == os.path.realpath(plugin_dir)
        )
    except ValueError:
        inside_plugin = False
    if inside_plugin and os.path.isfile(entry_path):
        digest = sha256_file(entry_path)
        manifest["sha256"] = digest
        print(f"sha256({os.path.basename(entry_path)}) = {digest}")
    else:
        if "sha256" in manifest:
            print("WARNING: entrypoint is not a file inside the plugin directory; removing sha256 from packaged manifest",
                  file=sys.stderr)
            manifest.pop("sha256", None)
        print(f"WARNING: entrypoint '{entrypoint}' is not a file inside the plugin directory; sha256 skipped",
              file=sys.stderr)

    if args.key:
        try:
            manifest = plugin_signing.sign_manifest(manifest, plugin_dir, args.key)
        except Exception as exc:
            sys.exit(f"ERROR: cannot sign plugin package: {exc}")
        pk_hex = manifest["signature"]["public_key"]
        print(
            f"signed package: public_key={pk_hex} "
            f"fingerprint={plugin_signing.key_fingerprint(pk_hex)}"
        )
    elif "signature" in manifest:
        status, detail = plugin_signing.verify_manifest(manifest, plugin_dir)
        if status != "valid":
            print(
                f"WARNING: existing signature is not valid ({detail}); "
                "removing it from the packaged manifest",
                file=sys.stderr,
            )
            manifest.pop("signature", None)

    if args.write_manifest:
        with open(manifest_path, "w", encoding="utf-8") as f:
            json.dump(manifest, f, ensure_ascii=False, indent=2)
            f.write("\n")

    out_path = args.output
    if not out_path:
        out_path = os.path.join(os.getcwd(), "dist", f"{pid}-{version}.zip")
    out_path = os.path.abspath(out_path)
    os.makedirs(os.path.dirname(out_path), exist_ok=True)

    manifest_bytes = (json.dumps(manifest, ensure_ascii=False, indent=2) + "\n").encode("utf-8")
    count = 0
    with zipfile.ZipFile(out_path, "w", zipfile.ZIP_DEFLATED) as zf:
        for root, dirs, files in os.walk(plugin_dir):
            dirs[:] = sorted(d for d in dirs if d not in SKIP_DIRS)
            for name in sorted(files):
                full = os.path.join(root, name)
                rel = os.path.relpath(full, plugin_dir).replace(os.sep, "/")
                if name in SKIP_FILES or name.endswith(".pyc"):
                    continue
                if rel == "manifest.json":
                    zf.writestr("manifest.json", manifest_bytes)
                else:
                    zf.write(full, rel)
                count += 1
    size = os.path.getsize(out_path)
    print(f"packed {count} files -> {out_path} ({size} bytes)")
    print(f"id={pid} version={version}")


if __name__ == "__main__":
    main()
