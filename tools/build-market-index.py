#!/usr/bin/env python3
"""Build or update a plugin market index.json from plugin .zip packages.

Usage:
  python tools/build-market-index.py <zip-or-dir> [...] -o dist/index.json
      [--base-url URL] [--require-signature]

Each input may be a plugin zip file or a directory containing zip files.
Metadata comes from manifest.json inside each zip plus an optional market.json
inside the zip (category/tags/rating/downloads/homepage/changelog). Metadata
for previously indexed plugin ids is preserved when no market.json is present.
"""

import argparse
import hashlib
import json
import os
import sys
import zipfile

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import plugin_signing


def sha256_file(path):
    h = hashlib.sha256()
    with open(path, "rb") as fh:
        for chunk in iter(lambda: fh.read(1024 * 1024), b""):
            h.update(chunk)
    return h.hexdigest()


def collect_zips(inputs):
    result = []
    for item in inputs:
        if os.path.isdir(item):
            for name in sorted(os.listdir(item)):
                if name.lower().endswith(".zip"):
                    result.append(os.path.join(item, name))
        elif os.path.isfile(item):
            result.append(item)
        else:
            raise FileNotFoundError(item)
    return result


def read_zip_json(zf, name):
    if name not in zf.namelist():
        return None
    try:
        value = json.loads(zf.read(name).decode("utf-8"))
        return value if isinstance(value, dict) else None
    except Exception:
        return None


def normalize_tags(value):
    if isinstance(value, list):
        return [str(x).strip() for x in value if str(x).strip()]
    if isinstance(value, str):
        return [x.strip() for x in value.split(",") if x.strip()]
    return []


def normalize_rating(value):
    try:
        r = float(value)
    except Exception:
        return 0.0
    return max(0.0, min(5.0, r))


def normalize_downloads(value):
    try:
        return max(0, int(value))
    except Exception:
        return 0


def entry_metadata(market_json, existing):
    src = market_json if isinstance(market_json, dict) else {}
    old = existing if isinstance(existing, dict) else {}

    def pick(key, default):
        if key in src:
            return src[key]
        if key in old:
            return old[key]
        return default

    return {
        "category": str(pick("category", "other")).strip() or "other",
        "tags": normalize_tags(pick("tags", [])),
        "rating": normalize_rating(pick("rating", 0.0)),
        "downloads": normalize_downloads(pick("downloads", 0)),
        "homepage": str(pick("homepage", "")).strip(),
        "changelog": str(pick("changelog", "")).strip(),
    }


def main(argv=None):
    for stream in (sys.stdout, sys.stderr):
        try:
            stream.reconfigure(encoding="utf-8")
        except Exception:
            pass
    ap = argparse.ArgumentParser(
        description="Build a plugin market index.json from plugin zip packages."
    )
    ap.add_argument("inputs", nargs="+", help="plugin zip files or directories of zips")
    ap.add_argument("-o", "--output", default="dist/index.json",
                    help="output index.json (default: dist/index.json)")
    ap.add_argument("--base-url", default="",
                    help="prefix for download_url (default: relative file names)")
    ap.add_argument("--require-signature", action="store_true",
                    help="fail if any plugin package has no valid Ed25519 signature")
    args = ap.parse_args(argv)

    try:
        zip_paths = collect_zips(args.inputs)
    except FileNotFoundError as exc:
        print("ERROR: input not found: %s" % exc, file=sys.stderr)
        return 1
    if not zip_paths:
        print("ERROR: no plugin zip files found", file=sys.stderr)
        return 1

    existing_entries = {}
    out_path = os.path.abspath(args.output)
    if os.path.isfile(out_path):
        try:
            with open(out_path, "r", encoding="utf-8") as fh:
                old_index = json.load(fh)
            if isinstance(old_index, dict) and isinstance(old_index.get("plugins"), list):
                for e in old_index["plugins"]:
                    if isinstance(e, dict) and isinstance(e.get("id"), str):
                        existing_entries[e["id"]] = e
        except Exception:
            pass

    base_url = args.base_url.rstrip("/")
    entries = {}
    for zip_path in zip_paths:
        try:
            with zipfile.ZipFile(zip_path) as zf:
                manifest = read_zip_json(zf, "manifest.json")
                if manifest is None:
                    raise ValueError("manifest.json not found or invalid")
                market_json = read_zip_json(zf, "market.json")
        except Exception as exc:
            print("ERROR: cannot read %s: %s" % (zip_path, exc), file=sys.stderr)
            return 1
        pid = str(manifest.get("id", "")).strip()
        version = str(manifest.get("version", "0.0.0")).strip() or "0.0.0"
        if not pid:
            print("ERROR: missing plugin id in %s" % zip_path, file=sys.stderr)
            return 1
        sig_status, sig_detail = plugin_signing.verify_zip(zip_path)
        if sig_status == "invalid":
            print("ERROR: invalid signature in %s: %s" % (zip_path, sig_detail),
                  file=sys.stderr)
            return 1
        if args.require_signature and sig_status != "valid":
            print("ERROR: unsigned plugin not allowed: %s" % zip_path,
                  file=sys.stderr)
            return 1
        filename = os.path.basename(zip_path)
        download_url = (base_url + "/" + filename) if base_url else filename
        meta = entry_metadata(market_json, existing_entries.get(pid))
        api_version = manifest.get("api_version", 1)
        if not isinstance(api_version, int):
            api_version = 1
        entry = {
            "id": pid,
            "name": str(manifest.get("name", pid)),
            "version": version,
            "description": str(manifest.get("description", "")),
            "author": str(manifest.get("author", "")),
            "api_version": api_version,
            "min_app_version": str(manifest.get("min_app_version", "0.0.0.0")),
            "download_url": download_url,
            "sha256": sha256_file(zip_path),
            "size": os.path.getsize(zip_path),
            "category": meta["category"],
            "tags": meta["tags"],
            "rating": meta["rating"],
            "downloads": meta["downloads"],
            "homepage": meta["homepage"],
            "changelog": meta["changelog"],
            "signed": sig_status == "valid",
        }
        if sig_status == "valid":
            entry["signer_public_key"] = sig_detail
        entries[pid] = entry
        print("indexed %s v%s (%s, %s)" % (
            pid, version, "signed" if sig_status == "valid" else "unsigned",
            filename,
        ))

    for pid, old in existing_entries.items():
        if pid not in entries:
            entries[pid] = old

    index = {
        "version": 1,
        "plugins": [entries[k] for k in sorted(entries.keys())],
    }
    os.makedirs(os.path.dirname(out_path), exist_ok=True)
    with open(out_path, "w", encoding="utf-8", newline="\n") as fh:
        json.dump(index, fh, ensure_ascii=False, indent=2)
        fh.write("\n")
    print("wrote %s (%d plugins)" % (out_path, len(entries)))
    return 0


if __name__ == "__main__":
    sys.exit(main())
