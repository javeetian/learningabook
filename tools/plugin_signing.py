#!/usr/bin/env python3
"""Ed25519 plugin package signing helpers and CLI.

Pure Python implementation (no third-party crypto dependencies).
Used by tools/pack-plugin.py (--key) and as a standalone keygen/verify tool:

  python tools/plugin_signing.py keygen -o plugin-signing-key.json
  python tools/plugin_signing.py pubkey plugin-signing-key.json
  python tools/plugin_signing.py verify <plugin_dir>
"""

import argparse
import hashlib
import json
import os
import sys

# ── Ed25519 (RFC 8032) ──

P = 2**255 - 19
L = 2**252 + 27742317777372353535851937790883648493
D = (-121665 * pow(121666, P - 2, P)) % P
I = pow(2, (P - 1) // 4, P)


def _xrecover(y):
    xx = ((y * y - 1) * pow((D * y * y + 1) % P, P - 2, P)) % P
    x = pow(xx, (P + 3) // 8, P)
    if (x * x - xx) % P != 0:
        x = (x * I) % P
    if x & 1:
        x = P - x
    return x


BY = (4 * pow(5, P - 2, P)) % P
BX = _xrecover(BY)
B = (BX % P, BY % P)


def _edwards(p, q):
    x1, y1 = p
    x2, y2 = q
    x1x2 = x1 * x2 % P
    y1y2 = y1 * y2 % P
    dxy = D * x1x2 % P * y1y2 % P
    den1 = pow((1 + dxy) % P, P - 2, P)
    den2 = pow((1 - dxy) % P, P - 2, P)
    x3 = (x1 * y2 + x2 * y1) % P * den1 % P
    y3 = (y1y2 + x1x2) % P * den2 % P
    return (x3, y3)


def _scalarmult(p, e):
    if e == 0:
        return (0, 1)
    q = _scalarmult(p, e >> 1)
    q = _edwards(q, q)
    if e & 1:
        q = _edwards(q, p)
    return q


def _encodepoint(p):
    x, y = p
    bits = [(y >> i) & 1 for i in range(255)] + [x & 1]
    out = bytearray(32)
    for i, bit in enumerate(bits):
        out[i // 8] |= bit << (i % 8)
    return bytes(out)


def _decodepoint(s):
    if len(s) != 32:
        return None
    n = int.from_bytes(s, "little")
    sign = (n >> 255) & 1
    y = n & ((1 << 255) - 1)
    if y >= P:
        return None
    xx = ((y * y - 1) * pow((D * y * y + 1) % P, P - 2, P)) % P
    x = pow(xx, (P + 3) // 8, P)
    if (x * x - xx) % P != 0:
        x = (x * I) % P
    if (x * x - xx) % P != 0:
        return None
    if (x & 1) != sign:
        x = P - x
    if (-x * x + y * y - 1 - D * x * x * y * y) % P != 0:
        return None
    return (x, y)


def _clamp_expand(seed):
    if len(seed) != 32:
        raise ValueError("Ed25519 seed must be 32 bytes")
    h = hashlib.sha512(seed).digest()
    a_bytes = bytearray(h[:32])
    a_bytes[0] &= 248
    a_bytes[31] &= 127
    a_bytes[31] |= 64
    a = int.from_bytes(a_bytes, "little")
    return a, h[32:]


def public_key(seed):
    a, _ = _clamp_expand(seed)
    return _encodepoint(_scalarmult(B, a))


def sign(seed, msg):
    a, prefix = _clamp_expand(seed)
    pk = _encodepoint(_scalarmult(B, a))
    r = int.from_bytes(hashlib.sha512(prefix + msg).digest(), "little") % L
    R = _encodepoint(_scalarmult(B, r))
    k = int.from_bytes(hashlib.sha512(R + pk + msg).digest(), "little") % L
    S = (r + k * a) % L
    return R + S.to_bytes(32, "little"), pk


def verify(pk, msg, sig):
    if len(pk) != 32 or len(sig) != 64:
        return False
    A = _decodepoint(pk)
    R = _decodepoint(sig[:32])
    if A is None or R is None:
        return False
    S = int.from_bytes(sig[32:], "little")
    if S >= L:
        return False
    k = int.from_bytes(hashlib.sha512(sig[:32] + pk + msg).digest(), "little") % L
    lhs = _scalarmult(B, S)
    rhs = _edwards(R, _scalarmult(A, k))
    return _encodepoint(lhs) == _encodepoint(rhs)


# ── Canonical manifest / package payload ──

SIGNATURE_ALGORITHM = "ed25519"
SIGNATURE_PREFIX = b"labb-plugin-signature-v1\n"
SKIP_DIRS = {"__pycache__", ".git", "dist", ".idea", ".vscode"}
SKIP_FILES = {"plugin.log", ".DS_Store"}


def _escape_json_string(s):
    out = ['"']
    for ch in s:
        code = ord(ch)
        if ch == '"':
            out.append('\\"')
        elif ch == "\\":
            out.append("\\\\")
        elif ch == "\n":
            out.append("\\n")
        elif ch == "\r":
            out.append("\\r")
        elif ch == "\t":
            out.append("\\t")
        elif ch == "\b":
            out.append("\\b")
        elif ch == "\f":
            out.append("\\f")
        elif code < 0x20:
            out.append("\\u%04x" % code)
        else:
            out.append(ch)
    out.append('"')
    return "".join(out)


def canonical_json(value):
    """Deterministic compact JSON matching the OCaml host implementation."""
    if value is None:
        return "null"
    if value is True:
        return "true"
    if value is False:
        return "false"
    if isinstance(value, int):
        return str(value)
    if isinstance(value, str):
        return _escape_json_string(value)
    if isinstance(value, list):
        return "[" + ",".join(canonical_json(x) for x in value) + "]"
    if isinstance(value, dict):
        parts = []
        for key in sorted(value.keys()):
            parts.append(_escape_json_string(str(key)) + ":" + canonical_json(value[key]))
        return "{" + ",".join(parts) + "}"
    raise TypeError("unsupported JSON value in signed manifest: %r" % (value,))


def collect_files(plugin_dir):
    """Return sorted (relative_path, sha256_hex) pairs for package files."""
    result = []
    for root, dirs, files in os.walk(plugin_dir):
        dirs[:] = sorted(d for d in dirs if d not in SKIP_DIRS)
        for name in sorted(files):
            if name in SKIP_FILES or name.endswith(".pyc"):
                continue
            full = os.path.join(root, name)
            rel = os.path.relpath(full, plugin_dir).replace(os.sep, "/")
            if rel == "manifest.json":
                continue
            h = hashlib.sha256()
            with open(full, "rb") as fh:
                for chunk in iter(lambda: fh.read(1024 * 1024), b""):
                    h.update(chunk)
            result.append((rel, h.hexdigest()))
    result.sort(key=lambda item: item[0])
    return result


def signature_payload_from_files(manifest, files):
    stripped = {k: v for k, v in manifest.items() if k != "signature"}
    lines = "".join("%s  %s\n" % (digest, rel) for rel, digest in files)
    return (
        SIGNATURE_PREFIX
        + canonical_json(stripped).encode("utf-8")
        + b"\n"
        + lines.encode("utf-8")
    )


def collect_files_zip(zip_path):
    import zipfile
    result = []
    with zipfile.ZipFile(zip_path) as zf:
        for info in zf.infolist():
            if info.is_dir():
                continue
            name = info.filename.replace("\\", "/")
            parts = name.split("/")
            if any(p in SKIP_DIRS for p in parts[:-1]):
                continue
            base = parts[-1]
            if base in SKIP_FILES or base.endswith(".pyc"):
                continue
            if name == "manifest.json":
                continue
            data = zf.read(info)
            result.append((name, hashlib.sha256(data).hexdigest()))
    result.sort(key=lambda item: item[0])
    return result


def _check_signature(manifest, payload):
    sig = manifest.get("signature")
    if not isinstance(sig, dict):
        return ("invalid", "signature must be a JSON object")
    if sig.get("algorithm") != SIGNATURE_ALGORITHM:
        return ("invalid", "unsupported signature algorithm")
    pk_hex = sig.get("public_key", "")
    value_hex = sig.get("value", "")
    if not isinstance(pk_hex, str) or not isinstance(value_hex, str):
        return ("invalid", "signature fields must be strings")
    try:
        pk = bytes.fromhex(pk_hex)
        value = bytes.fromhex(value_hex)
    except ValueError:
        return ("invalid", "malformed signature hex")
    if len(pk) != 32 or len(value) != 64:
        return ("invalid", "invalid public key or signature length")
    if verify(pk, payload, value):
        return ("valid", pk.hex())
    return ("invalid", "signature does not match plugin contents")


def verify_zip(zip_path):
    import zipfile
    try:
        with zipfile.ZipFile(zip_path) as zf:
            names = set(zf.namelist())
            if "manifest.json" not in names:
                return ("invalid", "manifest.json not found in zip")
            manifest = json.loads(zf.read("manifest.json").decode("utf-8"))
    except Exception as exc:
        return ("invalid", "cannot read plugin zip: %s" % exc)
    if not isinstance(manifest, dict):
        return ("invalid", "manifest root must be an object")
    if "signature" not in manifest:
        return ("unsigned", None)
    payload = signature_payload_from_files(manifest, collect_files_zip(zip_path))
    return _check_signature(manifest, payload)


def signature_payload(manifest, plugin_dir):
    stripped = {k: v for k, v in manifest.items() if k != "signature"}
    lines = "".join(
        "%s  %s\n" % (digest, rel) for rel, digest in collect_files(plugin_dir)
    )
    return (
        SIGNATURE_PREFIX
        + canonical_json(stripped).encode("utf-8")
        + b"\n"
        + lines.encode("utf-8")
    )


def sign_manifest(manifest, plugin_dir, key_path):
    seed, _expected_pk = load_key(key_path)
    stripped = {k: v for k, v in manifest.items() if k != "signature"}
    payload = signature_payload(stripped, plugin_dir)
    sig, pk = sign(seed, payload)
    signed = dict(stripped)
    signed["signature"] = {
        "algorithm": SIGNATURE_ALGORITHM,
        "public_key": pk.hex(),
        "value": sig.hex(),
    }
    return signed


def verify_manifest(manifest, plugin_dir):
    """Return ("unsigned"|"valid"|"invalid", detail)."""
    if "signature" not in manifest:
        return ("unsigned", None)
    sig = manifest.get("signature")
    if not isinstance(sig, dict):
        return ("invalid", "signature must be a JSON object")
    if sig.get("algorithm") != SIGNATURE_ALGORITHM:
        return ("invalid", "unsupported signature algorithm")
    pk_hex = sig.get("public_key", "")
    value_hex = sig.get("value", "")
    if not isinstance(pk_hex, str) or not isinstance(value_hex, str):
        return ("invalid", "signature fields must be strings")
    try:
        pk = bytes.fromhex(pk_hex)
        value = bytes.fromhex(value_hex)
    except ValueError:
        return ("invalid", "malformed signature hex")
    if len(pk) != 32 or len(value) != 64:
        return ("invalid", "invalid public key or signature length")
    payload = signature_payload(manifest, plugin_dir)
    if verify(pk, payload, value):
        return ("valid", pk.hex())
    return ("invalid", "signature does not match plugin contents")


def verify_plugin_dir(plugin_dir):
    manifest_path = os.path.join(plugin_dir, "manifest.json")
    if not os.path.isfile(manifest_path):
        return ("invalid", "manifest.json not found")
    try:
        with open(manifest_path, "r", encoding="utf-8") as fh:
            manifest = json.load(fh)
    except Exception as exc:
        return ("invalid", "cannot read manifest.json: %s" % exc)
    if not isinstance(manifest, dict):
        return ("invalid", "manifest root must be an object")
    return verify_manifest(manifest, plugin_dir)


# ── Key management ──


def generate_key():
    seed = os.urandom(32)
    pk = public_key(seed)
    return {
        "algorithm": SIGNATURE_ALGORITHM,
        "seed": seed.hex(),
        "public_key": pk.hex(),
    }


def load_key(path):
    with open(path, "r", encoding="utf-8") as fh:
        data = json.load(fh)
    if not isinstance(data, dict):
        raise ValueError("key file must be a JSON object")
    seed_hex = data.get("seed", "")
    if not isinstance(seed_hex, str):
        raise ValueError("key seed must be a hex string")
    seed = bytes.fromhex(seed_hex)
    if len(seed) != 32:
        raise ValueError("key seed must be 32 bytes (64 hex chars)")
    pk = public_key(seed)
    expected = data.get("public_key")
    if expected and expected.lower() != pk.hex():
        raise ValueError("key file public_key does not match seed")
    return seed, pk


def key_fingerprint(pk_hex):
    digest = hashlib.sha256(bytes.fromhex(pk_hex)).hexdigest()
    return digest[:16]


def main(argv=None):
    for stream in (sys.stdout, sys.stderr):
        try:
            stream.reconfigure(encoding="utf-8")
        except Exception:
            pass
    parser = argparse.ArgumentParser(description="Ed25519 plugin signing tool")
    sub = parser.add_subparsers(dest="cmd", required=True)

    p_keygen = sub.add_parser("keygen", help="generate a signing key pair")
    p_keygen.add_argument("-o", "--output", default="plugin-signing-key.json")
    p_keygen.add_argument("--force", action="store_true")

    p_pub = sub.add_parser("pubkey", help="print the public key of a key file")
    p_pub.add_argument("key")

    p_verify = sub.add_parser("verify", help="verify a plugin directory")
    p_verify.add_argument("plugin_dir")

    args = parser.parse_args(argv)
    if args.cmd == "keygen":
        if os.path.exists(args.output) and not args.force:
            print("error: key file already exists (use --force): %s" % args.output,
                  file=sys.stderr)
            return 1
        key = generate_key()
        with open(args.output, "w", encoding="utf-8", newline="\n") as fh:
            json.dump(key, fh, ensure_ascii=False, indent=2)
            fh.write("\n")
        print("Wrote signing key: %s" % os.path.abspath(args.output))
        print("public_key: %s" % key["public_key"])
        print("fingerprint: %s" % key_fingerprint(key["public_key"]))
        print("Keep the key file private; share only the public key.")
        return 0
    if args.cmd == "pubkey":
        try:
            _seed, pk = load_key(args.key)
        except Exception as exc:
            print("error: %s" % exc, file=sys.stderr)
            return 1
        print(pk.hex())
        return 0
    if args.cmd == "verify":
        status, detail = verify_plugin_dir(args.plugin_dir)
        if status == "valid":
            print("valid signature, public_key=%s fingerprint=%s"
                  % (detail, key_fingerprint(detail)))
            return 0
        if status == "unsigned":
            print("unsigned plugin (no signature)")
            return 2
        print("invalid signature: %s" % detail)
        return 1
    return 1


if __name__ == "__main__":
    sys.exit(main())
