#!/usr/bin/env python3
"""Learning A Book 课堂中继基础压测脚本（纯 Python 标准库，asyncio）。

用途：在真实服务器或本机回环上验证并发连接、加入耗时、双向消息转发与延迟。
注意：本地压测时请放宽中继的每 IP 限制，例如：

  python tools/classroom-relay.py --host 127.0.0.1 --port 8766 --quiet \
    --max-conn-per-ip 0 --max-rooms-per-ip 0 --room-create-limit 0 --max-rooms 0
  python tools/relay-loadtest.py --url ws://127.0.0.1:8766/ws \
    --rooms 1 --students 100 --duration 5 --interval 0.5

  # 仅测语音转发（教师广播音频帧，不发送聊天）：
  python tools/relay-loadtest.py --url ws://127.0.0.1:8766/ws \
    --rooms 1 --students 100 --duration 5 --no-chat \
    --audio-mode udp --audio-interval 0.05 --audio-payload 40
  # WSS 音频降级（中继可不启用 --audio-port）：
  python tools/relay-loadtest.py --url wss://relay.example.com/ws \
    --rooms 1 --students 100 --duration 5 --no-chat \
    --audio-mode wss --audio-interval 0.1

如果每间教室人数超过 100，需要同时提高中继的 --max-students。
ws:// 仅建议用于本机/内网压测；测试公网节点请使用 wss://。
"""

import argparse
import asyncio
import base64
import hashlib
import json
import os
import random
import socket
import ssl
import statistics
import struct
import sys
import time
import urllib.parse

WS_GUID = "258EAFA5-E914-47DA-95CA-C5AB0DC85B11"
ROOM_ALPHABET = "ABCDEFGHJKLMNPQRSTUVWXYZ23456789"


def gen_room_code():
    return "".join(random.choice(ROOM_ALPHABET) for _ in range(6))


def masked_frame(opcode, payload):
    mask = os.urandom(4)
    header = bytearray([0x80 | (opcode & 0x0F)])
    n = len(payload)
    if n < 126:
        header.append(0x80 | n)
    elif n < 65536:
        header.append(0x80 | 126)
        header.extend(struct.pack(">H", n))
    else:
        header.append(0x80 | 127)
        header.extend(struct.pack(">Q", n))
    header.extend(mask)
    return bytes(header) + bytes(b ^ mask[i & 3] for i, b in enumerate(payload))


class ParsedUrl:
    def __init__(self, url):
        u = urllib.parse.urlsplit(url)
        if u.scheme not in ("ws", "wss"):
            raise ValueError("relay URL must start with ws:// or wss://")
        if not u.hostname:
            raise ValueError("relay URL is missing host")
        self.secure = u.scheme == "wss"
        self.host = u.hostname
        self.port = u.port or (443 if self.secure else 80)
        path = u.path or "/"
        if u.query:
            path += "?" + u.query
        self.path = path


async def ws_connect(parsed, timeout):
    ssl_ctx = None
    if parsed.secure:
        ssl_ctx = ssl.create_default_context()
    reader, writer = await asyncio.wait_for(
        asyncio.open_connection(parsed.host, parsed.port, ssl=ssl_ctx),
        timeout=timeout,
    )
    key = base64.b64encode(os.urandom(16)).decode("ascii")
    default_port = 443 if parsed.secure else 80
    host_hdr = parsed.host if parsed.port == default_port else "%s:%d" % (parsed.host, parsed.port)
    req = (
        "GET %s HTTP/1.1\r\n"
        "Host: %s\r\n"
        "Upgrade: websocket\r\n"
        "Connection: Upgrade\r\n"
        "Sec-WebSocket-Key: %s\r\n"
        "Sec-WebSocket-Version: 13\r\n"
        "User-Agent: LearningABook-LoadTest\r\n\r\n"
    ) % (parsed.path, host_hdr, key)
    writer.write(req.encode("ascii"))
    await writer.drain()
    try:
        head = await asyncio.wait_for(reader.readuntil(b"\r\n\r\n"), timeout=timeout)
    except Exception:
        writer.close()
        raise
    text = head.decode("latin1")
    lines = text.split("\r\n")
    if not lines or " 101 " not in (lines[0] + " "):
        writer.close()
        raise RuntimeError("WebSocket handshake failed: %s" % (lines[0] if lines else ""))
    headers = {}
    for line in lines[1:]:
        if ":" in line:
            k, v = line.split(":", 1)
            headers[k.strip().lower()] = v.strip()
    expected = base64.b64encode(
        hashlib.sha1((key + WS_GUID).encode("ascii")).digest()
    ).decode("ascii")
    if headers.get("sec-websocket-accept") != expected:
        writer.close()
        raise RuntimeError("invalid Sec-WebSocket-Accept")
    return reader, writer


async def _read_exact(reader, n, timeout):
    if n == 0:
        return b""
    return await asyncio.wait_for(reader.readexactly(n), timeout=timeout)


async def recv_event(reader, writer, timeout=None):
    """读取一条完整消息；返回 ("text", str) 或 ("binary", bytes)。"""
    while True:
        try:
            head = await _read_exact(reader, 2, timeout)
        except asyncio.IncompleteReadError:
            raise ConnectionError("connection closed")
        b1, b2 = head[0], head[1]
        opcode = b1 & 0x0F
        masked = bool(b2 & 0x80)
        length = b2 & 0x7F
        if length == 126:
            length = struct.unpack(">H", await _read_exact(reader, 2, timeout))[0]
        elif length == 127:
            length = struct.unpack(">Q", await _read_exact(reader, 8, timeout))[0]
        if length > 2 * 1024 * 1024:
            raise RuntimeError("frame too large")
        if masked:
            mask = await _read_exact(reader, 4, timeout)
            data = bytearray(await _read_exact(reader, length, timeout))
            for i in range(length):
                data[i] ^= mask[i & 3]
            payload = bytes(data)
        else:
            payload = await _read_exact(reader, length, timeout)
        if opcode == 0x9:  # ping
            writer.write(masked_frame(0xA, payload))
            await writer.drain()
            continue
        if opcode == 0xA:  # pong
            continue
        if opcode == 0x8:
            raise ConnectionError("server sent close")
        if opcode == 0x1:
            return "text", payload.decode("utf-8", errors="replace")
        if opcode == 0x2:
            return "binary", payload
        # 其他/分片帧在压测消息中不会出现，忽略继续读取


async def recv_text(reader, writer, timeout=None):
    """读取一条完整文本消息；处理服务端 Ping/Pong/Close；连接关闭抛 ConnectionError。"""
    kind, data = await recv_event(reader, writer, timeout)
    if kind == "binary":
        raise RuntimeError("unexpected binary frame")
    return data


async def send_json(writer, obj):
    data = json.dumps(obj, ensure_ascii=False, separators=(",", ":")).encode("utf-8")
    writer.write(masked_frame(0x1, data))
    await writer.drain()


async def send_binary(writer, data):
    writer.write(masked_frame(0x2, data))
    await writer.drain()


# ── 课堂语音音频帧压测辅助（格式与 gui/classroom_audio.ml 一致） ──

AUDIO_HEADER_SIZE = 64
AUDIO_FLAG_HELLO = 1
AUDIO_CODEC_PCMU = 1


def build_audio_frame(token, speaker, seq, ts_ms, payload, flags=0, codec=AUDIO_CODEC_PCMU):
    token_b = token.encode("ascii")[:16].ljust(16, b"\x00")
    speaker_raw = speaker.encode("utf-8")[:32]
    speaker_b = speaker_raw.ljust(32, b"\x00")
    header = struct.pack(
        ">4sBBBBII16s32s",
        b"LABA", 1, codec, flags & 0xFF, len(speaker_raw),
        seq & 0xFFFFFFFF, int(ts_ms) & 0xFFFFFFFF, token_b, speaker_b,
    )
    return header + payload


def parse_audio_packet(data):
    if len(data) < AUDIO_HEADER_SIZE or data[:4] != b"LABA":
        return None
    if data[4] != 1 or data[5] not in (1, 2):
        return None
    flags = data[6]
    slen = data[7]
    if slen < 1 or slen > 32:
        return None
    seq, ts = struct.unpack(">II", data[8:16])
    try:
        speaker = data[32:32 + slen].decode("utf-8", errors="replace")
    except Exception:
        return None
    return flags, speaker, ts


class AudioDatagramProtocol(asyncio.DatagramProtocol):
    def __init__(self, stats, count_teacher):
        self.stats = stats
        self.count_teacher = count_teacher
        self.transport = None

    def connection_made(self, transport):
        self.transport = transport

    def datagram_received(self, data, addr):
        if not self.count_teacher:
            return
        pkt = parse_audio_packet(data)
        if pkt is None:
            return
        flags, speaker, ts = pkt
        if flags & AUDIO_FLAG_HELLO:
            return
        if speaker == "teacher":
            self.stats.recv_audio += 1
            now_ms = int(time.time() * 1000)
            self.stats.lat_audio.append(float((now_ms - int(ts)) & 0xFFFFFFFF))


class Stats:
    def __init__(self):
        self.teachers_ok = 0
        self.students_ok = 0
        self.join_seconds = 0.0
        self.sent_broadcasts = 0
        self.sent_student = 0
        self.recv_student_broadcasts = 0
        self.recv_teacher_student = 0
        self.lat_broadcast = []
        self.lat_student = []
        self.sent_audio = 0
        self.recv_audio = 0
        self.lat_audio = []
        self.errors = 0
        self.error_samples = []

    def note_error(self, msg):
        self.errors += 1
        if len(self.error_samples) < 8:
            self.error_samples.append(msg)


def percentile(sorted_values, pct):
    if not sorted_values:
        return 0.0
    if len(sorted_values) == 1:
        return sorted_values[0]
    k = (len(sorted_values) - 1) * pct
    lo = int(k)
    hi = min(lo + 1, len(sorted_values) - 1)
    frac = k - lo
    return sorted_values[lo] * (1 - frac) + sorted_values[hi] * frac


def summarize_latency(values):
    if not values:
        return {"p50_ms": 0.0, "p95_ms": 0.0, "max_ms": 0.0, "avg_ms": 0.0}
    s = sorted(values)
    return {
        "p50_ms": round(percentile(s, 0.50), 2),
        "p95_ms": round(percentile(s, 0.95), 2),
        "max_ms": round(s[-1], 2),
        "avg_ms": round(statistics.fmean(s), 2),
    }


async def run_room(parsed, room, n_students, args, stats):
    timeout = args.timeout
    t0 = time.time()
    t_reader, t_writer = await ws_connect(parsed, timeout)
    await send_json(t_writer, {
        "type": "relay_join", "role": "teacher", "room": room,
        "name": "Teacher", "student_id": "teacher",
    })
    reply = json.loads(await recv_text(t_reader, t_writer, timeout))
    if reply.get("type") != "relay_ok":
        raise RuntimeError("teacher join failed in room %s: %s" % (room, reply))
    teacher_token = reply.get("audio_token") or ""
    audio_port = int(reply.get("audio_port") or 0)
    stats.teachers_ok += 1

    joined = {"n": 0}
    stop_readers = {"flag": False}

    async def handle_binary_audio(data):
        if args.audio_mode != "wss":
            return
        pkt = parse_audio_packet(data)
        if pkt is None:
            return
        flags, speaker, ts = pkt
        if flags & AUDIO_FLAG_HELLO:
            return
        if speaker == "teacher":
            stats.recv_audio += 1
            now_ms = int(time.time() * 1000)
            stats.lat_audio.append(float((now_ms - int(ts)) & 0xFFFFFFFF))

    async def teacher_reader():
        while True:
            try:
                kind, data = await recv_event(t_reader, t_writer, None)
            except asyncio.CancelledError:
                raise
            except Exception as exc:
                if not stop_readers["flag"]:
                    stats.note_error("teacher reader: %s" % exc)
                return
            if kind == "binary":
                await handle_binary_audio(data)
                continue
            txt = data
            try:
                msg = json.loads(txt)
            except Exception:
                stats.note_error("teacher bad json")
                continue
            typ = msg.get("type")
            if typ == "relay_joined":
                joined["n"] += 1
            elif typ == "relay_msg":
                payload = msg.get("payload")
                if isinstance(payload, dict) and payload.get("type") == "chat":
                    cm = payload.get("message") or {}
                    ts = cm.get("ts")
                    if isinstance(ts, (int, float)):
                        stats.lat_student.append(time.time() * 1000.0 - ts)
                    stats.recv_teacher_student += 1
            elif typ == "relay_error":
                stats.note_error("teacher relay_error: %s" % msg.get("message"))

    t_reader_task = asyncio.create_task(teacher_reader())

    async def connect_student(i):
        sid = "stu_%s_%d" % (room, i)
        r, w = await ws_connect(parsed, timeout)
        await send_json(w, {
            "type": "relay_join", "role": "student", "room": room,
            "name": "Student%d" % i, "student_id": sid,
        })
        rep = json.loads(await recv_text(r, w, timeout))
        if rep.get("type") != "relay_ok":
            w.close()
            raise RuntimeError("student %d join failed: %s" % (i, rep))
        return r, w, sid, (rep.get("audio_token") or "")

    pairs = await asyncio.gather(*[connect_student(i) for i in range(n_students)])
    stats.students_ok += len(pairs)
    join_deadline = time.time() + timeout
    while joined["n"] < n_students and time.time() < join_deadline:
        await asyncio.sleep(0.01)
    stats.join_seconds = time.time() - t0

    tasks = [t_reader_task]
    writers = [t_writer]

    async def student_reader(r, w):
        while True:
            try:
                kind, data = await recv_event(r, w, None)
            except asyncio.CancelledError:
                raise
            except Exception as exc:
                if not stop_readers["flag"]:
                    stats.note_error("student reader: %s" % exc)
                return
            if kind == "binary":
                await handle_binary_audio(data)
                continue
            txt = data
            try:
                msg = json.loads(txt)
            except Exception:
                stats.note_error("student bad json")
                continue
            typ = msg.get("type")
            if typ == "chat":
                cm = msg.get("message") or {}
                ts = cm.get("ts")
                if isinstance(ts, (int, float)):
                    stats.lat_broadcast.append(time.time() * 1000.0 - ts)
                stats.recv_student_broadcasts += 1
            elif typ == "relay_error":
                stats.note_error("student relay_error: %s" % msg.get("message"))

    for r, w, _sid, _tok in pairs:
        writers.append(w)
        tasks.append(asyncio.create_task(student_reader(r, w)))

    audio_mode = args.audio_mode
    udp_transports = []
    udp_dest = None
    teacher_udp_transport = None
    if audio_mode == "udp":
        if audio_port <= 0:
            raise RuntimeError("relay UDP audio disabled (start relay with --audio-port)")
        if not teacher_token:
            raise RuntimeError("relay did not issue audio tokens")
        udp_dest = (socket.gethostbyname(parsed.host), audio_port)
        loop = asyncio.get_running_loop()

        async def make_udp(count_teacher):
            proto = AudioDatagramProtocol(stats, count_teacher)
            tr, _ = await loop.create_datagram_endpoint(
                lambda: proto, local_addr=("0.0.0.0", 0)
            )
            return tr, proto

        teacher_udp_transport, _ = await make_udp(False)
        udp_transports.append((teacher_udp_transport, None))
        teacher_udp_transport.sendto(
            build_audio_frame(teacher_token, "teacher", 0, 0, b"", flags=AUDIO_FLAG_HELLO),
            udp_dest,
        )
        for _r, _w, sid, tok in pairs:
            tr, proto = await make_udp(True)
            udp_transports.append((tr, proto))
            if tok:
                tr.sendto(
                    build_audio_frame(tok, sid, 0, 0, b"", flags=AUDIO_FLAG_HELLO),
                    udp_dest,
                )
        await asyncio.sleep(0.15)
    elif audio_mode == "wss":
        if not teacher_token:
            raise RuntimeError("relay did not issue audio tokens")

    start = time.time()
    end = start + args.duration
    seq = {"b": 0, "s": 0}
    audio_seq = {"n": 0}

    async def teacher_sender():
        while True:
            now = time.time()
            if now >= end:
                break
            seq["b"] += 1
            payload = {
                "v": 1, "type": "chat",
                "message": {
                    "id": "b%d" % seq["b"], "from": "Teacher", "role": "teacher",
                    "text": "load test broadcast message", "page": 1,
                    "ts": time.time() * 1000.0,
                },
            }
            await send_json(t_writer, {"type": "relay_broadcast", "payload": payload})
            stats.sent_broadcasts += 1
            await asyncio.sleep(args.interval)

    async def student_sender(idx, w):
        await asyncio.sleep(random.uniform(0.0, min(args.interval * 0.25, 0.2)))
        while True:
            now = time.time()
            if now >= end:
                break
            seq["s"] += 1
            await send_json(w, {
                "v": 1, "type": "chat",
                "message": {
                    "id": "s%d" % seq["s"], "from": "Student%d" % idx,
                    "role": "student", "text": "load test student message",
                    "page": 1, "ts": time.time() * 1000.0,
                },
            })
            stats.sent_student += 1
            await asyncio.sleep(args.interval)

    async def teacher_audio_sender():
        payload = b"\x55" * max(1, args.audio_payload)
        while True:
            now = time.time()
            if now >= end:
                break
            n = audio_seq["n"]
            audio_seq["n"] += 1
            frame = build_audio_frame(
                teacher_token, "teacher", n, now * 1000.0, payload
            )
            if audio_mode == "udp":
                teacher_udp_transport.sendto(frame, udp_dest)
            elif audio_mode == "wss":
                await send_binary(t_writer, frame)
            stats.sent_audio += 1
            await asyncio.sleep(args.audio_interval)

    send_tasks = []
    if not args.no_chat:
        for i, (_r, w, _sid, _tok) in enumerate(pairs):
            send_tasks.append(asyncio.create_task(student_sender(i, w)))
        send_tasks.append(asyncio.create_task(teacher_sender()))
    if audio_mode != "none":
        send_tasks.append(asyncio.create_task(teacher_audio_sender()))
    if send_tasks:
        await asyncio.gather(*send_tasks, return_exceptions=False)
    else:
        await asyncio.sleep(args.duration)
    await asyncio.sleep(args.drain)
    stop_readers["flag"] = True
    for task in tasks:
        task.cancel()
    await asyncio.gather(*tasks, return_exceptions=True)
    for tr, _ in udp_transports:
        try:
            tr.close()
        except Exception:
            pass
    for w in writers:
        try:
            w.close()
            await w.wait_closed()
        except Exception:
            pass


async def main_async(args):
    parsed = ParsedUrl(args.url)
    stats = Stats()
    rooms = set()
    while len(rooms) < args.rooms:
        rooms.add(gen_room_code())
    rooms = list(rooms)
    started = time.time()
    tasks = [run_room(parsed, room, args.students, args, stats) for room in rooms]
    results = await asyncio.gather(*tasks, return_exceptions=True)
    elapsed = time.time() - started
    failures = []
    for i, res in enumerate(results):
        if isinstance(res, Exception):
            failures.append("room %s: %s" % (rooms[i], res))
    expected_broadcast = stats.sent_broadcasts * args.students
    expected_student = stats.sent_student
    total_delivered = stats.recv_student_broadcasts + stats.recv_teacher_student
    expected_audio = stats.sent_audio * args.students if args.audio_mode != "none" else 0
    summary = {
        "url": args.url,
        "rooms": args.rooms,
        "students_per_room": args.students,
        "connections": args.rooms * (args.students + 1),
        "duration_s": round(args.duration, 2),
        "interval_s": args.interval,
        "elapsed_s": round(elapsed, 2),
        "teachers_ok": stats.teachers_ok,
        "students_ok": stats.students_ok,
        "join_seconds": round(stats.join_seconds, 3),
        "broadcasts_sent": stats.sent_broadcasts,
        "broadcast_deliveries": stats.recv_student_broadcasts,
        "broadcast_expected": expected_broadcast,
        "broadcast_delivery_ratio": round(
            stats.recv_student_broadcasts / expected_broadcast, 4
        ) if expected_broadcast else 1.0,
        "student_messages_sent": stats.sent_student,
        "teacher_deliveries": stats.recv_teacher_student,
        "teacher_delivery_ratio": round(
            stats.recv_teacher_student / expected_student, 4
        ) if expected_student else 1.0,
        "delivered_msg_per_s": round(total_delivered / elapsed, 1) if elapsed > 0 else 0.0,
        "broadcast_latency": summarize_latency(stats.lat_broadcast),
        "student_latency": summarize_latency(stats.lat_student),
        "errors": stats.errors,
        "error_samples": stats.error_samples,
        "failures": failures,
    }
    if args.audio_mode != "none":
        summary.update({
            "audio_mode": args.audio_mode,
            "audio_interval_s": args.audio_interval,
            "audio_payload_bytes": args.audio_payload,
            "audio_frames_sent": stats.sent_audio,
            "audio_deliveries": stats.recv_audio,
            "audio_expected": expected_audio,
            "audio_delivery_ratio": round(
                stats.recv_audio / expected_audio, 4
            ) if expected_audio else 1.0,
            "audio_delivered_per_s": round(
                stats.recv_audio / elapsed, 1
            ) if elapsed > 0 else 0.0,
            "audio_latency": summarize_latency(stats.lat_audio),
        })
    if args.json:
        print(json.dumps(summary, ensure_ascii=False, indent=2))
    else:
        print("classroom relay load test")
        print("  URL: %s" % summary["url"])
        print("  rooms=%d students/room=%d connections=%d duration=%.1fs interval=%.2fs" % (
            summary["rooms"], summary["students_per_room"],
            summary["connections"], summary["duration_s"], summary["interval_s"]))
        print("  joined: %d teachers, %d students (join %.3fs)" % (
            summary["teachers_ok"], summary["students_ok"], summary["join_seconds"]))
        if not args.no_chat:
            print("  teacher broadcasts: sent %d, student deliveries %d/%d (%.1f%%)" % (
                summary["broadcasts_sent"], summary["broadcast_deliveries"],
                summary["broadcast_expected"], summary["broadcast_delivery_ratio"] * 100.0))
            print("  student messages: sent %d, teacher deliveries %d/%d (%.1f%%)" % (
                summary["student_messages_sent"], summary["teacher_deliveries"],
                summary["student_messages_sent"], summary["teacher_delivery_ratio"] * 100.0))
            print("  delivered throughput: %.1f msg/s" % summary["delivered_msg_per_s"])
            lb = summary["broadcast_latency"]
            ls = summary["student_latency"]
            print("  broadcast latency ms: p50=%.2f p95=%.2f max=%.2f" % (
                lb["p50_ms"], lb["p95_ms"], lb["max_ms"]))
            print("  student->teacher latency ms: p50=%.2f p95=%.2f max=%.2f" % (
                ls["p50_ms"], ls["p95_ms"], ls["max_ms"]))
        if args.audio_mode != "none":
            la = summary["audio_latency"]
            print("  audio (%s): frames sent %d, deliveries %d/%d (%.1f%%), %.1f deliveries/s" % (
                summary["audio_mode"], summary["audio_frames_sent"],
                summary["audio_deliveries"], summary["audio_expected"],
                summary["audio_delivery_ratio"] * 100.0,
                summary["audio_delivered_per_s"]))
            print("  audio latency ms: p50=%.2f p95=%.2f max=%.2f" % (
                la["p50_ms"], la["p95_ms"], la["max_ms"]))
        print("  errors=%d failures=%d" % (summary["errors"], len(summary["failures"])))
        for f in summary["failures"] + summary["error_samples"]:
            print("  ! %s" % f)
    if failures or stats.errors or stats.teachers_ok != args.rooms or stats.students_ok != args.rooms * args.students:
        return 1
    if args.audio_mode != "none" and stats.sent_audio == 0:
        return 1
    return 0


def main():
    parser = argparse.ArgumentParser(description="Learning A Book classroom relay load test")
    parser.add_argument("--url", default="ws://127.0.0.1:8766/ws",
                        help="relay WebSocket URL (use wss:// for public nodes)")
    parser.add_argument("--rooms", type=int, default=1)
    parser.add_argument("--students", type=int, default=100, help="students per room")
    parser.add_argument("--duration", type=float, default=5.0, help="test duration in seconds")
    parser.add_argument("--interval", type=float, default=1.0,
                        help="seconds between messages per sender")
    parser.add_argument("--drain", type=float, default=0.5,
                        help="seconds to wait for in-flight messages after sending stops")
    parser.add_argument("--timeout", type=float, default=10.0, help="join/handshake timeout")
    parser.add_argument("--no-chat", action="store_true",
                        help="skip chat traffic (useful for isolated voice load tests)")
    parser.add_argument("--audio-mode", choices=["none", "udp", "wss"], default="none",
                        help="also send teacher audio frames over UDP or WSS binary frames")
    parser.add_argument("--audio-interval", type=float, default=0.1,
                        help="seconds between teacher audio frames in audio mode")
    parser.add_argument("--audio-payload", type=int, default=160,
                        help="audio payload bytes (160 for mu-law, ~40 for Opus)")
    parser.add_argument("--json", action="store_true", help="print JSON summary")
    args = parser.parse_args()
    if args.rooms < 1 or args.students < 1:
        parser.error("--rooms and --students must be >= 1")
    if args.duration <= 0 or args.interval <= 0:
        parser.error("--duration and --interval must be > 0")
    if args.audio_interval <= 0:
        parser.error("--audio-interval must be > 0")
    if not (1 <= args.audio_payload <= 1000):
        parser.error("--audio-payload must be 1..1000")
    try:
        rc = asyncio.run(main_async(args))
    except KeyboardInterrupt:
        rc = 130
    sys.exit(rc)


if __name__ == "__main__":
    main()
