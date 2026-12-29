#!/usr/bin/env python3
"""Learning A Book 课堂公网中继服务器（纯 Python 标准库，支持 ws:// 与 wss://）。

中继只负责按房间码转发课堂 JSON 消息，不解析教材内容：
  教师 / 学生 --WebSocket--> 中继服务器
教师端发送:
  {"type":"relay_join","role":"teacher","room":"ABCDEF","name":"..."}
  {"type":"relay_to","to":"<student client id>","payload":{...}}
  {"type":"relay_broadcast","payload":{...}}
学生端发送:
  {"type":"relay_join","role":"student","room":"ABCDEF","name":"..."}
  {...任意课堂消息...}  -> 中继包装为 relay_msg 发给教师

中继发给教师:
  relay_ok / relay_error / relay_joined / relay_left / relay_msg
中继发给学生:
  relay_ok / relay_error / relay_closed 以及教师通过 relay_to 发来的课堂消息

用法:
  python tools/classroom-relay.py --port 8766
  python tools/classroom-relay.py --host 0.0.0.0 --port 8766 --cert cert.pem --key key.pem
  python tools/classroom-relay.py --port 8766 --audio-port 8767   # 开启课堂实时语音 UDP 转发
"""

import argparse
import base64
import hashlib
import json
import os
import re
import secrets
import socket
import ssl
import struct
import sys
import threading
import time

WS_GUID = "258EAFA5-E914-47DA-95CA-C5AB0DC85B11"
ROOM_RE = re.compile(r"^[ABCDEFGHJKLMNPQRSTUVWXYZ23456789]{6}$")
MAX_HTTP_HEADER = 16 * 1024
MAX_FRAME_PAYLOAD = 1024 * 1024
MAX_NAME_CHARS = 100

# 课堂实时语音 UDP 帧头（与 gui/classroom_audio.ml 保持一致）
AUDIO_MAGIC = b"LABA"
AUDIO_VERSION = 1
AUDIO_CODEC_PCMU = 1
AUDIO_CODEC_OPUS = 2
AUDIO_FLAG_HELLO = 1
AUDIO_HEADER_SIZE = 64
AUDIO_MAX_PAYLOAD = 1024
AUDIO_TOKEN_BYTES = 16
AUDIO_SPEAKER_BYTES = 32


class ProtocolError(Exception):
    pass


def sanitize_log(text, limit=300):
    """日志脱敏：去掉控制字符/换行并截断，避免把用户内容或伪造换行写入日志。"""
    s = str(text)
    out = []
    for ch in s:
        o = ord(ch)
        if o < 32 or o == 127:
            out.append(" ")
        else:
            out.append(ch)
    s = "".join(out)
    if len(s) > limit:
        s = s[:limit] + "..."
    return s


def truncate_utf8_bytes(text, max_bytes):
    data = str(text).encode("utf-8", errors="replace")
    if len(data) <= max_bytes:
        return data
    return data[:max_bytes].decode("utf-8", errors="ignore").encode("utf-8")


def addr_ip(addr):
    try:
        return addr[0]
    except Exception:
        return "?"


def log(msg):
    if not QUIET:
        sys.stderr.write("[relay] %s\n" % sanitize_log(msg, 300))
        sys.stderr.flush()


QUIET = False


class WsConn:
    """RFC 6455 服务端连接：负责握手后的帧编解码。"""

    def __init__(self, sock, addr, max_payload=MAX_FRAME_PAYLOAD):
        self.sock = sock
        self.addr = addr
        self.max_payload = max_payload
        self.buf = bytearray()
        self.send_lock = threading.Lock()
        self.closed = False
        self.frag_opcode = None
        self.frag = bytearray()
        self.role = None
        self.client_id = None
        self.room = None
        self.name = ""

    def _recv_some(self):
        try:
            data = self.sock.recv(65536)
        except socket.timeout:
            raise ProtocolError("idle timeout")
        except (OSError, ssl.SSLError):
            return b""
        if data:
            self.buf.extend(data)
        return data

    def read_exact(self, n):
        while len(self.buf) < n:
            if not self._recv_some():
                raise ProtocolError("connection closed")
        out = bytes(self.buf[:n])
        del self.buf[:n]
        return out

    def read_http_request(self):
        while b"\r\n\r\n" not in self.buf:
            if len(self.buf) > MAX_HTTP_HEADER:
                raise ProtocolError("http header too large")
            if not self._recv_some():
                raise ProtocolError("connection closed")
        idx = self.buf.index(b"\r\n\r\n")
        head = bytes(self.buf[:idx]).decode("utf-8", errors="replace")
        del self.buf[:idx + 4]
        lines = head.split("\r\n")
        if not lines:
            raise ProtocolError("empty request")
        parts = lines[0].split(" ")
        if len(parts) < 2:
            raise ProtocolError("bad request line")
        method, path = parts[0], parts[1]
        headers = {}
        for line in lines[1:]:
            if ":" in line:
                k, v = line.split(":", 1)
                headers[k.strip().lower()] = v.strip()
        return method, path, headers

    def send_raw(self, data):
        with self.send_lock:
            if self.closed:
                return False
            try:
                self.sock.sendall(data)
                return True
            except (OSError, ssl.SSLError):
                self.closed = True
                return False

    def send_text(self, text):
        payload = text.encode("utf-8")
        return self.send_frame(0x1, payload)

    def send_binary(self, payload):
        return self.send_frame(0x2, payload)

    def send_json(self, obj):
        return self.send_text(json.dumps(obj, ensure_ascii=False))

    def send_frame(self, opcode, payload):
        header = bytearray()
        header.append(0x80 | (opcode & 0x0F))
        n = len(payload)
        if n < 126:
            header.append(n)
        elif n < 65536:
            header.append(126)
            header.extend(struct.pack(">H", n))
        else:
            header.append(127)
            header.extend(struct.pack(">Q", n))
        header.extend(payload)
        return self.send_raw(bytes(header))

    def send_close(self, code=1000, reason=""):
        if self.closed:
            return
        body = struct.pack(">H", code) + truncate_utf8_bytes(reason, 123)
        self.send_frame(0x8, body)
        with self.send_lock:
            self.closed = True
            try:
                self.sock.shutdown(socket.SHUT_RDWR)
            except OSError:
                pass
            try:
                self.sock.close()
            except OSError:
                pass

    def recv_packet(self):
        """读取一条完整消息，返回 (kind, data)：kind 为 'text' 或 'binary'；
        连接关闭时返回 (None, None)。"""
        while True:
            b1, b2 = self.read_exact(2)
            fin = bool(b1 & 0x80)
            opcode = b1 & 0x0F
            masked = bool(b2 & 0x80)
            length = b2 & 0x7F
            if length == 126:
                length = struct.unpack(">H", self.read_exact(2))[0]
            elif length == 127:
                length = struct.unpack(">Q", self.read_exact(8))[0]
            if length > self.max_payload:
                raise ProtocolError("frame too large")
            if not masked:
                raise ProtocolError("client frame not masked")
            mask = self.read_exact(4)
            payload = bytearray(self.read_exact(length))
            for i in range(length):
                payload[i] ^= mask[i & 3]
            if opcode == 0x8:  # close
                code = 1000
                if len(payload) >= 2:
                    code = struct.unpack(">H", payload[:2])[0]
                # 不记录关闭原因内容，避免用户文本进入日志
                log("close frame from %s: code=%d" % (self.client_id or self.addr, code))
                self.send_close(1000)
                return None, None
            if opcode == 0x9:  # ping
                self.send_frame(0xA, bytes(payload))
                continue
            if opcode == 0xA:  # pong
                continue
            if opcode in (0x1, 0x2):
                if self.frag_opcode is not None:
                    raise ProtocolError("new message during fragmented message")
                if fin:
                    if opcode == 0x2:
                        return "binary", bytes(payload)
                    try:
                        return "text", bytes(payload).decode("utf-8")
                    except UnicodeDecodeError:
                        raise ProtocolError("invalid utf-8 text frame")
                self.frag_opcode = opcode
                self.frag = bytearray(payload)
                continue
            if opcode == 0x0:
                if self.frag_opcode is None:
                    raise ProtocolError("unexpected continuation frame")
                self.frag.extend(payload)
                if len(self.frag) > self.max_payload:
                    raise ProtocolError("message too large")
                if fin:
                    op = self.frag_opcode
                    data = bytes(self.frag)
                    self.frag_opcode = None
                    self.frag = bytearray()
                    if op == 0x2:
                        return "binary", data
                    try:
                        return "text", data.decode("utf-8")
                    except UnicodeDecodeError:
                        raise ProtocolError("invalid utf-8 text frame")
                continue
            raise ProtocolError("unsupported opcode %d" % opcode)


class Client:
    def __init__(self, conn, conn_id):
        self.conn = conn
        self.conn_id = conn_id
        self.role = None
        self.client_id = None
        self.classroom_id = None
        self.room = None
        self.name = ""
        self.audio_token = None
        self.audio_addr = None


class Room:
    def __init__(self, code, teacher):
        self.code = code
        self.teacher = teacher
        self.students = {}
        self.next_student = 0


class Hub:
    def __init__(self, max_students, max_msg_bytes=MAX_FRAME_PAYLOAD,
                 max_conn_per_ip=30, max_rooms_per_ip=10,
                 room_create_limit=20, room_create_window=60,
                 max_rooms=1000, audio_port=0):
        self.max_students = max_students
        self.max_msg_bytes = max_msg_bytes
        self.max_conn_per_ip = max_conn_per_ip
        self.max_rooms_per_ip = max_rooms_per_ip
        self.room_create_limit = room_create_limit
        self.room_create_window = max(1, room_create_window)
        self.max_rooms = max_rooms
        self.audio_port = max(0, audio_port)
        self.audio_sock = None
        self.lock = threading.RLock()
        self.rooms = {}
        self.ip_conns = {}
        self.ip_rooms = {}
        self.room_create_history = {}
        self.audio_tokens = {}

    def room_count(self):
        with self.lock:
            return len(self.rooms)

    def stats(self):
        """匿名聚合指标（不包含房间码/昵称/消息内容），供 /health 监控使用。"""
        with self.lock:
            return {
                "status": "ok",
                "rooms": len(self.rooms),
                "students": sum(len(r.students) for r in self.rooms.values()),
                "connections": sum(self.ip_conns.values()),
            }

    def acquire_ip_conn(self, ip):
        with self.lock:
            n = self.ip_conns.get(ip, 0)
            if self.max_conn_per_ip > 0 and n >= self.max_conn_per_ip:
                return False
            self.ip_conns[ip] = n + 1
            return True

    def release_ip_conn(self, ip):
        with self.lock:
            n = self.ip_conns.get(ip, 0) - 1
            if n > 0:
                self.ip_conns[ip] = n
            else:
                self.ip_conns.pop(ip, None)

    def _prune_room_history(self, ip, now):
        cutoff = now - self.room_create_window
        hist = [t for t in self.room_create_history.get(ip, []) if now - t < cutoff]
        if hist:
            self.room_create_history[ip] = hist
        else:
            self.room_create_history.pop(ip, None)
        return hist

    def _sanitize_classroom_id(self, raw, fallback):
        if isinstance(raw, str):
            s = raw.strip()
            if 0 < len(s) <= AUDIO_SPEAKER_BYTES and all(0x20 <= ord(ch) < 127 for ch in s):
                return s
        return fallback

    def _issue_audio_token(self, client):
        token = secrets.token_hex(8)
        while token in self.audio_tokens:
            token = secrets.token_hex(8)
        client.audio_token = token
        client.audio_addr = None
        self.audio_tokens[token] = client
        return token

    def _unregister_audio(self, client):
        if client.audio_token:
            if self.audio_tokens.get(client.audio_token) is client:
                self.audio_tokens.pop(client.audio_token, None)
            client.audio_token = None
        client.audio_addr = None

    def _audio_ok_fields(self, client):
        token = self._issue_audio_token(client)
        return {
            "audio_token": token,
            "audio_port": self.audio_port,
            "audio_codec": "opus,pcmu",
        }

    def join(self, client, role, room_raw, name, classroom_id_raw=""):
        room_code = str(room_raw or "").strip().upper()
        if not ROOM_RE.match(room_code):
            return None, "invalid room code"
        if name is None:
            name = ""
        if not isinstance(name, str):
            return None, "invalid name"
        name = name.strip()
        if len(name) > MAX_NAME_CHARS:
            return None, "name too long"
        ip = addr_ip(client.conn.addr)
        if role == "teacher":
            with self.lock:
                if room_code in self.rooms:
                    return None, "room already exists"
                if self.max_rooms > 0 and len(self.rooms) >= self.max_rooms:
                    return None, "relay is full"
                if self.max_rooms_per_ip > 0 and self.ip_rooms.get(ip, 0) >= self.max_rooms_per_ip:
                    return None, "too many rooms from this address"
                if self.room_create_limit > 0:
                    now = time.time()
                    hist = self._prune_room_history(ip, now)
                    if len(hist) >= self.room_create_limit:
                        return None, "room creation rate limited"
                    hist.append(now)
                    self.room_create_history[ip] = hist
                    # 防止大量一次性 IP 让历史表无限增长
                    if len(self.room_create_history) > 4096:
                        for other in list(self.room_create_history.keys()):
                            if other != ip:
                                self._prune_room_history(other, now)
                client.role = "teacher"
                client.client_id = "teacher"
                client.classroom_id = "teacher"
                client.room = room_code
                client.name = name
                room = Room(room_code, client)
                self.rooms[room_code] = room
                self.ip_rooms[ip] = self.ip_rooms.get(ip, 0) + 1
                log("room %s created by %s" % (room_code, ip))
                ok = {
                    "type": "relay_ok",
                    "role": "teacher",
                    "room": room_code,
                    "client_id": "teacher",
                }
                ok.update(self._audio_ok_fields(client))
                return ok, None
        elif role == "student":
            with self.lock:
                room = self.rooms.get(room_code)
                if room is None:
                    return None, "room not found"
                if len(room.students) >= self.max_students:
                    return None, "classroom is full"
                room.next_student += 1
                sid = "s%d" % room.next_student
                while sid in room.students:
                    room.next_student += 1
                    sid = "s%d" % room.next_student
                client.role = "student"
                client.client_id = sid
                client.classroom_id = self._sanitize_classroom_id(classroom_id_raw, sid)
                client.room = room_code
                client.name = name
                room.students[sid] = client
                teacher = room.teacher
                log("student %s joined room %s" % (sid, room_code))
            teacher.conn.send_json({"type": "relay_joined", "from": sid})
            ok = {
                "type": "relay_ok",
                "role": "student",
                "room": room_code,
                "client_id": sid,
            }
            with self.lock:
                ok.update(self._audio_ok_fields(client))
            return ok, None
        else:
            return None, "invalid role"

    def from_student(self, client, msg):
        with self.lock:
            room = self.rooms.get(client.room)
            if room is None:
                return None
            teacher = room.teacher
        teacher.conn.send_json({
            "type": "relay_msg",
            "from": client.client_id,
            "payload": msg,
        })

    def from_teacher(self, client, msg):
        mtype = msg.get("type") if isinstance(msg, dict) else None
        if mtype == "relay_to":
            to = msg.get("to")
            payload = msg.get("payload")
            if not isinstance(to, str) or payload is None:
                client.conn.send_json({"type": "relay_error", "message": "relay_to requires to and payload"})
                return
            with self.lock:
                room = self.rooms.get(client.room)
                target = room.students.get(to) if room else None
            if target is not None:
                target.conn.send_json(payload)
        elif mtype == "relay_broadcast":
            payload = msg.get("payload")
            if payload is None:
                return
            with self.lock:
                room = self.rooms.get(client.room)
                targets = list(room.students.values()) if room else []
            for target in targets:
                target.conn.send_json(payload)
        elif mtype == "relay_close":
            to = msg.get("to")
            reason = str(msg.get("reason") or "closed")[:200]
            if isinstance(to, str):
                self.kick(client, to, reason)
        else:
            client.conn.send_json({"type": "relay_error", "message": "unknown relay command"})

    def kick(self, teacher_client, target_id, reason):
        with self.lock:
            room = self.rooms.get(teacher_client.room)
            if room is None:
                return
            target = room.students.pop(target_id, None)
            if target is not None:
                self._unregister_audio(target)
            teacher = room.teacher
        if target is not None:
            # 不记录 reason 文本，避免教师端任意文本进入日志
            log("student %s kicked from room %s" % (target_id, teacher_client.room))
            target.conn.send_json({"type": "relay_closed", "message": reason})
            target.conn.send_close(1000, reason[:120])
            teacher.conn.send_json({"type": "relay_left", "from": target_id})

    def leave(self, client):
        if client.role is None:
            return
        students_to_close = []
        with self.lock:
            room = self.rooms.get(client.room)
            if room is None:
                return
            if client.role == "teacher":
                del self.rooms[client.room]
                students_to_close = list(room.students.values())
                room.students.clear()
                self._unregister_audio(client)
                for s in students_to_close:
                    self._unregister_audio(s)
                ip = addr_ip(client.conn.addr)
                n = self.ip_rooms.get(ip, 0) - 1
                if n > 0:
                    self.ip_rooms[ip] = n
                else:
                    self.ip_rooms.pop(ip, None)
                log("room %s closed (teacher left)" % client.room)
            elif client.role == "student":
                if room.students.get(client.client_id) is client:
                    del room.students[client.client_id]
                    self._unregister_audio(client)
                    log("student %s left room %s" % (client.client_id, client.room))
                    teacher = room.teacher
                    teacher.conn.send_json({"type": "relay_left", "from": client.client_id})
        for s in students_to_close:
            s.conn.send_json({"type": "relay_closed", "message": "teacher disconnected"})
            s.conn.send_close(1000, "teacher disconnected")

    def _parse_audio_packet(self, data):
        """校验音频帧固定头，返回 (flags, token, speaker_bytes) 或 None。"""
        if len(data) < AUDIO_HEADER_SIZE:
            return None
        if data[:4] != AUDIO_MAGIC or data[4] != AUDIO_VERSION:
            return None
        if data[5] not in (AUDIO_CODEC_PCMU, AUDIO_CODEC_OPUS):
            return None
        flags = data[6]
        speaker_len = data[7]
        if speaker_len < 1 or speaker_len > AUDIO_SPEAKER_BYTES:
            return None
        payload_len = len(data) - AUDIO_HEADER_SIZE
        if payload_len > AUDIO_MAX_PAYLOAD:
            return None
        if (flags & AUDIO_FLAG_HELLO) and payload_len != 0:
            return None
        raw_token = data[16:16 + AUDIO_TOKEN_BYTES].split(b"\x00", 1)[0]
        try:
            token = raw_token.decode("ascii")
        except UnicodeDecodeError:
            return None
        if not token:
            return None
        return flags, token, data[32:32 + speaker_len]

    def _strip_audio_token(self, data):
        if len(data) < AUDIO_HEADER_SIZE:
            return data
        out = bytearray(data)
        out[16:16 + AUDIO_TOKEN_BYTES] = b"\x00" * AUDIO_TOKEN_BYTES
        return bytes(out)

    def handle_audio_packet(self, data, addr):
        """校验 UDP 音频帧（token + 说话者 id），回显 hello 并在同一房间内转发。"""
        if self.audio_port <= 0:
            return
        parsed = self._parse_audio_packet(data)
        if parsed is None:
            return
        flags, token, speaker_raw = parsed
        try:
            speaker = speaker_raw.decode("utf-8", errors="strict")
        except UnicodeDecodeError:
            return
        targets = []
        echo = False
        with self.lock:
            client = self.audio_tokens.get(token)
            if client is None or client.room is None or client.role is None:
                return
            if client.conn.closed:
                return
            if speaker != client.classroom_id:
                return
            if client.audio_addr is None:
                client.audio_addr = addr
            elif client.audio_addr != addr:
                return
            if flags & AUDIO_FLAG_HELLO:
                echo = True
            else:
                room = self.rooms.get(client.room)
                if room is None:
                    return
                for other in [room.teacher] + list(room.students.values()):
                    if other is client:
                        continue
                    if other.audio_token and other.audio_addr is not None:
                        targets.append(other.audio_addr)
            sock = self.audio_sock
        if sock is None:
            return
        if echo:
            # 仅回显给发送者用于确认 UDP 路径可用；token 原样返回给持有者
            try:
                sock.sendto(data, addr)
            except OSError:
                pass
            return
        forwarded = self._strip_audio_token(data)
        for target in targets:
            try:
                sock.sendto(forwarded, target)
            except OSError:
                pass

    def handle_audio_ws(self, client, data):
        """WSS 二进制音频帧：要求帧 token 属于当前连接，清零 token 后转发给同房间其他成员。"""
        parsed = self._parse_audio_packet(data)
        if parsed is None:
            return
        flags, token, speaker_raw = parsed
        try:
            speaker = speaker_raw.decode("utf-8", errors="strict")
        except UnicodeDecodeError:
            return
        if flags & AUDIO_FLAG_HELLO:
            return
        with self.lock:
            if client.audio_token is None or token != client.audio_token:
                return
            if client.room is None or client.role is None:
                return
            if speaker != client.classroom_id:
                return
            room = self.rooms.get(client.room)
            if room is None:
                return
            targets = []
            for other in [room.teacher] + list(room.students.values()):
                if other is client:
                    continue
                if not other.conn.closed:
                    targets.append(other.conn)
        forwarded = self._strip_audio_token(data)
        for conn in targets:
            conn.send_binary(forwarded)


def audio_loop(hub, sock):
    while True:
        try:
            data, addr = sock.recvfrom(4096)
        except OSError:
            break
        try:
            hub.handle_audio_packet(data, addr)
        except Exception as exc:
            log("audio error: %s" % exc)


def handle_http_non_ws(conn, method, path, hub):
    body = json.dumps(hub.stats()).encode("utf-8")
    if path.startswith("/health"):
        status = "200 OK"
        ctype = "application/json"
    else:
        status = "426 Upgrade Required"
        body = b"WebSocket endpoint\n"
        ctype = "text/plain"
    headers = (
        "HTTP/1.1 %s\r\n"
        "Content-Type: %s\r\n"
        "Content-Length: %d\r\n"
        "Connection: close\r\n\r\n"
    ) % (status, ctype, len(body))
    try:
        conn.sock.sendall(headers.encode("ascii") + body)
    except OSError:
        pass


def handle_connection(raw_sock, addr, hub, ssl_context, idle_timeout):
    conn = None
    client = None
    try:
        if idle_timeout > 0:
            raw_sock.settimeout(idle_timeout)
        sock = raw_sock
        if ssl_context is not None:
            sock = ssl_context.wrap_socket(raw_sock, server_side=True)
        conn = WsConn(sock, addr, max_payload=hub.max_msg_bytes)
        method, path, headers = conn.read_http_request()
        upgrade = headers.get("upgrade", "").lower()
        if upgrade != "websocket":
            handle_http_non_ws(conn, method, path, hub)
            return
        key = headers.get("sec-websocket-key")
        if not key:
            raise ProtocolError("missing Sec-WebSocket-Key")
        version = headers.get("sec-websocket-version", "")
        if version != "13":
            raise ProtocolError("unsupported websocket version")
        accept = base64.b64encode(
            hashlib.sha1((key + WS_GUID).encode("ascii")).digest()
        ).decode("ascii")
        resp = (
            "HTTP/1.1 101 Switching Protocols\r\n"
            "Upgrade: websocket\r\n"
            "Connection: Upgrade\r\n"
            "Sec-WebSocket-Accept: %s\r\n\r\n" % accept
        )
        conn.sock.sendall(resp.encode("ascii"))
        client = Client(conn, "c%d" % id(conn))
        # 首条消息必须是 relay_join 文本 JSON
        first_kind, first = conn.recv_packet()
        if first is None:
            return
        if first_kind != "text":
            conn.send_json({"type": "relay_error", "message": "first message must be relay_join"})
            return
        try:
            join_msg = json.loads(first)
        except Exception:
            join_msg = None
        if not isinstance(join_msg, dict) or join_msg.get("type") != "relay_join":
            conn.send_json({"type": "relay_error", "message": "first message must be relay_join"})
            return
        ok_msg, err = hub.join(
            client,
            str(join_msg.get("role", "")),
            join_msg.get("room", ""),
            join_msg.get("name", ""),
            join_msg.get("student_id", ""),
        )
        if err is not None:
            conn.send_json({"type": "relay_error", "message": err})
            return
        conn.send_json(ok_msg)
        while True:
            kind, data = conn.recv_packet()
            if data is None:
                break
            if kind == "binary":
                hub.handle_audio_ws(client, data)
                continue
            text = data
            try:
                msg = json.loads(text)
            except Exception:
                conn.send_json({"type": "relay_error", "message": "invalid json"})
                continue
            if not isinstance(msg, dict):
                conn.send_json({"type": "relay_error", "message": "message must be an object"})
                continue
            if client.role == "student":
                hub.from_student(client, msg)
            elif client.role == "teacher":
                hub.from_teacher(client, msg)
    except ProtocolError as exc:
        log("protocol error from %s: %s" % (addr, exc))
        if conn is not None and not conn.closed:
            try:
                conn.send_close(1002, str(exc)[:120])
            except Exception:
                pass
    except Exception as exc:
        log("connection error from %s: %s" % (addr, exc))
    finally:
        if client is not None:
            try:
                hub.leave(client)
            except Exception as exc:
                log("leave error: %s" % exc)
        if conn is not None and not conn.closed:
            try:
                conn.send_close(1000)
            except Exception:
                pass
        else:
            try:
                raw_sock.close()
            except OSError:
                pass


def run_connection(raw_sock, addr, hub, ssl_context, idle_timeout):
    try:
        handle_connection(raw_sock, addr, hub, ssl_context, idle_timeout)
    finally:
        hub.release_ip_conn(addr_ip(addr))


def main():
    global QUIET
    parser = argparse.ArgumentParser(description="Learning A Book classroom WebSocket relay")
    parser.add_argument("--host", default="0.0.0.0")
    parser.add_argument("--port", type=int, default=8766)
    parser.add_argument("--cert", default="", help="TLS certificate PEM (enables wss://)")
    parser.add_argument("--key", default="", help="TLS private key PEM")
    parser.add_argument("--max-students", type=int, default=100)
    parser.add_argument("--audio-port", type=int, default=0,
                        help="enable classroom voice UDP relay on this port (0 = disabled, e.g. 8767)")
    parser.add_argument("--audio-host", default="0.0.0.0",
                        help="UDP bind address for classroom voice (default 0.0.0.0)")
    parser.add_argument("--max-conn-per-ip", type=int, default=30,
                        help="max concurrent connections per IP address (0 = unlimited)")
    parser.add_argument("--max-rooms-per-ip", type=int, default=10,
                        help="max concurrent classrooms created per IP address (0 = unlimited)")
    parser.add_argument("--room-create-limit", type=int, default=20,
                        help="max classrooms created per IP within the window (0 = unlimited)")
    parser.add_argument("--room-create-window", type=int, default=60,
                        help="window in seconds for --room-create-limit")
    parser.add_argument("--max-rooms", type=int, default=1000,
                        help="max concurrent classrooms on this relay (0 = unlimited)")
    parser.add_argument("--max-msg-bytes", type=int, default=1024 * 1024,
                        help="max WebSocket message/frame bytes (default 1 MiB)")
    parser.add_argument("--idle-timeout", type=int, default=120,
                        help="close idle connections after this many seconds (0 = disabled)")
    parser.add_argument("--quiet", action="store_true")
    parser.add_argument("--pid-file", default="", help="write the relay process id to this file")
    args = parser.parse_args()
    QUIET = args.quiet
    if args.pid_file:
        try:
            with open(args.pid_file, "w", encoding="utf-8") as fh:
                fh.write(str(os.getpid()))
        except OSError as exc:
            sys.stderr.write("cannot write pid file: %s\n" % exc)
    ssl_context = None
    if args.cert or args.key:
        if not (args.cert and args.key):
            parser.error("--cert and --key must be provided together")
        ssl_context = ssl.SSLContext(ssl.PROTOCOL_TLS_SERVER)
        ssl_context.load_cert_chain(args.cert, args.key)
    audio_port = max(0, args.audio_port)
    if audio_port > 65535:
        parser.error("--audio-port must be 0..65535")
    hub = Hub(
        max(1, args.max_students),
        max_msg_bytes=max(1024, args.max_msg_bytes),
        max_conn_per_ip=max(0, args.max_conn_per_ip),
        max_rooms_per_ip=max(0, args.max_rooms_per_ip),
        room_create_limit=max(0, args.room_create_limit),
        room_create_window=max(1, args.room_create_window),
        max_rooms=max(0, args.max_rooms),
        audio_port=audio_port,
    )
    audio_sock = None
    if audio_port > 0:
        audio_sock = socket.socket(socket.AF_INET, socket.SOCK_DGRAM)
        audio_sock.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
        try:
            audio_sock.bind((args.audio_host, audio_port))
        except OSError as exc:
            sys.stderr.write("cannot bind audio UDP port %d: %s\n" % (audio_port, exc))
            audio_sock.close()
            sys.exit(2)
        hub.audio_port = audio_sock.getsockname()[1]
        hub.audio_sock = audio_sock
        threading.Thread(target=audio_loop, args=(hub, audio_sock), daemon=True).start()
    idle_timeout = max(0, args.idle_timeout)
    srv = socket.socket(socket.AF_INET, socket.SOCK_STREAM)
    srv.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
    srv.bind((args.host, args.port))
    srv.listen(64)
    port = srv.getsockname()[1]
    scheme = "wss" if ssl_context is not None else "ws"
    display_host = args.host if args.host not in ("0.0.0.0", "::") else "127.0.0.1"
    if audio_sock is not None:
        print("classroom relay listening on %s://%s:%d/ws (health: /health, audio: udp %s:%d)" % (
            scheme, display_host, port, args.audio_host, audio_sock.getsockname()[1]), flush=True)
    else:
        print("classroom relay listening on %s://%s:%d/ws (health: /health)" % (
            scheme, display_host, port), flush=True)
    try:
        while True:
            try:
                raw_sock, addr = srv.accept()
            except OSError:
                break
            ip = addr_ip(addr)
            if not hub.acquire_ip_conn(ip):
                log("connection limit reached for %s" % ip)
                try:
                    raw_sock.close()
                except OSError:
                    pass
                continue
            raw_sock.setsockopt(socket.IPPROTO_TCP, socket.TCP_NODELAY, 1)
            t = threading.Thread(
                target=run_connection,
                args=(raw_sock, addr, hub, ssl_context, idle_timeout),
                daemon=True,
            )
            t.start()
    except KeyboardInterrupt:
        pass
    finally:
        try:
            srv.close()
        except OSError:
            pass
        if audio_sock is not None:
            try:
                audio_sock.close()
            except OSError:
                pass


if __name__ == "__main__":
    main()
