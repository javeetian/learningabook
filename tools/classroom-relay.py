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
"""

import argparse
import base64
import hashlib
import json
import os
import re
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


class ProtocolError(Exception):
    pass


def log(msg):
    if not QUIET:
        sys.stderr.write("[relay] %s\n" % msg)
        sys.stderr.flush()


QUIET = False


class WsConn:
    """RFC 6455 服务端连接：负责握手后的帧编解码。"""

    def __init__(self, sock, addr):
        self.sock = sock
        self.addr = addr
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
        body = struct.pack(">H", code) + reason.encode("utf-8")[:123]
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

    def recv_message(self):
        """读取一条完整的文本消息，返回字符串；连接关闭时返回 None。"""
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
            if length > MAX_FRAME_PAYLOAD:
                raise ProtocolError("frame too large")
            if not masked:
                raise ProtocolError("client frame not masked")
            mask = self.read_exact(4)
            payload = bytearray(self.read_exact(length))
            for i in range(length):
                payload[i] ^= mask[i & 3]
            if opcode == 0x8:  # close
                code = 1000
                reason = ""
                if len(payload) >= 2:
                    code = struct.unpack(">H", payload[:2])[0]
                    reason = bytes(payload[2:]).decode("utf-8", errors="replace")
                log("close frame from %s: %d %s" % (self.client_id or self.addr, code, reason))
                self.send_close(1000)
                return None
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
                        raise ProtocolError("binary frames not supported")
                    return bytes(payload).decode("utf-8")
                self.frag_opcode = opcode
                self.frag = bytearray(payload)
                continue
            if opcode == 0x0:
                if self.frag_opcode is None:
                    raise ProtocolError("unexpected continuation frame")
                self.frag.extend(payload)
                if len(self.frag) > MAX_FRAME_PAYLOAD:
                    raise ProtocolError("message too large")
                if fin:
                    if self.frag_opcode == 0x2:
                        raise ProtocolError("binary frames not supported")
                    msg = bytes(self.frag).decode("utf-8")
                    self.frag_opcode = None
                    self.frag = bytearray()
                    return msg
                continue
            raise ProtocolError("unsupported opcode %d" % opcode)


class Client:
    def __init__(self, conn, conn_id):
        self.conn = conn
        self.conn_id = conn_id
        self.role = None
        self.client_id = None
        self.room = None
        self.name = ""


class Room:
    def __init__(self, code, teacher):
        self.code = code
        self.teacher = teacher
        self.students = {}
        self.next_student = 0


class Hub:
    def __init__(self, max_students):
        self.max_students = max_students
        self.lock = threading.RLock()
        self.rooms = {}

    def room_count(self):
        with self.lock:
            return len(self.rooms)

    def join(self, client, role, room_raw, name):
        room_code = str(room_raw or "").strip().upper()
        if not ROOM_RE.match(room_code):
            return None, "invalid room code"
        if role == "teacher":
            with self.lock:
                if room_code in self.rooms:
                    return None, "room already exists"
                client.role = "teacher"
                client.client_id = "teacher"
                client.room = room_code
                client.name = str(name or "")
                room = Room(room_code, client)
                self.rooms[room_code] = room
                log("room %s created by %s" % (room_code, client.conn.addr))
                return {
                    "type": "relay_ok",
                    "role": "teacher",
                    "room": room_code,
                    "client_id": "teacher",
                }, None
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
                client.room = room_code
                client.name = str(name or "")
                room.students[sid] = client
                teacher = room.teacher
                log("student %s joined room %s" % (sid, room_code))
            teacher.conn.send_json({"type": "relay_joined", "from": sid})
            return {
                "type": "relay_ok",
                "role": "student",
                "room": room_code,
                "client_id": sid,
            }, None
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
            reason = str(msg.get("reason") or "closed")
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
            teacher = room.teacher
        if target is not None:
            log("student %s kicked from room %s: %s" % (target_id, teacher_client.room, reason))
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
                log("room %s closed (teacher left)" % client.room)
            elif client.role == "student":
                if room.students.get(client.client_id) is client:
                    del room.students[client.client_id]
                    log("student %s left room %s" % (client.client_id, client.room))
                    teacher = room.teacher
                    teacher.conn.send_json({"type": "relay_left", "from": client.client_id})
        for s in students_to_close:
            s.conn.send_json({"type": "relay_closed", "message": "teacher disconnected"})
            s.conn.send_close(1000, "teacher disconnected")


def handle_http_non_ws(conn, method, path, hub):
    body = json.dumps({"status": "ok", "rooms": hub.room_count()}).encode("utf-8")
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


def handle_connection(raw_sock, addr, hub, ssl_context):
    conn = None
    client = None
    try:
        sock = raw_sock
        if ssl_context is not None:
            sock = ssl_context.wrap_socket(raw_sock, server_side=True)
        conn = WsConn(sock, addr)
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
        # 首条消息必须是 relay_join
        first = conn.recv_message()
        if first is None:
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
        )
        if err is not None:
            conn.send_json({"type": "relay_error", "message": err})
            return
        conn.send_json(ok_msg)
        while True:
            text = conn.recv_message()
            if text is None:
                break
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


def main():
    global QUIET
    parser = argparse.ArgumentParser(description="Learning A Book classroom WebSocket relay")
    parser.add_argument("--host", default="0.0.0.0")
    parser.add_argument("--port", type=int, default=8766)
    parser.add_argument("--cert", default="", help="TLS certificate PEM (enables wss://)")
    parser.add_argument("--key", default="", help="TLS private key PEM")
    parser.add_argument("--max-students", type=int, default=100)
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
    hub = Hub(max(1, args.max_students))
    srv = socket.socket(socket.AF_INET, socket.SOCK_STREAM)
    srv.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
    srv.bind((args.host, args.port))
    srv.listen(64)
    port = srv.getsockname()[1]
    scheme = "wss" if ssl_context is not None else "ws"
    display_host = args.host if args.host not in ("0.0.0.0", "::") else "127.0.0.1"
    print("classroom relay listening on %s://%s:%d/ws (health: /health)" % (
        scheme, display_host, port), flush=True)
    try:
        while True:
            try:
                raw_sock, addr = srv.accept()
            except OSError:
                break
            raw_sock.setsockopt(socket.IPPROTO_TCP, socket.TCP_NODELAY, 1)
            t = threading.Thread(
                target=handle_connection,
                args=(raw_sock, addr, hub, ssl_context),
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


if __name__ == "__main__":
    main()
