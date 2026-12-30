#!/usr/bin/env python3
"""课堂模式双窗口 UI 冒烟测试（可选；需要 pywin32 + Pillow，Windows 桌面可交互）。

覆盖：本地中继启动（超时 15 秒）→ 教师创建/学生加入 → 语音开启/申请/允许/收回/关闭 →
聊天输入与发送（校验聊天区出现文字像素）→ 举手/放下 → 投票创建/投票/结束 →
导入测验 JSON/开始/学生答题提交/教师查看统计/结束（校验结果 JSON 落盘）→
离开课堂、错误房间码拒绝与重新加入。

运行前先执行 ./tools/build-windows.sh；脚本使用 1000x900 逻辑窗口、浅色主题、
zh-CN 界面与 1.75 倍缩放换算，窗口宽度变化时会按实际宽度自动换算点击坐标。
"""
import os, sys, time, json, sqlite3, tempfile, shutil, subprocess, socket, glob
import ctypes
from ctypes import wintypes

try:
    ctypes.windll.shcore.SetProcessDpiAwareness(2)
except Exception:
    try: ctypes.windll.user32.SetProcessDPIAware()
    except Exception: pass

try:
    from PIL import ImageGrab
    import win32gui, win32con, win32process, win32api
except Exception as e:
    print(f"SKIP classroom UI smoke (pywin32/Pillow unavailable): {e}")
    sys.exit(0)

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
EXE = os.path.join(ROOT, "_build", "default", "main", "main.exe")
RELAY = os.path.join(ROOT, "tools", "classroom-relay.py")

# 关键 UI 颜色（浅色主题）
PANEL_BG = (226, 237, 250)
CHAT_BG = (220, 231, 243)
INPUT_BG = (218, 229, 241)
BTN_BG = (201, 220, 239)
ACCENT = (70, 130, 180)

def fail(msg):
    print("CLASSROOM UI SMOKE FAIL:", msg)
    sys.exit(1)

def check(cond, msg):
    if not cond:
        fail(msg)

def free_port(kind=socket.SOCK_STREAM):
    s = socket.socket(socket.AF_INET, kind)
    s.bind(("127.0.0.1", 0))
    p = s.getsockname()[1]
    s.close()
    return p

def health(port):
    import urllib.request
    with urllib.request.urlopen(f"http://127.0.0.1:{port}/health", timeout=3) as r:
        return json.loads(r.read().decode())

def wait_until(pred, timeout=8.0, step=0.1):
    t0 = time.time()
    while time.time() - t0 < timeout:
        if pred():
            return True
        time.sleep(step)
    return False

def find_windows(pid):
    found = []
    def cb(h, _):
        if win32gui.IsWindowVisible(h):
            _, wp = win32process.GetWindowThreadProcessId(h)
            if wp == pid and win32gui.GetWindowText(h):
                found.append(h)
    win32gui.EnumWindows(cb, None)
    return found

def wait_window(pid, timeout=20.0):
    t0 = time.time()
    while time.time() - t0 < timeout:
        ws = find_windows(pid)
        if ws:
            return ws[0]
        time.sleep(0.1)
    return None

def launch(data, args_extra=()):
    env = os.environ.copy()
    env["EBOOK_READER_DATA"] = data
    log = open(os.path.join(data, "ui_smoke.log"), "a", encoding="utf-8", errors="replace")
    p = subprocess.Popen([EXE] + list(args_extra), cwd=ROOT, env=env, stdout=log, stderr=log)
    w = wait_window(p.pid)
    if w is None:
        fail("window did not appear")
    return p, w, log

def close(p, w):
    if p.poll() is None:
        try: win32gui.PostMessage(w, win32con.WM_CLOSE, 0, 0)
        except Exception: pass
    try: p.wait(timeout=6)
    except Exception: p.kill()
    time.sleep(0.3)

def rect(w):
    return win32gui.GetWindowRect(w)

def focus(w):
    r = rect(w)
    try: win32gui.ShowWindow(w, win32con.SW_RESTORE)
    except Exception: pass
    win32gui.SetWindowPos(w, win32con.HWND_TOPMOST, r[0], r[1], 0, 0,
                          win32con.SWP_NOSIZE | win32con.SWP_SHOWWINDOW)
    try: win32gui.SetForegroundWindow(w)
    except Exception: pass
    time.sleep(0.25)

def click_px(w, x, y, delay=0.07):
    """相对窗口左上角的物理像素点击（截图像素坐标与之一致）。"""
    focus(w)
    r = rect(w)
    win32api.SetCursorPos((r[0] + int(x), r[1] + int(y)))
    time.sleep(0.10)
    win32api.mouse_event(win32con.MOUSEEVENTF_MOVE, 0, 0, 0, 0)
    time.sleep(0.03)
    win32api.mouse_event(win32con.MOUSEEVENTF_LEFTDOWN, 0, 0, 0, 0)
    time.sleep(delay)
    win32api.mouse_event(win32con.MOUSEEVENTF_LEFTUP, 0, 0, 0, 0)
    time.sleep(0.12)

def key_vk(vk, ctrl=False, delay=0.05):
    def down(v): win32api.keybd_event(v, win32api.MapVirtualKey(v, 0), 0, 0)
    def up(v): win32api.keybd_event(v, win32api.MapVirtualKey(v, 0), win32con.KEYEVENTF_KEYUP, 0)
    if ctrl:
        down(win32con.VK_CONTROL); time.sleep(0.03)
    down(vk); time.sleep(delay); up(vk); time.sleep(0.03)
    if ctrl:
        up(win32con.VK_CONTROL); time.sleep(0.03)

class KEYBDINPUT(ctypes.Structure):
    _fields_ = [("wVk", ctypes.c_ushort), ("wScan", ctypes.c_ushort),
                ("dwFlags", ctypes.c_ulong), ("time", ctypes.c_ulong),
                ("dwExtraInfo", ctypes.POINTER(ctypes.c_ulong))]
class MOUSEINPUT(ctypes.Structure):
    _fields_ = [("dx", ctypes.c_long), ("dy", ctypes.c_long),
                ("mouseData", ctypes.c_ulong), ("dwFlags", ctypes.c_ulong),
                ("time", ctypes.c_ulong), ("dwExtraInfo", ctypes.POINTER(ctypes.c_ulong))]
class HARDWAREINPUT(ctypes.Structure):
    _fields_ = [("uMsg", ctypes.c_ulong), ("wParamL", ctypes.c_ushort), ("wParamH", ctypes.c_ushort)]
class _INPUTunion(ctypes.Union):
    _fields_ = [("ki", KEYBDINPUT), ("mi", MOUSEINPUT), ("hi", HARDWAREINPUT)]
class INPUT(ctypes.Structure):
    _fields_ = [("type", ctypes.c_ulong), ("u", _INPUTunion)]

def type_text(s):
    for ch in s:
        for flags in (0x0004, 0x0004 | 0x0002):
            i = INPUT(type=1)
            i.u.ki = KEYBDINPUT(0, ord(ch), flags, 0, None)
            if ctypes.windll.user32.SendInput(1, ctypes.byref(i), ctypes.sizeof(INPUT)) != 1:
                fail("SendInput failed")
            time.sleep(0.012)
        time.sleep(0.012)
    time.sleep(0.12)

def shot(w):
    r = rect(w)
    return ImageGrab.grab(bbox=r)

def is_primary(c):
    r, g, b = c
    return abs(r - ACCENT[0]) <= 12 and abs(g - ACCENT[1]) <= 12 and abs(b - ACCENT[2]) <= 12

def is_btn(c):
    r, g, b = c
    return (abs(r - BTN_BG[0]) <= 8 and abs(g - BTN_BG[1]) <= 8 and abs(b - BTN_BG[2]) <= 8) or is_primary(c)

def panel_components(im, y_limit=None):
    """识别右侧课堂面板中的按钮矩形（返回 (cx,cy,x0,y0,x1,y1)）。"""
    px = im.load()
    w, h = im.size
    if y_limit is None:
        y_limit = min(h, int(h * 0.78))
    mask = set()
    for y in range(150, y_limit):
        for x in range(int(w * 0.76), w):
            if is_btn(px[x, y]):
                mask.add((x, y))
    comps = []
    seen = set()
    for p in list(mask):
        if p in seen:
            continue
        stack = [p]; seen.add(p); xs = []; ys = []
        while stack:
            x, y = stack.pop(); xs.append(x); ys.append(y)
            for dx in range(-2, 3):
                for dy in range(-2, 3):
                    q = (x + dx, y + dy)
                    if q in mask and q not in seen:
                        seen.add(q); stack.append(q)
        x0, y0, x1, y1 = min(xs), min(ys), max(xs), max(ys)
        if x1 - x0 >= 45 and y1 - y0 >= 16:
            comps.append(((x0 + x1) // 2, (y0 + y1) // 2, x0, y0, x1, y1))
    comps.sort(key=lambda c: (c[1], c[0]))
    return comps

def primary_centers(im, x_max=None, y_max=None):
    px = im.load()
    w, h = im.size
    if x_max is None: x_max = w
    if y_max is None: y_max = h
    mask = set()
    for y in range(0, min(h, y_max)):
        for x in range(0, min(w, x_max)):
            if is_primary(px[x, y]):
                mask.add((x, y))
    comps = []
    seen = set()
    for p in list(mask):
        if p in seen:
            continue
        stack = [p]; seen.add(p); xs = []; ys = []
        while stack:
            x, y = stack.pop(); xs.append(x); ys.append(y)
            for dx in range(-2, 3):
                for dy in range(-2, 3):
                    q = (x + dx, y + dy)
                    if q in mask and q not in seen:
                        seen.add(q); stack.append(q)
        x0, y0, x1, y1 = min(xs), min(ys), max(xs), max(ys)
        if x1 - x0 >= 45 and y1 - y0 >= 16:
            comps.append(((x0 + x1) // 2, (y0 + y1) // 2))
    comps.sort(key=lambda c: (c[1], c[0]))
    return comps

def panel_buttons(w):
    im = shot(w)
    return im, panel_components(im)

def click_panel_btn(w, idx, desc, wait=0.8):
    im, comps = panel_buttons(w)
    check(idx < len(comps), f"{desc} button not found (have {len(comps)})")
    click_px(w, comps[idx][0], comps[idx][1])
    time.sleep(wait)

def teacher_primary_button(w):
    im = shot(w)
    prims = [c for c in primary_centers(im, x_max=im.size[0], y_max=int(im.size[1] * 0.78))
             if c[0] > im.size[0] * 0.76]
    check(prims, "teacher primary button not found")
    return prims[0]

def student_primary_buttons(w):
    im = shot(w)
    return [c for c in primary_centers(im, x_max=im.size[0], y_max=int(im.size[1] * 0.78))
            if c[0] > im.size[0] * 0.76]

def student_hand_button(w):
    im, comps = panel_buttons(w)
    for i in range(len(comps) - 1):
        if abs(comps[i][1] - comps[i + 1][1]) <= 8 and comps[i + 1][0] > comps[i][0]:
            return comps[i + 1][0], comps[i + 1][1]
    fail("student hand button not found")

def click_student_hand(w):
    x, y = student_hand_button(w)
    click_px(w, x, y)
    time.sleep(0.8)

def click_bottom_leave_button(w):
    im, comps = panel_buttons(w)
    check(comps, "leave button not found")
    b = max(comps, key=lambda c: c[1])
    click_px(w, b[0], b[1])
    time.sleep(1.0)

def scroll_student_panel_bottom(w):
    focus(w)
    r = rect(w)
    rr = rect(w)
    ww, hh = rr[2] - rr[0], rr[3] - rr[1]
    win32api.SetCursorPos((r[0] + int(ww * 0.9), r[1] + int(hh * 0.45)))
    for _ in range(12):
        win32api.mouse_event(win32con.MOUSEEVENTF_WHEEL, 0, 0, -120, 0)
        time.sleep(0.1)
    time.sleep(0.4)

def find_chat_input(im):
    """在右侧栏底部寻找聊天输入框（返回 x0,y0,x1,y1）。"""
    px = im.load()
    w, h = im.size
    rows = []
    for y in range(int(h * 0.45), h - 10):
        cnt = 0
        for x in range(int(w * 0.76), w):
            c = px[x, y]
            if abs(c[0] - INPUT_BG[0]) <= 1 and abs(c[1] - INPUT_BG[1]) <= 1 and abs(c[2] - INPUT_BG[2]) <= 1:
                cnt += 1
        if cnt > w * 0.03:
            rows.append(y)
    if not rows:
        return None
    # 取最下方连续块（聊天输入框固定在面板底部）
    groups = []
    s = p = rows[0]
    for y in rows[1:]:
        if y - p <= 2:
            p = y
        else:
            groups.append((s, p)); s = p = y
    groups.append((s, p))
    a, b = groups[-1]
    mid = (a + b) // 2
    xs = [x for x in range(int(w * 0.76), w)
          if abs(px[x, mid][0] - INPUT_BG[0]) <= 1
          and abs(px[x, mid][1] - INPUT_BG[1]) <= 1
          and abs(px[x, mid][2] - INPUT_BG[2]) <= 1]
    if not xs:
        return None
    # 输入框可能被文字切成多段，取覆盖超过 60% 的首尾范围
    xs.sort()
    return xs[0], a, xs[-1], b

def dark_pixels_in_chat(im):
    """统计聊天消息区域（输入框上方）内的深色文字像素数量。"""
    box = find_chat_input(im)
    if box is None:
        return 0
    x0, y0, x1, y1 = box
    w, h = im.size
    scale = w / 1215.0
    ya = max(0, int(y0 - 190 * scale))
    yb = max(ya + 1, int(y0 - 8 * scale))
    px = im.load()
    cnt = 0
    for y in range(ya, yb):
        for x in range(max(0, x0 - 8), min(w, x1 + 8)):
            r, g, b = px[x, y]
            if r + g + b < 420:  # 深色/强调色文字像素（浅色背景之和约 690）
                cnt += 1
    return cnt

def seed(data, updates):
    d = sqlite3.connect(os.path.join(data, "data.db"))
    for k, v in updates.items():
        d.execute("insert into settings(key,value) values(?,?) on conflict(key) do update set value=excluded.value", (k, v))
    d.execute("delete from settings where key='open_tabs'")
    for tbl in ("notes", "highlights", "bookmarks", "annotations"):
        try: d.execute(f"delete from {tbl}")
        except Exception: pass
    d.commit(); d.close()

def init_data(data):
    os.makedirs(data, exist_ok=True)
    p, w, log = launch(data)
    time.sleep(1.2)
    close(p, w); log.close()

def main():
    if not os.path.exists(EXE):
        fail("main.exe not found; run ./tools/build-windows.sh first")
    base = tempfile.mkdtemp(prefix="lab_classroom_ui_")
    teacher_data = os.path.join(base, "teacher")
    student_data = os.path.join(base, "student")
    os.makedirs(teacher_data); os.makedirs(student_data)
    book = os.path.join(base, "classroom_book.txt")
    with open(book, "w", encoding="utf-8") as f:
        lines = [f"Chapter section {i}: classroom UI smoke paragraph {i}. 课堂冒烟文本第 {i} 行。" for i in range(1, 220)]
        f.write("\n\n".join(lines) + "\n")
    quiz = os.path.join(teacher_data, "classroom_quiz.json")
    with open(quiz, "w", encoding="utf-8") as f:
        json.dump({"title": "UI Quiz", "time_limit": 600, "questions": [
            {"id": "q1", "kind": "single", "prompt": "Choose B", "options": ["A", "B", "C"], "answer": 1},
            {"id": "q2", "kind": "truefalse", "prompt": "Sky is blue", "answer": True}
        ]}, f, ensure_ascii=False)

    tcp = free_port(socket.SOCK_STREAM)
    udp = free_port(socket.SOCK_DGRAM)
    relay_log_path = os.path.join(base, "relay.log")
    relay_log = open(relay_log_path, "w", encoding="utf-8", errors="replace")
    relay = subprocess.Popen(
        [sys.executable, RELAY, "--host", "127.0.0.1", "--port", str(tcp),
         "--audio-host", "127.0.0.1", "--audio-port", str(udp),
         "--idle-timeout", "15"],
        cwd=ROOT, stdout=relay_log, stderr=relay_log)
    check(wait_until(lambda: _health_ok(tcp), 8.0), "relay health failed")

    init_data(teacher_data); init_data(student_data)
    common = {
        "language": "zh-CN", "theme": "light", "last_file": book, "last_dir": base,
        "view_toolbar_visible": "0", "view_statusbar_visible": "1",
        "view_toc_visible": "0", "view_notes_visible": "1",
        "view_tabs_visible": "1", "view_menu_visible": "1",
        "window_w": "1000", "window_h": "900",
        "window_fullscreen": "0", "window_maximized": "0",
        "classroom_relay_url": f"ws://127.0.0.1:{tcp}/ws",
    }
    seed(teacher_data, {**common, "window_x": "40", "window_y": "40", "classroom_name": "Teacher"})
    seed(student_data, {**common, "window_x": "1060", "window_y": "40", "classroom_name": "Student"})

    pt, wt, logt = launch(teacher_data, [book])
    ps, ws, logs = launch(student_data, [book])
    time.sleep(2.0)
    try:
        scale = (rect(wt)[2] - rect(wt)[0]) / 1000.0
        check(scale > 0.5, f"unexpected UI scale: {scale}")

        def click_l(w, lx, ly):
            click_px(w, int(round(lx * scale)), int(round(ly * scale)))

        def place_side_by_side():
            rt = rect(wt); rs = rect(ws)
            w_t = rt[2] - rt[0]
            win32gui.SetWindowPos(wt, 0, 10, 40, 0, 0,
                                  win32con.SWP_NOSIZE | win32con.SWP_NOZORDER)
            win32gui.SetWindowPos(ws, 0, 20 + w_t, 40, 0, 0,
                                  win32con.SWP_NOSIZE | win32con.SWP_NOZORDER)
            time.sleep(0.35)

        # ── 创建课堂（中继） ──
        click_l(wt, 368.6, 46.3); time.sleep(0.4)      # 插件菜单
        click_l(wt, 377.1, 137.1); time.sleep(0.7)     # 课堂模式
        click_l(wt, 420.6, 491.4); time.sleep(0.7)     # 创建课堂（入口弹窗）
        click_l(wt, 552.6, 694.3); time.sleep(2.5)     # 创建课堂（表单确认）
        check(wait_until(lambda: health(tcp)["rooms"] == 1, 6.0), "room not created")
        room = None
        for _ in range(30):
            txt = open(relay_log_path, encoding="utf-8", errors="replace").read()
            import re
            m = re.search(r"room ([A-Z0-9]{6}) created", txt)
            if m:
                room = m.group(1); break
            time.sleep(0.1)
        check(room is not None, "room code not found in relay log")
        relay_url = f"ws://127.0.0.1:{tcp}/ws"
        place_side_by_side()

        # ── 学生加入 ──
        click_l(ws, 368.6, 46.3); time.sleep(0.4)
        click_l(ws, 377.1, 137.1); time.sleep(0.7)
        click_l(ws, 550.9, 491.4); time.sleep(0.7)     # 加入课堂（入口）
        click_l(ws, 457.1, 336.6); time.sleep(0.15)
        key_vk(ord('A'), ctrl=True); time.sleep(0.15)
        type_text(relay_url)
        click_l(ws, 457.1, 518.9); time.sleep(0.15)
        type_text(room)
        click_l(ws, 552.6, 694.3); time.sleep(3.0)
        check(wait_until(lambda: health(tcp)["students"] == 1, 6.0), "student did not join")
        place_side_by_side()

        # ── 语音：开启 → 学生申请 → 教师允许 → 收回 → 关闭 ──
        # 右侧课堂面板为卡片分区：教师语音卡片按钮顺序为
        # [麦克风开关(主按钮), 关闭语音(左), 全班静音(右), 允许/收回发言...]
        tp = teacher_primary_button(wt)
        click_px(wt, tp[0], tp[1]); time.sleep(1.2)    # 开启语音
        s_panel_prims = student_primary_buttons(ws)
        check(len(s_panel_prims) >= 1, "student voice request button missing")
        click_px(ws, s_panel_prims[0][0], s_panel_prims[0][1]); time.sleep(0.9)
        click_panel_btn(wt, 3, "teacher grant voice", wait=0.9)
        click_panel_btn(wt, 3, "teacher revoke voice", wait=0.9)
        click_panel_btn(wt, 1, "teacher disable voice", wait=0.9)
        check(len(student_primary_buttons(ws)) == 0,
              "student voice request button should disappear when voice off")

        # ── 聊天：教师发送，双端聊天区应出现文字；再校验学生消息送达教师 ──
        im_t = shot(wt)
        box = find_chat_input(im_t)
        check(box is not None, "teacher chat input not found")
        base_chat = dark_pixels_in_chat(im_t)
        x0, y0, x1, y1 = box
        click_px(wt, (x0 + x1) // 2, (y0 + y1) // 2); time.sleep(0.2)
        type_text("hello from ui smoke")
        click_px(wt, x1 + int(round(30 * scale)), (y0 + y1) // 2); time.sleep(1.0)
        im_t = shot(wt); im_s = shot(ws)
        check(dark_pixels_in_chat(im_t) > base_chat + 20, "teacher chat text not visible")
        check(dark_pixels_in_chat(im_s) > 20, "teacher chat not visible on student")
        # 学生发送
        box_s = find_chat_input(im_s)
        check(box_s is not None, "student chat input not found")
        base_student_teacher = dark_pixels_in_chat(im_t)
        sx0, sy0, sx1, sy1 = box_s
        click_px(ws, (sx0 + sx1) // 2, (sy0 + sy1) // 2); time.sleep(0.2)
        type_text("reply from student")
        click_px(ws, sx1 + int(round(30 * scale)), (sy0 + sy1) // 2); time.sleep(1.0)
        im_t = shot(wt)
        check(dark_pixels_in_chat(im_t) > base_student_teacher + 20, "student chat not visible on teacher")

        # ── 举手 / 放下手 ──
        # 学生互动卡片第一行并排为「跟随老师」「举手」；教师举手后互动卡片多出
        # 「清除」按钮，使下方「导入测验 JSON」按钮下移，以此校验双端联动。
        im_t, comps = panel_buttons(wt)
        check(len(comps) >= 3, f"teacher buttons missing before hand test: {comps}")
        base_import_y = comps[2][1]
        click_student_hand(ws)
        im_t, comps = panel_buttons(wt)
        check(len(comps) >= 4 and comps[3][1] > base_import_y + 10,
              f"student hand raise did not reach teacher: before={base_import_y}, comps={comps}")
        click_student_hand(ws)
        im_t, comps = panel_buttons(wt)
        check(len(comps) >= 3 and abs(comps[2][1] - base_import_y) < 10,
              f"student hand lower did not reach teacher: before={base_import_y}, comps={comps}")

        # ── 投票：发起 → 学生投票 → 教师结束投票 ──
        # 教师初始按钮序：0 开启语音 1 跟随老师 2 导入测验 3 发起投票
        click_panel_btn(wt, 3, "teacher start poll", wait=0.8)
        click_l(wt, 606.9, 314.3); time.sleep(0.12); type_text("Favorite color?")
        click_l(wt, 606.9, 374.3); time.sleep(0.12); type_text("Red")
        click_l(wt, 606.9, 410.3); time.sleep(0.12); type_text("Blue")
        click_l(wt, 669.7, 646.3); time.sleep(1.0)     # 提交投票
        s_prims = student_primary_buttons(ws)
        check(len(s_prims) >= 1, "student vote button missing after poll start")
        click_px(ws, s_prims[0][0], s_prims[0][1]); time.sleep(0.8)
        click_l(ws, 463.4, 453.1); time.sleep(0.2)     # 选项 B
        click_l(ws, 706.3, 514.3); time.sleep(1.0)     # 提交投票
        check(len(student_primary_buttons(ws)) == 0,
              "student vote button should be gone after voting")
        # 投票进行中教师按钮序：0 开启语音 1 跟随老师 2 导入测验 3 发起投票
        # 4 查看结果 5 结束投票
        click_panel_btn(wt, 5, "teacher end poll", wait=0.9)

        # ── 测验：导入 JSON → 开始 → 学生答题 → 提交 → 教师查看/结束 ──
        # 投票结束后教师按钮序：0 开启语音 1 跟随老师 2 导入测验 ...
        click_panel_btn(wt, 2, "teacher import quiz", wait=1.0)
        dlg = None
        for _ in range(30):
            other = [h for h in find_windows(pt.pid) if h != wt]
            if other:
                dlg = other[0]; break
            time.sleep(0.1)
        check(dlg is not None, "quiz file dialog not opened")
        focus(dlg); time.sleep(0.4)
        dr = rect(dlg)
        dscale = (dr[2] - dr[0]) / 976.0
        click_px(dlg, int(round(171.4 * dscale)), int(round(243.4 * dscale))); time.sleep(1.0)
        check(not [h for h in find_windows(pt.pid) if h != wt], "quiz file dialog did not close")
        # 导入测验后按钮序：0 开启语音 1 跟随老师 2 导入测验 3 开始测验
        click_panel_btn(wt, 3, "teacher start quiz", wait=1.5)
        # 学生答题弹窗（自动打开）：选 B，选 Yes，提交
        click_l(ws, 445.1, 437.7); time.sleep(0.2)
        click_l(ws, 385.1, 483.4); time.sleep(0.2)
        click_l(ws, 722.3, 523.4); time.sleep(1.2)     # 提交
        im_s = shot(ws)
        # 关闭结果弹窗（弹窗主按钮在中央区域）
        close_c = primary_centers(im_s, x_max=int(im_s.size[0] * 0.76),
                                  y_max=int(im_s.size[1] * 0.78))
        if close_c:
            click_px(ws, close_c[-1][0], close_c[-1][1]); time.sleep(0.7)
        # 测验进行中教师按钮序：0 开启语音 1 跟随老师 2 导入测验 3 开始测验
        # 4 查看结果 5 结束测验
        click_panel_btn(wt, 4, "teacher view quiz stats", wait=0.8)
        im_t = shot(wt)
        dlg_btn = primary_centers(im_t, x_max=int(im_t.size[0] * 0.76),
                                  y_max=int(im_t.size[1] * 0.78))
        if dlg_btn:
            click_px(wt, dlg_btn[-1][0], dlg_btn[-1][1]); time.sleep(0.7)
        else:
            click_l(wt, 1002.0, 300.0); time.sleep(0.5)  # 兜底关闭弹窗
        click_panel_btn(wt, 5, "teacher end quiz", wait=1.2)
        files = glob.glob(os.path.join(teacher_data, "classroom", room, "*.json"))
        check(files, "quiz results file not saved")
        data = json.load(open(files[0], encoding="utf-8"))
        check(data.get("submissions") and data["submissions"][0].get("score") == 2,
              f"unexpected quiz submission: {data.get('submissions')}")
        check(data.get("poll", {}).get("ended") is True
              and data["poll"]["stats"]["counts"] == [0, 1],
              f"unexpected poll state in results: {data.get('poll')}")

        # ── 心跳保活：停留超过中继 15 秒空闲超时后仍应在线 ──
        time.sleep(16.0)
        h = health(tcp)
        check(h["rooms"] == 1 and h["students"] == 1, f"relay dropped idle classroom: {h}")

        # ── 离开课堂 → 错误房间码 → 正确重连 ──
        # 滚动学生课堂面板到底部（卡片分区较长，离开按钮在「其他操作」卡片底部）
        scroll_student_panel_bottom(ws)
        click_bottom_leave_button(ws)
        check(wait_until(lambda: health(tcp)["students"] == 0, 4.0), "student did not leave")
        # 重新打开课堂页签并尝试错误房间码（无会话卡片按钮序：创建、加入、版权）
        click_l(ws, 927.4, 112.0); time.sleep(0.6)     # 课堂模式页签
        click_panel_btn(ws, 1, "join classroom (panel)", wait=0.6)
        click_l(ws, 550.9, 491.4); time.sleep(0.6)     # 加入课堂（入口弹窗）
        click_l(ws, 457.1, 336.6); time.sleep(0.15)
        key_vk(ord('A'), ctrl=True); time.sleep(0.15)
        type_text(relay_url)
        click_l(ws, 457.1, 518.9); time.sleep(0.15)
        type_text("ZZZZZZ")
        click_l(ws, 552.6, 694.3); time.sleep(1.5)
        check(health(tcp)["students"] == 0, "wrong room code should not join")
        place_side_by_side()
        # 失败会话：离开按钮同样位于「其他操作」卡片最底部
        scroll_student_panel_bottom(ws)
        click_bottom_leave_button(ws)
        # 正确房间码重新加入
        click_l(ws, 927.4, 112.0); time.sleep(0.6)
        click_panel_btn(ws, 1, "join classroom (panel)", wait=0.6)
        click_l(ws, 550.9, 491.4); time.sleep(0.6)
        click_l(ws, 457.1, 336.6); time.sleep(0.15)
        key_vk(ord('A'), ctrl=True); time.sleep(0.15)
        type_text(relay_url)
        click_l(ws, 457.1, 518.9); time.sleep(0.15)
        type_text(room)
        click_l(ws, 552.6, 694.3); time.sleep(2.5)
        check(wait_until(lambda: health(tcp)["students"] == 1, 6.0), "student did not rejoin")
        print("CLASSROOM UI SMOKE OK")
    finally:
        close(pt, wt); logt.close()
        close(ps, ws); logs.close()
        try:
            relay.terminate(); relay.wait(timeout=5)
        except Exception:
            relay.kill()
        relay_log.close()
        shutil.rmtree(base, ignore_errors=True)

def _health_ok(port):
    try:
        return health(port).get("status") == "ok"
    except Exception:
        return False

if __name__ == "__main__":
    main()
