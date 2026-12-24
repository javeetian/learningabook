"""Windows UI regression smoke tests (optional; requires pywin32 + Pillow).

Covers: text selection + translation (local mock OpenAI-compatible server) +
bookmark shortcut, and fixed-layout PDF region annotation + freehand/shape/stamp
drawing via the built app.

Run after ./tools/build-windows.sh:
    python tests/ui_regression.py
"""
import os, sys, time, json, sqlite3, tempfile, shutil, threading, http.server, ctypes, subprocess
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
    print(f"SKIP UI regression (pywin32/Pillow unavailable): {e}")
    sys.exit(0)

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
EXE = os.path.join(ROOT, "_build", "default", "main", "main.exe")
FIX = os.path.join(ROOT, "tests", "fixtures")
PDF = os.path.join(FIX, "test12.pdf")
TXT = os.path.join(FIX, "translate_book.txt")

def fail(msg):
    print("UI REGRESSION FAIL:", msg)
    sys.exit(1)

def assert_(cond, msg):
    if not cond:
        fail(msg)

REQS = []
class MockHandler(http.server.BaseHTTPRequestHandler):
    def do_POST(self):
        n = int(self.headers.get('Content-Length', '0') or 0)
        raw = self.rfile.read(n).decode('utf-8', errors='replace')
        REQS.append((self.path, self.headers.get('Authorization'), raw))
        out = json.dumps({'choices': [{'message': {'role': 'assistant', 'content': 'UI回归译文'}}]},
                         ensure_ascii=False).encode('utf-8')
        self.send_response(200)
        self.send_header('Content-Type', 'application/json; charset=utf-8')
        self.send_header('Content-Length', str(len(out)))
        self.end_headers(); self.wfile.write(out)
    def log_message(self, *a): pass

def start_mock():
    httpd = http.server.ThreadingHTTPServer(('127.0.0.1', 0), MockHandler)
    port = httpd.server_address[1]
    threading.Thread(target=httpd.serve_forever, daemon=True).start()
    return httpd, port

def click(x, y, delay=0.09):
    win32api.SetCursorPos((int(x), int(y))); time.sleep(0.12)
    win32api.mouse_event(win32con.MOUSEEVENTF_MOVE, 0, 0, 0, 0); time.sleep(0.04)
    win32api.mouse_event(win32con.MOUSEEVENTF_LEFTDOWN, 0, 0, 0, 0); time.sleep(delay)
    win32api.mouse_event(win32con.MOUSEEVENTF_LEFTUP, 0, 0, 0, 0)

def rclick(x, y):
    win32api.SetCursorPos((int(x), int(y))); time.sleep(0.12)
    win32api.mouse_event(win32con.MOUSEEVENTF_MOVE, 0, 0, 0, 0); time.sleep(0.04)
    win32api.mouse_event(win32con.MOUSEEVENTF_RIGHTDOWN, 0, 0, 0, 0); time.sleep(0.09)
    win32api.mouse_event(win32con.MOUSEEVENTF_RIGHTUP, 0, 0, 0, 0)

def drag(x1, y1, x2, y2, steps=14):
    win32api.SetCursorPos((int(x1), int(y1))); time.sleep(0.14)
    win32api.mouse_event(win32con.MOUSEEVENTF_MOVE, 0, 0, 0, 0); time.sleep(0.04)
    win32api.mouse_event(win32con.MOUSEEVENTF_LEFTDOWN, 0, 0, 0, 0); time.sleep(0.07)
    for k in range(1, steps + 1):
        t = k / steps
        win32api.SetCursorPos((int(x1 + (x2 - x1) * t), int(y1 + (y2 - y1) * t))); time.sleep(0.025)
    win32api.mouse_event(win32con.MOUSEEVENTF_LEFTUP, 0, 0, 0, 0); time.sleep(0.65)

def key_combo(vk, ctrl=False):
    scan = win32api.MapVirtualKey(vk, 0)
    cs = win32api.MapVirtualKey(win32con.VK_CONTROL, 0)
    if ctrl: win32api.keybd_event(win32con.VK_CONTROL, cs, 0, 0); time.sleep(0.06)
    win32api.keybd_event(vk, scan, 0, 0); time.sleep(0.07)
    win32api.keybd_event(vk, scan, win32con.KEYEVENTF_KEYUP, 0); time.sleep(0.07)
    if ctrl: win32api.keybd_event(win32con.VK_CONTROL, cs, win32con.KEYEVENTF_KEYUP, 0)

def db_path(data): return os.path.join(data, "data.db")
def dbq(data, sql, args=()):
    d = sqlite3.connect(db_path(data))
    try: return list(d.execute(sql, args))
    finally: d.close()

def launch(data, book=None):
    env = os.environ.copy(); env["EBOOK_READER_DATA"] = data
    log = open(os.path.join(data, "ui.log"), "a", encoding="utf-8", errors="replace")
    args = [EXE] + ([book] if book else [])
    p = subprocess.Popen(args, cwd=ROOT, env=env, stdout=log, stderr=log)
    w = None; t0 = time.time()
    while time.time() - t0 < 15:
        found = []
        def cb(h, _):
            if win32gui.IsWindowVisible(h):
                _, wpid = win32process.GetWindowThreadProcessId(h)
                if wpid == p.pid and win32gui.GetWindowText(h): found.append(h)
        win32gui.EnumWindows(cb, None)
        if found: w = found[0]; break
        time.sleep(0.1)
    if w is None: fail("window did not appear")
    time.sleep(3.0)
    return p, w, log

def close(p, w):
    if p.poll() is None:
        try: win32gui.PostMessage(w, win32con.WM_CLOSE, 0, 0)
        except Exception: pass
    try: p.wait(timeout=6)
    except Exception: p.kill()
    time.sleep(0.3)

def focus(l, t):
    rect = win32gui.GetWindowRect(w)
    win32gui.SetWindowPos(w, win32con.HWND_TOPMOST, rect[0], rect[1], 0, 0,
                          win32con.SWP_NOSIZE | win32con.SWP_SHOWWINDOW)
    try:
        win32gui.SetForegroundWindow(w)
    except Exception:
        pass
    time.sleep(0.3)
    # 点击窗口内部空白处获取焦点（不能假设窗口大于 700x900）
    ww = max(20, rect[2] - rect[0])
    hh = max(20, rect[3] - rect[1])
    click(l + min(700, ww - 30), t + min(900, hh - 30)); time.sleep(0.4)

def seed(data, updates):
    d = sqlite3.connect(db_path(data))
    for k, v in updates.items():
        d.execute("insert into settings(key,value) values(?,?) on conflict(key) do update set value=excluded.value", (k, v))
    d.commit(); d.close()

def init_data():
    data = tempfile.mkdtemp(prefix="lab_ui_reg_")
    p, w, log = launch(data)
    time.sleep(0.5); close(p, w); log.close()
    return data

def detect_primary(im, ylo=0, yhi=None):
    rgb = im.convert('RGB'); px = rgb.load(); ww, hh = im.size
    if yhi is None: yhi = hh
    rows = []
    for y in range(max(0, ylo), min(hh, yhi)):
        runs = []; cur = None
        for x in range(ww):
            r, g, b = px[x, y]
            ok = b > r + 40 and b > g + 20 and r < 120 and g < 170
            if ok:
                if cur is None: cur = x
            else:
                if cur is not None:
                    if x - cur >= 25: runs.append((cur, x - 1))
                    cur = None
        if cur is not None and ww - cur >= 25: runs.append((cur, ww - 1))
        if runs: rows.append((y, min(r[0] for r in runs), max(r[1] for r in runs)))
    if not rows: return None
    grp = []; s = rows[0][0]; p = rows[0][0]; xs = [rows[0][1], rows[0][2]]
    for y, a, b in rows[1:]:
        if y - p <= 6:
            p = y; xs[0] = min(xs[0], a); xs[1] = max(xs[1], b)
        else:
            grp.append((s, p, xs[0], xs[1])); s = y; p = y; xs = [a, b]
    grp.append((s, p, xs[0], xs[1]))
    grp = [g for g in grp if g[3] - g[2] >= 40 and g[1] - g[0] >= 12]
    if not grp: return None
    gr = max(grp, key=lambda g: (g[3] - g[2]) * (g[1] - g[0]))
    return ((gr[2] + gr[3]) // 2, (gr[0] + gr[1]) // 2)

def shot(l, t, name):
    rect = win32gui.GetWindowRect(w)
    return ImageGrab.grab(bbox=(rect[0], rect[1], rect[2], rect[3]))

# ── Test A: text selection / translation / bookmark on TXT ──
def test_text_flow():
    global w
    httpd, port = start_mock()
    data = init_data()
    seed(data, {
        'language': 'zh', 'theme': 'light', 'last_file': TXT,
        'last_dir': FIX, 'view_toolbar_visible': '0', 'view_statusbar_visible': '1',
        'view_toc_visible': '0', 'view_notes_visible': '0', 'view_tabs_visible': '1',
        'view_menu_visible': '1', 'window_w': '1000', 'window_h': '900',
        'window_x': '200', 'window_y': '80', 'window_fullscreen': '0',
        'window_maximized': '0', 'translate_provider': 'openai',
        'translate_openai_base': f'http://127.0.0.1:{port}/v1',
        'translate_openai_model': 'mock-model', 'translate_openai_key': 'mock-key',
        'translate_target': 'auto'
    })
    # clear any old open_tabs and notes/highlights/bookmarks
    d = sqlite3.connect(db_path(data))
    d.execute("delete from settings where key='open_tabs'")
    for tbl in ('notes', 'highlights', 'bookmarks'):
        d.execute(f"delete from {tbl}")
    d.commit(); d.close()
    proc, w, log = launch(data)
    try:
        rect = win32gui.GetWindowRect(w); l, t = rect[0], rect[1]
        focus(l, t)
        # bookmark shortcut toggle
        ww = rect[2] - rect[0]; hh = rect[3] - rect[1]
        bx, by = l + min(700, ww - 30), t + min(900, hh - 30)
        win32api.SetCursorPos((bx, by)); time.sleep(0.1)
        key_combo(ord('D'), ctrl=True); time.sleep(0.5)
        assert_(len(dbq(data, "select * from bookmarks")) == 1, "Ctrl+D should add bookmark")
        key_combo(ord('D'), ctrl=True); time.sleep(0.5)
        assert_(len(dbq(data, "select * from bookmarks")) == 0, "Ctrl+D should remove bookmark")
        # select first text line and open context menu -> last row is Translate
        click(bx, by); time.sleep(0.3)
        drag(l + 30, t + 179, l + 630, t + 179); time.sleep(0.5)
        rclick(l + 250, t + 179); time.sleep(0.9)
        im = shot(l, t, 'ui_menu.png')
        rgb = im.convert('RGB'); px = rgb.load(); ww, hh = im.size
        rows = []
        for y in range(80, min(hh, 700)):
            cnt = sum(1 for x in range(260, min(ww, 650)) if sum(px[x, y]) < 400)
            if cnt > 3: rows.append(y)
        groups = []
        if rows:
            s = p = rows[0]
            for y in rows[1:]:
                if y - p <= 5: p = y
                else:
                    if p - s >= 5: groups.append((s, p))
                    s = y; p = y
            if p - s >= 5: groups.append((s, p))
        assert_(len(groups) >= 2, f"context menu not found: {groups}")
        gy = (groups[-1][0] + groups[-1][1]) // 2
        click(l + 450, t + gy); time.sleep(0.8)
        # wait translation history row
        ok = False
        for _ in range(30):
            time.sleep(0.3)
            hist = dbq(data, "select translated_text from translation_history order by id desc")
            if hist:
                ok = True; break
        assert_(ok, "translation did not complete")
        assert_(hist[0][0] == 'UI回归译文', f"unexpected translation: {hist[:1]}")
        assert_(len(REQS) >= 1 and '/v1/chat/completions' in REQS[0][0], "mock request not received")
        req_body = REQS[0][2]
        assert_(any(w in req_body for w in ('Hello world', 'morning', '翻译测试')),
                f"selected text not sent to translator: {req_body[:400]!r}")
    finally:
        close(proc, w); log.close(); httpd.shutdown()
    print("UI text flow OK")

# ── Test B: PDF region annotation + drawing tools ──
def test_pdf_flow():
    global w
    data = init_data()
    import hashlib
    bid = hashlib.md5(open(PDF, 'rb').read()).hexdigest()
    seed(data, {
        'language': 'zh', 'theme': 'light', 'last_file': PDF, 'last_dir': FIX,
        'view_toolbar_visible': '1', 'view_statusbar_visible': '1',
        'view_toc_visible': '0', 'view_notes_visible': '0', 'view_tabs_visible': '1',
        'view_menu_visible': '1', 'window_w': '900', 'window_h': '900',
        'window_x': '100', 'window_y': '60', 'window_fullscreen': '0',
        'window_maximized': '0', ('page_' + bid): '0',
        ('pdf_view_' + bid): json.dumps({'fit': 'fit_page', 'zoom': 1.0, 'rotation': 0,
            'tool': 'select', 'continuous': False, 'spread': False})
    })
    d = sqlite3.connect(db_path(data))
    d.execute("delete from settings where key='open_tabs'")
    for tbl in ('notes', 'highlights', 'bookmarks', 'annotations'):
        d.execute(f"delete from {tbl}")
    d.commit(); d.close()
    proc, w, log = launch(data)
    try:
        rect = win32gui.GetWindowRect(w); l, t = rect[0], rect[1]
        focus(l, t)
        im = shot(l, t, 'pdf0.png')
        px = im.convert('RGB').load(); ww, hh = im.size
        xs = []; ys = []
        for y in range(hh):
            for x in range(ww):
                if px[x, y] == (242, 230, 217): xs.append(x); ys.append(y)
        assert_(xs, "PDF page not found")
        bx0, by0, bx1, by1 = min(xs), min(ys), max(xs), max(ys)
        def pp(nx, ny): return (int(bx0 + nx * (bx1 - bx0)), int(by0 + ny * (by1 - by0)))
        # 工具栏坐标按默认 900 逻辑宽度给出，按窗口物理缩放比例换算
        ui_scale = (rect[2] - rect[0]) / 900.0
        coords = {'select': (54, 110), 'region': (156, 110), 'pen': (220, 110),
                  'arrow': (284, 110), 'rect': (348, 110), 'stamp': (412, 110)}
        def tool(name):
            cx, cy = coords[name]
            click(l + int(cx * ui_scale), t + int(cy * ui_scale)); time.sleep(0.7)
        # region tool: drag rect, action dialog's primary (add note) creates region note
        tool('region')
        x1, y1 = pp(0.15, 0.55); x2, y2 = pp(0.45, 0.75)
        drag(l + x1, t + y1, l + x2, t + y2)
        time.sleep(0.8)
        # click primary blue dialog button by scanning
        im2 = shot(l, t, 'pdf_region_dialog.png')
        prim = detect_primary(im2)
        assert_(prim is not None, "region action dialog primary button not found")
        click(l + prim[0], t + prim[1]); time.sleep(1.3)
        notes = dbq(data, "select region_x0,region_y0,region_x1,region_y1 from notes")
        assert_(len(notes) == 1 and notes[0][0] >= 0 and notes[0][2] > notes[0][0],
                f"region note not saved: {notes}")
        # drawing: pen, arrow, rect, stamp
        tool('pen')
        a, b = pp(0.15, 0.15); c, d = pp(0.45, 0.30); drag(l + a, t + b, l + c, t + d); time.sleep(0.4)
        tool('arrow')
        a, b = pp(0.20, 0.38); c, d = pp(0.50, 0.48); drag(l + a, t + b, l + c, t + d); time.sleep(0.4)
        tool('rect')
        a, b = pp(0.55, 0.55); c, d = pp(0.80, 0.75); drag(l + a, t + b, l + c, t + d); time.sleep(0.4)
        tool('stamp')
        a, b = pp(0.5, 0.85); click(l + a, t + b); time.sleep(0.8)
        # stamp picker: click "重要" preset (dialog centered in 900 logical width)
        click(l + int(540 * ui_scale), t + int(405 * ui_scale)); time.sleep(1.0)
        anns = dbq(data, "select kind, data from annotations order by id")
        kinds = [k for k, _ in anns]
        assert_(all(k in kinds for k in ('ink', 'arrow', 'rect', 'stamp')), f"drawings missing: {kinds}")
        stamp_data = [v for k, v in anns if k == 'stamp']
        assert_(stamp_data, f"stamp annotation missing: {anns}")
        stamp_obj = json.loads(stamp_data[0])
        assert_(stamp_obj.get('text') and stamp_obj.get('size', 0) > 0,
                f"stamp data wrong: {stamp_obj}")
    finally:
        close(proc, w); log.close()
    print("UI PDF flow OK")

if __name__ == '__main__':
    try:
        test_text_flow()
        test_pdf_flow()
        print("UI REGRESSION OK")
    finally:
        # best-effort cleanup of temp data dirs created by this run
        for name in os.listdir(tempfile.gettempdir()):
            if name.startswith("lab_ui_reg_"):
                try: shutil.rmtree(os.path.join(tempfile.gettempdir(), name), ignore_errors=True)
                except Exception: pass
