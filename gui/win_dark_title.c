/* Windows title bar helpers:
   - custom borderless title bar (removes the native caption and handles
     hit-testing so the app-drawn title bar follows the application theme);
   - DWM dark-mode attribute for the remaining window frame/border. */

#include <caml/mlvalues.h>
#include <caml/alloc.h>
#include <caml/memory.h>

#ifdef _WIN32

#include <windows.h>
#include <string.h>
#include <stdlib.h>
#include <io.h>
#include <fcntl.h>

/* A GUI-subsystem process started from Explorer / Start Menu / MSI shortcut
   has no standard handles. OCaml's stdout/stderr then refer to invalid file
   descriptors and any output makes the program exit before creating its
   window. Bind missing standard handles to NUL before the OCaml runtime
   starts; redirected handles (terminal, pipe, log file) are left intact. */
static void bind_nul_if_missing(int fd, DWORD std_id, const wchar_t *name,
                                DWORD access) {
  HANDLE cur = GetStdHandle(std_id);
  if (cur != NULL && cur != INVALID_HANDLE_VALUE) return;
  SECURITY_ATTRIBUTES sa;
  sa.nLength = sizeof(sa);
  sa.lpSecurityDescriptor = NULL;
  sa.bInheritHandle = TRUE;
  HANDLE h = CreateFileW(name, access, FILE_SHARE_READ | FILE_SHARE_WRITE,
                         &sa, OPEN_EXISTING, FILE_ATTRIBUTE_NORMAL, NULL);
  if (h == INVALID_HANDLE_VALUE) return;
  SetStdHandle(std_id, h);
  int nfd = _open_osfhandle((intptr_t)h, 0);
  if (nfd == -1) {
    CloseHandle(h);
    return;
  }
  _dup2(nfd, fd);
  _close(nfd);
}

__attribute__((constructor))
static void init_std_handles(void) {
  bind_nul_if_missing(0, STD_INPUT_HANDLE, L"NUL", GENERIC_READ);
  bind_nul_if_missing(1, STD_OUTPUT_HANDLE, L"NUL", GENERIC_WRITE);
  bind_nul_if_missing(2, STD_ERROR_HANDLE, L"NUL", GENERIC_WRITE);
}

#ifndef GET_X_LPARAM
#define GET_X_LPARAM(lp) ((int)(short)LOWORD(lp))
#define GET_Y_LPARAM(lp) ((int)(short)HIWORD(lp))
#endif

typedef HRESULT (WINAPI *DwmSetWindowAttributeFn)(HWND, DWORD, LPCVOID, DWORD);

static BOOL CALLBACK find_window_cb(HWND hwnd, LPARAM lp) {
  DWORD pid = 0;
  GetWindowThreadProcessId(hwnd, &pid);
  if (pid != GetCurrentProcessId()) return TRUE;
  if (!IsWindowVisible(hwnd)) return TRUE;
  wchar_t title[256];
  if (GetWindowTextW(hwnd, title, 256) <= 0) return TRUE;
  if (wcscmp(title, L"Learning A Book") == 0) {
    *((HWND *)lp) = hwnd;
    return FALSE;
  }
  return TRUE;
}

static HWND g_custom_hwnd = NULL;

static HWND find_app_window(void) {
  HWND hwnd = NULL;
  EnumWindows(find_window_cb, (LPARAM)&hwnd);
  return hwnd;
}

static void force_caption_repaint(HWND hwnd) {
  SetWindowPos(hwnd, NULL, 0, 0, 0, 0,
               SWP_NOMOVE | SWP_NOSIZE | SWP_NOZORDER | SWP_NOACTIVATE |
               SWP_FRAMECHANGED);
  /* Windows 10 often delays repainting the caption (until minimize/restore)
     even after DwmSetWindowAttribute; a synthetic non-client activate cycle
     followed by a forced frame redraw makes the new color appear at once. */
  SendMessageW(hwnd, WM_NCACTIVATE, FALSE, 0);
  SendMessageW(hwnd, WM_NCACTIVATE, TRUE, 0);
  RedrawWindow(hwnd, NULL, NULL,
               RDW_FRAME | RDW_INVALIDATE | RDW_UPDATENOW | RDW_ALLCHILDREN);
}

CAMLprim value caml_titlebar_window_ready(value v_unit) {
  (void)v_unit;
  return Val_bool(find_app_window() != NULL);
}

CAMLprim value caml_set_dark_titlebar(value v_dark) {
  HWND hwnd = find_app_window();
  if (!hwnd) return Val_bool(0);
  int dark = Bool_val(v_dark) ? 1 : 0;
  HMODULE dwm = LoadLibraryA("dwmapi.dll");
  if (!dwm) return Val_bool(0);
  DwmSetWindowAttributeFn fn =
    (DwmSetWindowAttributeFn)GetProcAddress(dwm, "DwmSetWindowAttribute");
  if (!fn) { FreeLibrary(dwm); return Val_bool(0); }
  /* DWMWA_USE_IMMERSIVE_DARK_MODE: 20 on Windows 10 2004+, 19 on 1809-1909 */
  HRESULT hr = fn(hwnd, 20, &dark, sizeof(dark));
  if (FAILED(hr)) hr = fn(hwnd, 19, &dark, sizeof(dark));
  if (g_custom_hwnd != hwnd) force_caption_repaint(hwnd);
  FreeLibrary(dwm);
  return Val_bool(SUCCEEDED(hr));
}

/* ── Custom title bar ── */

static WNDPROC g_custom_old_proc = NULL;
static int g_titlebar_logical_h = 30;
static int g_button_logical_w = 42;
static int g_fullscreen = 0;
static WINDOWPLACEMENT g_saved_placement;
static int g_saved_placement_valid = 0;

static LRESULT CALLBACK custom_titlebar_proc(HWND hwnd, UINT msg,
                                             WPARAM wParam, LPARAM lParam) {
  switch (msg) {
    case WM_NCCALCSIZE:
      if (wParam) {
        if (IsZoomed(hwnd)) {
          NCCALCSIZE_PARAMS *params = (NCCALCSIZE_PARAMS *)lParam;
          HMONITOR mon = MonitorFromWindow(hwnd, MONITOR_DEFAULTTONEAREST);
          MONITORINFO mi;
          mi.cbSize = sizeof(mi);
          if (GetMonitorInfoW(mon, &mi)) {
            params->rgrc[0] = mi.rcWork;
          }
        }
        return 0;
      }
      break;
    case WM_NCHITTEST: {
      if (g_fullscreen) return HTCLIENT;
      POINT pt;
      pt.x = GET_X_LPARAM(lParam);
      pt.y = GET_Y_LPARAM(lParam);
      ScreenToClient(hwnd, &pt);
      RECT rc;
      GetClientRect(hwnd, &rc);
      int w = rc.right - rc.left;
      int h = rc.bottom - rc.top;
      int x = pt.x;
      int y = pt.y;
      BOOL zoomed = IsZoomed(hwnd);
      if (!zoomed) {
        const int border = 6;
        BOOL left = x >= 0 && x < border;
        BOOL right = x < w && x >= w - border;
        BOOL top = y >= 0 && y < border;
        BOOL bottom = y < h && y >= h - border;
        if (top && left) return HTTOPLEFT;
        if (top && right) return HTTOPRIGHT;
        if (bottom && left) return HTBOTTOMLEFT;
        if (bottom && right) return HTBOTTOMRIGHT;
        if (left) return HTLEFT;
        if (right) return HTRIGHT;
        if (top) return HTTOP;
        if (bottom) return HTBOTTOM;
      }
      if (y >= 0 && y < g_titlebar_logical_h) {
        int bw = g_button_logical_w;
        if (x >= w - 3 * bw && x < w) return HTCLIENT;
        return HTCAPTION;
      }
      return HTCLIENT;
    }
    default:
      break;
  }
  if (g_custom_old_proc)
    return CallWindowProcW(g_custom_old_proc, hwnd, msg, wParam, lParam);
  return DefWindowProcW(hwnd, msg, wParam, lParam);
}

CAMLprim value caml_enable_custom_titlebar(value v_h, value v_bw) {
  int th = Int_val(v_h);
  int bw = Int_val(v_bw);
  if (th < 10) th = 30;
  if (bw < 10) bw = 42;
  g_titlebar_logical_h = th;
  g_button_logical_w = bw;
  HWND hwnd = find_app_window();
  if (!hwnd) return Val_bool(0);
  if (g_custom_hwnd == hwnd) return Val_bool(1);
  RECT wr, cr;
  GetWindowRect(hwnd, &wr);
  GetClientRect(hwnd, &cr);
  int cw = cr.right - cr.left;
  int ch = cr.bottom - cr.top;
  if (cw <= 0 || ch <= 0) return Val_bool(0);
  LONG_PTR style = GetWindowLongPtrW(hwnd, GWL_STYLE);
  style &= ~(LONG_PTR)WS_CAPTION;
  SetWindowLongPtrW(hwnd, GWL_STYLE, style);
  g_custom_old_proc =
    (WNDPROC)SetWindowLongPtrW(hwnd, GWLP_WNDPROC,
                               (LONG_PTR)custom_titlebar_proc);
  g_custom_hwnd = hwnd;
  SetWindowPos(hwnd, NULL, wr.left, wr.top, cw, ch,
               SWP_NOZORDER | SWP_NOACTIVATE | SWP_FRAMECHANGED);
  return Val_bool(1);
}

CAMLprim value caml_is_custom_titlebar_enabled(value v_unit) {
  (void)v_unit;
  return Val_bool(g_custom_hwnd != NULL && IsWindow(g_custom_hwnd));
}

/* Resize the main window so its client area (which equals the window rect for
   the custom title bar) has exactly the requested logical size.  SDL's own
   SDL_SetWindowSize adds the WS_THICKFRAME border because it uses
   AdjustWindowRect, which would make the client area too large. */
CAMLprim value caml_set_window_exact_size(value v_w, value v_h) {
  HWND hwnd = find_app_window();
  if (!hwnd) return Val_bool(0);
  int w = Int_val(v_w);
  int h = Int_val(v_h);
  if (w <= 0 || h <= 0) return Val_bool(0);
  SetWindowPos(hwnd, NULL, 0, 0, w, h,
               SWP_NOMOVE | SWP_NOZORDER | SWP_NOACTIVATE);
  return Val_bool(1);
}

CAMLprim value caml_get_window_pos_x(value v_unit) {
  (void)v_unit;
  HWND hwnd = find_app_window();
  if (!hwnd) return Val_int(0);
  RECT wr;
  GetWindowRect(hwnd, &wr);
  return Val_int(wr.left);
}

CAMLprim value caml_get_window_pos_y(value v_unit) {
  (void)v_unit;
  HWND hwnd = find_app_window();
  if (!hwnd) return Val_int(0);
  RECT wr;
  GetWindowRect(hwnd, &wr);
  return Val_int(wr.top);
}

CAMLprim value caml_set_window_pos_exact(value v_x, value v_y) {
  HWND hwnd = find_app_window();
  if (!hwnd) return Val_bool(0);
  SetWindowPos(hwnd, NULL, Int_val(v_x), Int_val(v_y), 0, 0,
               SWP_NOSIZE | SWP_NOZORDER | SWP_NOACTIVATE);
  return Val_bool(1);
}

static int pack_client_size(HWND hwnd) {
  RECT cr;
  GetClientRect(hwnd, &cr);
  int w = cr.right - cr.left;
  int h = cr.bottom - cr.top;
  if (w < 0 || h < 0 || w > 32767 || h > 32767) return -1;
  return (w << 16) | (h & 0xFFFF);
}

/* Toggle fullscreen: cover the whole monitor (topmost, including taskbar)
   and restore the previous window placement when leaving fullscreen.
   Returns packed client logical size, or -1 on failure. */
CAMLprim value caml_enter_fullscreen(value v_unit) {
  (void)v_unit;
  HWND hwnd = find_app_window();
  if (!hwnd || g_fullscreen) return Val_int(-1);
  g_saved_placement.length = sizeof(WINDOWPLACEMENT);
  if (!GetWindowPlacement(hwnd, &g_saved_placement)) return Val_int(-1);
  g_saved_placement_valid = 1;
  HMONITOR mon = MonitorFromWindow(hwnd, MONITOR_DEFAULTTONEAREST);
  MONITORINFO mi;
  mi.cbSize = sizeof(mi);
  if (!GetMonitorInfoW(mon, &mi)) {
    g_saved_placement_valid = 0;
    return Val_int(-1);
  }
  if (IsZoomed(hwnd)) ShowWindow(hwnd, SW_RESTORE);
  g_fullscreen = 1;
  SetWindowPos(hwnd, HWND_TOPMOST,
               mi.rcMonitor.left, mi.rcMonitor.top,
               mi.rcMonitor.right - mi.rcMonitor.left,
               mi.rcMonitor.bottom - mi.rcMonitor.top,
               SWP_SHOWWINDOW);
  return Val_int(pack_client_size(hwnd));
}

CAMLprim value caml_exit_fullscreen(value v_unit) {
  (void)v_unit;
  HWND hwnd = find_app_window();
  if (!hwnd || !g_fullscreen) return Val_int(-1);
  g_fullscreen = 0;
  if (g_saved_placement_valid) {
    SetWindowPlacement(hwnd, &g_saved_placement);
    g_saved_placement_valid = 0;
  } else {
    ShowWindow(hwnd, SW_RESTORE);
  }
  SetWindowPos(hwnd, HWND_NOTOPMOST, 0, 0, 0, 0,
               SWP_NOMOVE | SWP_NOSIZE | SWP_NOACTIVATE);
  return Val_int(pack_client_size(hwnd));
}

/* Open an external URL with the system default browser / mail client.
   ShellExecuteW is resolved dynamically from shell32.dll so no extra import
   library is required at link time. */
typedef HINSTANCE (WINAPI *ShellExecuteWFn)(HWND, LPCWSTR, LPCWSTR, LPCWSTR,
                                            LPCWSTR, INT);

CAMLprim value caml_open_url(value vurl) {
  const char *url = String_val(vurl);
  int units = MultiByteToWideChar(CP_UTF8, 0, url, -1, NULL, 0);
  if (units <= 0) return Val_bool(0);
  wchar_t *wurl = (wchar_t *)malloc((size_t)units * sizeof(wchar_t));
  if (!wurl) return Val_bool(0);
  if (MultiByteToWideChar(CP_UTF8, 0, url, -1, wurl, units) <= 0) {
    free(wurl);
    return Val_bool(0);
  }
  HMODULE shell = LoadLibraryW(L"shell32.dll");
  int ok = 0;
  if (shell) {
    ShellExecuteWFn fn = (ShellExecuteWFn)(void *)GetProcAddress(shell, "ShellExecuteW");
    if (fn) {
      HINSTANCE rc = fn(NULL, L"open", wurl, NULL, NULL, SW_SHOWNORMAL);
      ok = ((INT_PTR)rc > 32);
    }
  }
  free(wurl);
  return Val_bool(ok);
}

CAMLprim value caml_system_language(value v_unit) {
  (void)v_unit;
  wchar_t buf[LOCALE_NAME_MAX_LENGTH];
  int n = GetUserDefaultLocaleName(buf, LOCALE_NAME_MAX_LENGTH);
  char utf8[128];
  utf8[0] = '\0';
  int units = 0;
  if (n > 1) {
    units = WideCharToMultiByte(CP_UTF8, 0, buf, n - 1, utf8,
                                (int)sizeof(utf8), NULL, NULL);
    if (units < 0) units = 0;
  }
  CAMLparam0();
  CAMLlocal1(v);
  v = caml_alloc_initialized_string((mlsize_t)units, utf8);
  CAMLreturn(v);
}

#else

CAMLprim value caml_system_language(value v_unit) {
  (void)v_unit;
  return caml_alloc_initialized_string(0, "");
}

CAMLprim value caml_titlebar_window_ready(value v_unit) {
  (void)v_unit;
  return Val_bool(0);
}

CAMLprim value caml_set_dark_titlebar(value v_dark) {
  (void)v_dark;
  return Val_bool(0);
}

CAMLprim value caml_enable_custom_titlebar(value v_h, value v_bw) {
  (void)v_h; (void)v_bw;
  return Val_bool(0);
}

CAMLprim value caml_is_custom_titlebar_enabled(value v_unit) {
  (void)v_unit;
  return Val_bool(0);
}

CAMLprim value caml_set_window_exact_size(value v_w, value v_h) {
  (void)v_w; (void)v_h;
  return Val_bool(0);
}

CAMLprim value caml_get_window_pos_x(value v_unit) {
  (void)v_unit;
  return Val_int(0);
}

CAMLprim value caml_get_window_pos_y(value v_unit) {
  (void)v_unit;
  return Val_int(0);
}

CAMLprim value caml_set_window_pos_exact(value v_x, value v_y) {
  (void)v_x; (void)v_y;
  return Val_bool(0);
}

CAMLprim value caml_enter_fullscreen(value v_unit) {
  (void)v_unit;
  return Val_int(-1);
}

CAMLprim value caml_exit_fullscreen(value v_unit) {
  (void)v_unit;
  return Val_int(-1);
}

CAMLprim value caml_open_url(value vurl) {
  (void)vurl;
  return Val_bool(0);
}

#endif
