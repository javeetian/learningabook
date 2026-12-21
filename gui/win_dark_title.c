/* Windows title bar helpers:
   - dark/light immersive mode and (Windows 11) caption/text colors;
   - custom borderless title bar support for Windows 10 (removes the native
     caption and handles hit-testing so the app-drawn title bar can follow the
     application theme colors). */

#include <caml/mlvalues.h>

#ifdef _WIN32

#include <windows.h>
#include <string.h>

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

typedef struct {
  DWORD dwOSVersionInfoSize;
  DWORD dwMajorVersion;
  DWORD dwMinorVersion;
  DWORD dwBuildNumber;
  DWORD dwPlatformId;
  WCHAR szCSDVersion[128];
} RtlOsVersionInfo;

typedef LONG (WINAPI *RtlGetVersionFn)(RtlOsVersionInfo *);

static DWORD os_build_number(void) {
  HMODULE ntdll = GetModuleHandleA("ntdll.dll");
  if (ntdll) {
    RtlGetVersionFn fn =
      (RtlGetVersionFn)GetProcAddress(ntdll, "RtlGetVersion");
    if (fn) {
      RtlOsVersionInfo vi;
      memset(&vi, 0, sizeof(vi));
      vi.dwOSVersionInfoSize = sizeof(vi);
      if (fn(&vi) == 0) return vi.dwBuildNumber;
    }
  }
  return 0;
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

CAMLprim value caml_native_titlebar_color_supported(value v_unit) {
  (void)v_unit;
  return Val_bool(os_build_number() >= 22000);
}

CAMLprim value caml_set_titlebar_theme(value v_dark, value v_bg, value v_fg) {
  HWND hwnd = find_app_window();
  if (!hwnd) return Val_bool(0);
  int dark = Bool_val(v_dark) ? 1 : 0;
  int supported = 0;
  HMODULE dwm = LoadLibraryA("dwmapi.dll");
  if (!dwm) return Val_bool(0);
  DwmSetWindowAttributeFn fn =
    (DwmSetWindowAttributeFn)GetProcAddress(dwm, "DwmSetWindowAttribute");
  if (!fn) { FreeLibrary(dwm); return Val_bool(0); }
  /* DWMWA_USE_IMMERSIVE_DARK_MODE: 20 on Windows 10 2004+, 19 on 1809-1909 */
  HRESULT hr = fn(hwnd, 20, &dark, sizeof(dark));
  if (FAILED(hr)) hr = fn(hwnd, 19, &dark, sizeof(dark));
  /* Windows 11 supports arbitrary caption/text colors. */
  if (os_build_number() >= 22000) {
    long bg = Long_val(v_bg);
    long fg = Long_val(v_fg);
    COLORREF cap = RGB((bg >> 16) & 255, (bg >> 8) & 255, bg & 255);
    COLORREF txt = RGB((fg >> 16) & 255, (fg >> 8) & 255, fg & 255);
    if (SUCCEEDED(fn(hwnd, 35, &cap, sizeof(cap)))) {
      fn(hwnd, 36, &txt, sizeof(txt));
      supported = 1;
    }
  }
  if (g_custom_hwnd != hwnd) force_caption_repaint(hwnd);
  FreeLibrary(dwm);
  return Val_bool(supported);
}

CAMLprim value caml_set_dark_titlebar(value v_dark) {
  int dark = Bool_val(v_dark) ? 1 : 0;
  return caml_set_titlebar_theme(Val_bool(dark), Val_int(0), Val_int(0));
}

/* ── Custom title bar (Windows 10) ── */

static WNDPROC g_custom_old_proc = NULL;
static int g_titlebar_logical_h = 30;
static int g_button_logical_w = 42;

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

#else

CAMLprim value caml_titlebar_window_ready(value v_unit) {
  (void)v_unit;
  return Val_bool(0);
}

CAMLprim value caml_native_titlebar_color_supported(value v_unit) {
  (void)v_unit;
  return Val_bool(1);
}

CAMLprim value caml_set_titlebar_theme(value v_dark, value v_bg, value v_fg) {
  (void)v_dark; (void)v_bg; (void)v_fg;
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

#endif
