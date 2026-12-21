/* Set the Windows title bar of the SDL window to dark/light mode.
   Finds the visible top-level window of the current process whose title is
   "Learning A Book" (no SDL headers needed). */

#include <caml/mlvalues.h>

#ifdef _WIN32
#include <windows.h>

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

CAMLprim value caml_set_dark_titlebar(value v_dark) {
  HWND hwnd = NULL;
  EnumWindows(find_window_cb, (LPARAM)&hwnd);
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
  /* force the non-client frame to repaint */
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
  FreeLibrary(dwm);
  return Val_bool(SUCCEEDED(hr));
}

#else

CAMLprim value caml_set_dark_titlebar(value v_dark) {
  (void)v_dark;
  return Val_bool(0);
}

#endif
