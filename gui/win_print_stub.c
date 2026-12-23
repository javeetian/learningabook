/* Native system print dialog + GDI printing for a 24-bit BMP image. */

#include <caml/mlvalues.h>
#include <caml/alloc.h>
#include <caml/memory.h>
#include <stdlib.h>

#ifdef _WIN32

#include <windows.h>
#include <commdlg.h>

static wchar_t *utf8_to_wide(const char *s) {
  int units = MultiByteToWideChar(CP_UTF8, 0, s, -1, NULL, 0);
  if (units <= 0) return NULL;
  wchar_t *out = (wchar_t *)malloc((size_t)units * sizeof(wchar_t));
  if (!out) return NULL;
  if (MultiByteToWideChar(CP_UTF8, 0, s, -1, out, units) <= 0) {
    free(out);
    return NULL;
  }
  return out;
}

/* Returns 1 on success, -1 when the user cancels, 0 on error. */
CAMLprim value caml_print_bitmap_file(value v_path, value v_title) {
  CAMLparam2(v_path, v_title);
  int result = 0;
  wchar_t *wpath = utf8_to_wide(String_val(v_path));
  wchar_t *wtitle = utf8_to_wide(String_val(v_title));
  if (!wpath || !wtitle) {
    free(wpath);
    free(wtitle);
    CAMLreturn(Val_int(0));
  }
  PRINTDLGW pd;
  ZeroMemory(&pd, sizeof(pd));
  pd.lStructSize = sizeof(pd);
  HWND owner = GetActiveWindow();
  if (!owner) owner = GetForegroundWindow();
  pd.hwndOwner = owner;
  pd.Flags = PD_RETURNDC | PD_NOPAGENUMS | PD_NOSELECTION;
  pd.nCopies = 1;
  if (!PrintDlgW(&pd)) {
    DWORD err = CommDlgExtendedError();
    result = (err == 0) ? -1 : 0;
  } else {
    HDC hdcPrinter = pd.hDC;
    HBITMAP hbm = (HBITMAP)LoadImageW(NULL, wpath, IMAGE_BITMAP, 0, 0,
                                      LR_LOADFROMFILE | LR_CREATEDIBSECTION);
    if (!hbm) {
      result = 0;
    } else {
      BITMAP bm;
      if (GetObjectW(hbm, sizeof(bm), &bm) == 0
          || bm.bmWidth <= 0 || bm.bmHeight <= 0) {
        result = 0;
      } else {
        HDC hdcMem = CreateCompatibleDC(hdcPrinter);
        HBITMAP old = (HBITMAP)SelectObject(hdcMem, hbm);
        int prnW = GetDeviceCaps(hdcPrinter, HORZRES);
        int prnH = GetDeviceCaps(hdcPrinter, VERTRES);
        if (prnW <= 0 || prnH <= 0) {
          result = 0;
        } else {
          double availW = (double)prnW * 0.90;
          double availH = (double)prnH * 0.90;
          double sx = availW / (double)bm.bmWidth;
          double sy = availH / (double)bm.bmHeight;
          double scale = sx < sy ? sx : sy;
          int dw = (int)((double)bm.bmWidth * scale + 0.5);
          int dh = (int)((double)bm.bmHeight * scale + 0.5);
          if (dw < 1) dw = 1;
          if (dh < 1) dh = 1;
          int dx = (prnW - dw) / 2;
          int dy = (prnH - dh) / 2;
          DOCINFOW di;
          ZeroMemory(&di, sizeof(di));
          di.cbSize = sizeof(di);
          di.lpszDocName = wtitle;
          if (StartDocW(hdcPrinter, &di) > 0) {
            if (StartPage(hdcPrinter) > 0) {
              RECT full;
              full.left = 0;
              full.top = 0;
              full.right = prnW;
              full.bottom = prnH;
              FillRect(hdcPrinter, &full,
                       (HBRUSH)GetStockObject(WHITE_BRUSH));
              SetStretchBltMode(hdcPrinter, HALFTONE);
              SetBrushOrgEx(hdcPrinter, 0, 0, NULL);
              BOOL ok = StretchBlt(hdcPrinter, dx, dy, dw, dh, hdcMem,
                                   0, 0, bm.bmWidth, bm.bmHeight, SRCCOPY);
              if (EndPage(hdcPrinter) > 0) {
                if (ok && EndDoc(hdcPrinter) > 0) result = 1;
                else result = 0;
              } else {
                AbortDoc(hdcPrinter);
                result = 0;
              }
            } else {
              AbortDoc(hdcPrinter);
              result = 0;
            }
          }
        }
        SelectObject(hdcMem, old);
        DeleteDC(hdcMem);
      }
      DeleteObject(hbm);
    }
    DeleteDC(hdcPrinter);
    if (pd.hDevMode) GlobalFree(pd.hDevMode);
    if (pd.hDevNames) GlobalFree(pd.hDevNames);
  }
  free(wpath);
  free(wtitle);
  CAMLreturn(Val_int(result));
}

#else

CAMLprim value caml_print_bitmap_file(value v_path, value v_title) {
  (void)v_path;
  (void)v_title;
  return Val_int(0);
}

#endif
