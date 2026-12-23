/* Native system print dialog + GDI printing for one or more 24-bit BMP images. */

#include <caml/mlvalues.h>
#include <caml/alloc.h>
#include <caml/callback.h>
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

/* Prints each BMP file on its own page, scaled and centered within 90% of
   the printable area. Returns 1 on success, -1 when the user cancels the
   print dialog, 0 on error. */
static int print_bitmap_list(wchar_t **paths, int count, wchar_t *wtitle) {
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
    int result = (err == 0) ? -1 : 0;
    if (pd.hDevMode) GlobalFree(pd.hDevMode);
    if (pd.hDevNames) GlobalFree(pd.hDevNames);
    return result;
  }
  int result = 0;
  HDC hdcPrinter = pd.hDC;
  int prnW = GetDeviceCaps(hdcPrinter, HORZRES);
  int prnH = GetDeviceCaps(hdcPrinter, VERTRES);
  if (count > 0 && prnW > 0 && prnH > 0) {
    DOCINFOW di;
    ZeroMemory(&di, sizeof(di));
    di.cbSize = sizeof(di);
    di.lpszDocName = wtitle;
    if (StartDocW(hdcPrinter, &di) > 0) {
      int all_ok = 1;
      for (int i = 0; i < count && all_ok; i++) {
        HBITMAP hbm = (HBITMAP)LoadImageW(NULL, paths[i], IMAGE_BITMAP, 0, 0,
                                          LR_LOADFROMFILE | LR_CREATEDIBSECTION);
        if (!hbm) {
          all_ok = 0;
          break;
        }
        BITMAP bm;
        if (GetObjectW(hbm, sizeof(bm), &bm) == 0
            || bm.bmWidth <= 0 || bm.bmHeight <= 0) {
          DeleteObject(hbm);
          all_ok = 0;
          break;
        }
        HDC hdcMem = CreateCompatibleDC(hdcPrinter);
        HBITMAP old = (HBITMAP)SelectObject(hdcMem, hbm);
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
        if (StartPage(hdcPrinter) > 0) {
          RECT full;
          full.left = 0;
          full.top = 0;
          full.right = prnW;
          full.bottom = prnH;
          FillRect(hdcPrinter, &full, (HBRUSH)GetStockObject(WHITE_BRUSH));
          SetStretchBltMode(hdcPrinter, HALFTONE);
          SetBrushOrgEx(hdcPrinter, 0, 0, NULL);
          BOOL ok = StretchBlt(hdcPrinter, dx, dy, dw, dh, hdcMem,
                               0, 0, bm.bmWidth, bm.bmHeight, SRCCOPY);
          if (EndPage(hdcPrinter) <= 0 || !ok) all_ok = 0;
        } else {
          all_ok = 0;
        }
        SelectObject(hdcMem, old);
        DeleteDC(hdcMem);
        DeleteObject(hbm);
      }
      if (all_ok) {
        if (EndDoc(hdcPrinter) > 0) result = 1;
      } else {
        AbortDoc(hdcPrinter);
      }
    }
  }
  DeleteDC(hdcPrinter);
  if (pd.hDevMode) GlobalFree(pd.hDevMode);
  if (pd.hDevNames) GlobalFree(pd.hDevNames);
  return result;
}

/* Returns 1 on success, -1 when the user cancels, 0 on error. */
CAMLprim value caml_print_bitmap_file(value v_path, value v_title) {
  CAMLparam2(v_path, v_title);
  int result = 0;
  wchar_t *wpath = utf8_to_wide(String_val(v_path));
  wchar_t *wtitle = utf8_to_wide(String_val(v_title));
  if (wpath && wtitle) {
    wchar_t *paths[1] = { wpath };
    result = print_bitmap_list(paths, 1, wtitle);
  }
  free(wpath);
  free(wtitle);
  CAMLreturn(Val_int(result));
}

/* Multi-page variant: prints each BMP path in the OCaml string array on a
   separate page under one print job / dialog. */
CAMLprim value caml_print_bitmap_files(value v_paths, value v_title) {
  CAMLparam2(v_paths, v_title);
  int count = Is_block(v_paths) ? (int)Wosize_val(v_paths) : 0;
  int result = 0;
  wchar_t *wtitle = utf8_to_wide(String_val(v_title));
  wchar_t **paths = NULL;
  int alloc_ok = 1;
  if (count > 0) {
    paths = (wchar_t **)calloc((size_t)count, sizeof(wchar_t *));
    if (!paths) alloc_ok = 0;
  }
  if (alloc_ok && wtitle) {
    for (int i = 0; i < count; i++) {
      paths[i] = utf8_to_wide(String_val(Field(v_paths, i)));
      if (!paths[i]) {
        alloc_ok = 0;
        break;
      }
    }
    if (alloc_ok) result = print_bitmap_list(paths, count, wtitle);
  }
  if (paths) {
    for (int i = 0; i < count; i++) free(paths[i]);
    free(paths);
  }
  free(wtitle);
  CAMLreturn(Val_int(result));
}

/* Prints selected book pages via a callback that renders one page at a time
   into a temporary BMP path. The native dialog allows choosing all pages or
   a page range. Returns 1 on success, -1 on cancel, 0 on error. The callback
   returns "" (or raises) when a page cannot be rendered. */
CAMLprim value caml_print_pages_with(value v_total, value v_current,
                                     value v_render, value v_title) {
  CAMLparam4(v_total, v_current, v_render, v_title);
  CAMLlocal1(v_path);
  int total = Int_val(v_total);
  int current = Int_val(v_current);
  int result = 0;
  wchar_t *wtitle = utf8_to_wide(String_val(v_title));
  if (!wtitle || total <= 0) {
    free(wtitle);
    CAMLreturn(Val_int(0));
  }
  if (current < 1) current = 1;
  if (current > total) current = total;
  PRINTDLGEXW pd;
  PRINTPAGERANGE page_range_buf[64];
  ZeroMemory(&pd, sizeof(pd));
  ZeroMemory(page_range_buf, sizeof(page_range_buf));
  pd.lStructSize = sizeof(pd);
  HWND owner = GetActiveWindow();
  if (!owner) owner = GetForegroundWindow();
  pd.hwndOwner = owner;
  pd.Flags = PD_RETURNDC | PD_NOSELECTION;
  pd.nCopies = 1;
  pd.nMinPage = 1;
  pd.nMaxPage = total;
  pd.nMaxPageRanges = 64;
  pd.lpPageRanges = page_range_buf;
  pd.nStartPage = START_PAGE_GENERAL;
  HRESULT hr = PrintDlgExW(&pd);
  if (hr != S_OK) {
    result = (hr == S_FALSE) ? -1 : 0;
    if (pd.hDevMode) GlobalFree(pd.hDevMode);
    if (pd.hDevNames) GlobalFree(pd.hDevNames);
    if (pd.hDC) DeleteDC(pd.hDC);
    free(wtitle);
    CAMLreturn(Val_int(result));
  }
  if (pd.dwResultAction != PD_RESULT_PRINT) {
    if (pd.hDevMode) GlobalFree(pd.hDevMode);
    if (pd.hDevNames) GlobalFree(pd.hDevNames);
    if (pd.hDC) DeleteDC(pd.hDC);
    free(wtitle);
    CAMLreturn(Val_int(-1));
  }
  HDC hdcPrinter = pd.hDC;
  PRINTPAGERANGE fallback_range;
  PRINTPAGERANGE *ranges = NULL;
  int range_count = 0;
  if (pd.Flags & PD_PAGENUMS) {
    if (pd.lpPageRanges && pd.nPageRanges > 0) {
      ranges = pd.lpPageRanges;
      range_count = (int)pd.nPageRanges;
      if (range_count > 64) range_count = 64;
    }
  } else if (pd.Flags & PD_CURRENTPAGE) {
    fallback_range.nFromPage = (DWORD)current;
    fallback_range.nToPage = (DWORD)current;
    ranges = &fallback_range;
    range_count = 1;
  } else {
    fallback_range.nFromPage = 1;
    fallback_range.nToPage = (DWORD)total;
    ranges = &fallback_range;
    range_count = 1;
  }
  int prnW = GetDeviceCaps(hdcPrinter, HORZRES);
  int prnH = GetDeviceCaps(hdcPrinter, VERTRES);
  if (range_count > 0 && prnW > 0 && prnH > 0) {
    DOCINFOW di;
    ZeroMemory(&di, sizeof(di));
    di.cbSize = sizeof(di);
    di.lpszDocName = wtitle;
    if (StartDocW(hdcPrinter, &di) > 0) {
      int all_ok = 1;
      for (int ri = 0; ri < range_count && all_ok; ri++) {
        long from = (long)ranges[ri].nFromPage;
        long to = (long)ranges[ri].nToPage;
        if (from < 1) from = 1;
        if (to > total) to = total;
        for (long page = from; page <= to && all_ok; page++) {
        v_path = caml_callback_exn(v_render, Val_int(page));
        if (Is_exception_result(v_path)) {
          all_ok = 0;
          break;
        }
        wchar_t *wpath = utf8_to_wide(String_val(v_path));
        if (!wpath || wpath[0] == 0) {
          free(wpath);
          all_ok = 0;
          break;
        }
        HBITMAP hbm = (HBITMAP)LoadImageW(NULL, wpath, IMAGE_BITMAP, 0, 0,
                                          LR_LOADFROMFILE | LR_CREATEDIBSECTION);
        if (!hbm) {
          DeleteFileW(wpath);
          free(wpath);
          all_ok = 0;
          break;
        }
        BITMAP bm;
        if (GetObjectW(hbm, sizeof(bm), &bm) == 0
            || bm.bmWidth <= 0 || bm.bmHeight <= 0) {
          DeleteObject(hbm);
          DeleteFileW(wpath);
          free(wpath);
          all_ok = 0;
          break;
        }
        HDC hdcMem = CreateCompatibleDC(hdcPrinter);
        HBITMAP old = (HBITMAP)SelectObject(hdcMem, hbm);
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
        BOOL ok = FALSE;
        if (StartPage(hdcPrinter) > 0) {
          RECT full;
          full.left = 0;
          full.top = 0;
          full.right = prnW;
          full.bottom = prnH;
          FillRect(hdcPrinter, &full, (HBRUSH)GetStockObject(WHITE_BRUSH));
          SetStretchBltMode(hdcPrinter, HALFTONE);
          SetBrushOrgEx(hdcPrinter, 0, 0, NULL);
          ok = StretchBlt(hdcPrinter, dx, dy, dw, dh, hdcMem,
                          0, 0, bm.bmWidth, bm.bmHeight, SRCCOPY);
          if (EndPage(hdcPrinter) <= 0 || !ok) ok = FALSE;
        }
        SelectObject(hdcMem, old);
        DeleteDC(hdcMem);
        DeleteObject(hbm);
        DeleteFileW(wpath);
        free(wpath);
        if (!ok) all_ok = 0;
        }
      }
      if (all_ok) {
        if (EndDoc(hdcPrinter) > 0) result = 1;
      } else {
        AbortDoc(hdcPrinter);
      }
    }
  }
  DeleteDC(hdcPrinter);
  if (pd.hDevMode) GlobalFree(pd.hDevMode);
  if (pd.hDevNames) GlobalFree(pd.hDevNames);
  free(wtitle);
  CAMLreturn(Val_int(result));
}

#else

CAMLprim value caml_print_bitmap_file(value v_path, value v_title) {
  (void)v_path;
  (void)v_title;
  return Val_int(0);
}

CAMLprim value caml_print_bitmap_files(value v_paths, value v_title) {
  (void)v_paths;
  (void)v_title;
  return Val_int(0);
}

CAMLprim value caml_print_pages_with(value v_total, value v_current,
                                     value v_render, value v_title) {
  (void)v_total;
  (void)v_current;
  (void)v_render;
  (void)v_title;
  return Val_int(0);
}

#endif
