/* Dynamic PDFium loader + OCaml C stubs for page rendering and bookmarks.
   PDFium is loaded at runtime from pdfium.dll next to the executable, so the
   OCaml executable does not need an import library at link time. */

#include <caml/mlvalues.h>
#include <caml/alloc.h>
#include <caml/memory.h>
#include <caml/fail.h>

#ifdef _WIN32

#include <windows.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#define STB_IMAGE_WRITE_IMPLEMENTATION
#include "stb_image_write.h"

typedef struct FS_SIZEF_ {
  float width;
  float height;
} FS_SIZEF;

typedef void (*fn_void_t)(void);
typedef void *(*fn_load_doc_t)(const char *, const char *);
typedef void (*fn_close_doc_t)(void *);
typedef int (*fn_page_count_t)(void *);
typedef int (*fn_page_size_by_index_t)(void *, int, FS_SIZEF *);
typedef void *(*fn_load_page_t)(void *, int);
typedef void (*fn_close_page_t)(void *);
typedef void *(*fn_bitmap_create_ex_t)(int, int, int, void *, int);
typedef void (*fn_bitmap_destroy_t)(void *);
typedef int (*fn_bitmap_fill_rect_t)(void *, int, int, int, int, unsigned long);
typedef void (*fn_render_page_bitmap_t)(void *, void *, int, int, int, int, int, int);
typedef unsigned long (*fn_last_error_t)(void);
typedef unsigned long (*fn_meta_text_t)(void *, const char *, void *, unsigned long);
typedef unsigned long (*fn_page_label_t)(void *, int, void *, unsigned long);
typedef void *(*fn_bookmark_child_t)(void *, void *);
typedef unsigned long (*fn_bookmark_title_t)(void *, void *, unsigned long);
typedef void *(*fn_bookmark_get_t)(void *, void *);
typedef void *(*fn_bookmark_action_t)(void *);
typedef unsigned long (*fn_action_type_t)(void *);
typedef void *(*fn_action_dest_t)(void *, void *);
typedef int (*fn_dest_page_t)(void *, void *);
typedef void *(*fn_text_load_page_t)(void *);
typedef void (*fn_text_close_page_t)(void *);
typedef int (*fn_text_count_chars_t)(void *);
typedef int (*fn_text_get_text_t)(void *, int, int, unsigned short *);
typedef int (*fn_text_get_char_box_t)(void *, int, double *, double *, double *, double *);

static HMODULE g_pdfium = NULL;
static int g_load_state = 0; /* 0 = not tried, 1 = loaded, -1 = unavailable */

static fn_void_t pInitLibrary = NULL;
static fn_load_doc_t pLoadDocument = NULL;
static fn_close_doc_t pCloseDocument = NULL;
static fn_page_count_t pGetPageCount = NULL;
static fn_page_size_by_index_t pGetPageSizeByIndexF = NULL;
static fn_load_page_t pLoadPage = NULL;
static fn_close_page_t pClosePage = NULL;
static fn_bitmap_create_ex_t pBitmapCreateEx = NULL;
static fn_bitmap_destroy_t pBitmapDestroy = NULL;
static fn_bitmap_fill_rect_t pBitmapFillRect = NULL;
static fn_render_page_bitmap_t pRenderPageBitmap = NULL;
static fn_last_error_t pGetLastError = NULL;
static fn_meta_text_t pGetMetaText = NULL;
static fn_page_label_t pGetPageLabel = NULL;
static fn_bookmark_child_t pBookmarkGetFirstChild = NULL;
static fn_bookmark_child_t pBookmarkGetNextSibling = NULL;
static fn_bookmark_title_t pBookmarkGetTitle = NULL;
static fn_bookmark_get_t pBookmarkGetDest = NULL;
static fn_bookmark_action_t pBookmarkGetAction = NULL;
static fn_action_type_t pActionGetType = NULL;
static fn_action_dest_t pActionGetDest = NULL;
static fn_dest_page_t pDestGetDestPageIndex = NULL;
static fn_text_load_page_t pTextLoadPage = NULL;
static fn_text_close_page_t pTextClosePage = NULL;
static fn_text_count_chars_t pTextCountChars = NULL;
static fn_text_get_text_t pTextGetText = NULL;
static fn_text_get_char_box_t pTextGetCharBox = NULL;

#define LOAD_REQ(var, type, name) \
  do { \
    var = (type)GetProcAddress(g_pdfium, name); \
    if (!var) return 0; \
  } while (0)

static int load_symbols(void) {
  LOAD_REQ(pInitLibrary, fn_void_t, "FPDF_InitLibrary");
  LOAD_REQ(pLoadDocument, fn_load_doc_t, "FPDF_LoadDocument");
  LOAD_REQ(pCloseDocument, fn_close_doc_t, "FPDF_CloseDocument");
  LOAD_REQ(pGetPageCount, fn_page_count_t, "FPDF_GetPageCount");
  LOAD_REQ(pGetPageSizeByIndexF, fn_page_size_by_index_t, "FPDF_GetPageSizeByIndexF");
  LOAD_REQ(pLoadPage, fn_load_page_t, "FPDF_LoadPage");
  LOAD_REQ(pClosePage, fn_close_page_t, "FPDF_ClosePage");
  LOAD_REQ(pBitmapCreateEx, fn_bitmap_create_ex_t, "FPDFBitmap_CreateEx");
  LOAD_REQ(pBitmapDestroy, fn_bitmap_destroy_t, "FPDFBitmap_Destroy");
  LOAD_REQ(pBitmapFillRect, fn_bitmap_fill_rect_t, "FPDFBitmap_FillRect");
  LOAD_REQ(pRenderPageBitmap, fn_render_page_bitmap_t, "FPDF_RenderPageBitmap");
  LOAD_REQ(pGetLastError, fn_last_error_t, "FPDF_GetLastError");
  LOAD_REQ(pGetMetaText, fn_meta_text_t, "FPDF_GetMetaText");
  LOAD_REQ(pBookmarkGetFirstChild, fn_bookmark_child_t, "FPDFBookmark_GetFirstChild");
  LOAD_REQ(pBookmarkGetNextSibling, fn_bookmark_child_t, "FPDFBookmark_GetNextSibling");
  LOAD_REQ(pBookmarkGetTitle, fn_bookmark_title_t, "FPDFBookmark_GetTitle");
  LOAD_REQ(pBookmarkGetDest, fn_bookmark_get_t, "FPDFBookmark_GetDest");
  LOAD_REQ(pBookmarkGetAction, fn_bookmark_action_t, "FPDFBookmark_GetAction");
  LOAD_REQ(pActionGetType, fn_action_type_t, "FPDFAction_GetType");
  LOAD_REQ(pActionGetDest, fn_action_dest_t, "FPDFAction_GetDest");
  LOAD_REQ(pDestGetDestPageIndex, fn_dest_page_t, "FPDFDest_GetDestPageIndex");
  LOAD_REQ(pTextLoadPage, fn_text_load_page_t, "FPDFText_LoadPage");
  LOAD_REQ(pTextClosePage, fn_text_close_page_t, "FPDFText_ClosePage");
  LOAD_REQ(pTextCountChars, fn_text_count_chars_t, "FPDFText_CountChars");
  LOAD_REQ(pTextGetText, fn_text_get_text_t, "FPDFText_GetText");
  LOAD_REQ(pTextGetCharBox, fn_text_get_char_box_t, "FPDFText_GetCharBox");
  pGetPageLabel = (fn_page_label_t)GetProcAddress(g_pdfium, "FPDF_GetPageLabel");
  return 1;
}

static int ensure_loaded(void) {
  if (g_load_state == 1) return 1;
  if (g_load_state == -1) return 0;
  g_pdfium = LoadLibraryA("pdfium.dll");
  if (!g_pdfium) {
    g_load_state = -1;
    return 0;
  }
  if (!load_symbols()) {
    FreeLibrary(g_pdfium);
    g_pdfium = NULL;
    g_load_state = -1;
    return 0;
  }
  pInitLibrary();
  g_load_state = 1;
  return 1;
}

static void ensure_loaded_or_fail(void) {
  if (!ensure_loaded()) {
    caml_failwith("PDFium library (pdfium.dll) not found or incomplete");
  }
}

static void *ptr_of_value(value v) {
  return (void *)(intptr_t)Long_val(v);
}

static value value_of_ptr(void *p) {
  return Val_long((intptr_t)p);
}

static void fail_pdfium(const char *prefix, unsigned long err) {
  char buf[256];
  if (err == 0) {
    snprintf(buf, sizeof(buf), "%s", prefix);
  } else {
    snprintf(buf, sizeof(buf), "%s (PDFium error %lu)", prefix, err);
  }
  caml_failwith(buf);
}

static value alloc_utf8_from_utf16le(const uint16_t *w, size_t bytes) {
  size_t units = bytes / 2;
  while (units > 0 && w[units - 1] == 0) units--;
  if (units == 0) return caml_alloc_string(0);
  int mlen = WideCharToMultiByte(CP_UTF8, 0, (const wchar_t *)w,
                                 (int)units, NULL, 0, NULL, NULL);
  if (mlen <= 0) return caml_alloc_string(0);
  value s = caml_alloc_string(mlen);
  WideCharToMultiByte(CP_UTF8, 0, (const wchar_t *)w,
                      (int)units, (char *)Bytes_val(s), mlen, NULL, NULL);
  return s;
}

CAMLprim value lab_pdfium_available(value unit) {
  (void)unit;
  return Val_bool(ensure_loaded());
}

CAMLprim value lab_pdfium_open(value vpath) {
  CAMLparam1(vpath);
  ensure_loaded_or_fail();
  void *doc = pLoadDocument(String_val(vpath), NULL);
  if (!doc) {
    unsigned long err = pGetLastError ? pGetLastError() : 1;
    fail_pdfium("Failed to open PDF", err);
  }
  CAMLreturn(value_of_ptr(doc));
}

CAMLprim value lab_pdfium_close(value vdoc) {
  CAMLparam1(vdoc);
  void *doc = ptr_of_value(vdoc);
  if (doc && ensure_loaded()) {
    pCloseDocument(doc);
  }
  CAMLreturn(Val_unit);
}

CAMLprim value lab_pdfium_page_count(value vdoc) {
  CAMLparam1(vdoc);
  ensure_loaded_or_fail();
  int n = pGetPageCount(ptr_of_value(vdoc));
  CAMLreturn(Val_int(n < 0 ? 0 : n));
}

CAMLprim value lab_pdfium_page_size(value vdoc, value vpage) {
  CAMLparam2(vdoc, vpage);
  CAMLlocal3(res, fw, fh);
  ensure_loaded_or_fail();
  FS_SIZEF sz;
  sz.width = 0;
  sz.height = 0;
  int page = Int_val(vpage);
  if (!pGetPageSizeByIndexF(ptr_of_value(vdoc), page, &sz)
      || sz.width <= 0.0f || sz.height <= 0.0f) {
    fail_pdfium("Failed to read PDF page size", pGetLastError ? pGetLastError() : 0);
  }
  fw = caml_copy_double((double)sz.width);
  fh = caml_copy_double((double)sz.height);
  res = caml_alloc_tuple(2);
  Store_field(res, 0, fw);
  Store_field(res, 1, fh);
  CAMLreturn(res);
}

CAMLprim value lab_pdfium_page_label(value vdoc, value vpage) {
  CAMLparam2(vdoc, vpage);
  ensure_loaded_or_fail();
  if (!pGetPageLabel) CAMLreturn(caml_alloc_string(0));
  int page = Int_val(vpage);
  void *doc = ptr_of_value(vdoc);
  unsigned long need = pGetPageLabel(doc, page, NULL, 0);
  if (need < 2) CAMLreturn(caml_alloc_string(0));
  uint16_t *buf = (uint16_t *)malloc(need + 2);
  if (!buf) caml_failwith("Out of memory");
  memset(buf, 0, need + 2);
  unsigned long got = pGetPageLabel(doc, page, buf, need);
  value res = alloc_utf8_from_utf16le(buf, (size_t)got);
  free(buf);
  CAMLreturn(res);
}

CAMLprim value lab_pdfium_meta(value vdoc, value vtag) {
  CAMLparam2(vdoc, vtag);
  ensure_loaded_or_fail();
  void *doc = ptr_of_value(vdoc);
  const char *tag = String_val(vtag);
  unsigned long need = pGetMetaText(doc, tag, NULL, 0);
  if (need < 2) CAMLreturn(caml_alloc_string(0));
  uint16_t *buf = (uint16_t *)malloc(need + 2);
  if (!buf) caml_failwith("Out of memory");
  memset(buf, 0, need + 2);
  unsigned long got = pGetMetaText(doc, tag, buf, need);
  value res = alloc_utf8_from_utf16le(buf, (size_t)got);
  free(buf);
  CAMLreturn(res);
}

CAMLprim value lab_pdfium_bookmark_first(value vdoc, value vparent) {
  CAMLparam2(vdoc, vparent);
  ensure_loaded_or_fail();
  void *bm = pBookmarkGetFirstChild(ptr_of_value(vdoc), ptr_of_value(vparent));
  CAMLreturn(value_of_ptr(bm));
}

CAMLprim value lab_pdfium_bookmark_next(value vdoc, value vbm) {
  CAMLparam2(vdoc, vbm);
  ensure_loaded_or_fail();
  void *bm = pBookmarkGetNextSibling(ptr_of_value(vdoc), ptr_of_value(vbm));
  CAMLreturn(value_of_ptr(bm));
}

CAMLprim value lab_pdfium_bookmark_title(value vbm) {
  CAMLparam1(vbm);
  ensure_loaded_or_fail();
  void *bm = ptr_of_value(vbm);
  if (!bm) CAMLreturn(caml_alloc_string(0));
  unsigned long need = pBookmarkGetTitle(bm, NULL, 0);
  if (need < 2) CAMLreturn(caml_alloc_string(0));
  uint16_t *buf = (uint16_t *)malloc(need + 2);
  if (!buf) caml_failwith("Out of memory");
  memset(buf, 0, need + 2);
  unsigned long got = pBookmarkGetTitle(bm, buf, need);
  value res = alloc_utf8_from_utf16le(buf, (size_t)got);
  free(buf);
  CAMLreturn(res);
}

CAMLprim value lab_pdfium_bookmark_page(value vdoc, value vbm) {
  CAMLparam2(vdoc, vbm);
  ensure_loaded_or_fail();
  void *doc = ptr_of_value(vdoc);
  void *bm = ptr_of_value(vbm);
  if (!bm) CAMLreturn(Val_int(-1));
  void *dest = pBookmarkGetDest(doc, bm);
  if (!dest) {
    void *act = pBookmarkGetAction(bm);
    if (act && pActionGetType(act) == 1 /* PDFACTION_GOTO */) {
      dest = pActionGetDest(doc, act);
    }
  }
  if (!dest) CAMLreturn(Val_int(-1));
  int page = pDestGetDestPageIndex(doc, dest);
  CAMLreturn(Val_int(page < 0 ? -1 : page));
}

CAMLprim value lab_pdfium_page_units(value vdoc, value vpage) {
  CAMLparam2(vdoc, vpage);
  ensure_loaded_or_fail();
  void *doc = ptr_of_value(vdoc);
  int page_index = Int_val(vpage);
  void *page = pLoadPage(doc, page_index);
  if (!page) CAMLreturn(caml_alloc_string(0));
  void *text_page = pTextLoadPage(page);
  if (!text_page) {
    pClosePage(page);
    CAMLreturn(caml_alloc_string(0));
  }
  int count = pTextCountChars(text_page);
  if (count <= 0) {
    pTextClosePage(text_page);
    pClosePage(page);
    CAMLreturn(caml_alloc_string(0));
  }
  if (count > 2000000) count = 2000000;
  unsigned short *buf = (unsigned short *)malloc(((size_t)count + 1) * sizeof(unsigned short));
  if (!buf) {
    pTextClosePage(text_page);
    pClosePage(page);
    caml_failwith("Out of memory while extracting PDF text");
  }
  memset(buf, 0, ((size_t)count + 1) * sizeof(unsigned short));
  int written = pTextGetText(text_page, 0, count, buf);
  if (written < 0) written = 0;
  if (written > count + 1) written = count + 1;
  while (written > 0 && buf[written - 1] == 0) written--;
  value res = caml_alloc_string((mlsize_t)written * 2);
  if (written > 0) {
    memcpy((char *)Bytes_val(res), buf, (size_t)written * 2);
  }
  free(buf);
  pTextClosePage(text_page);
  pClosePage(page);
  CAMLreturn(res);
}

CAMLprim value lab_pdfium_page_boxes(value vdoc, value vpage) {
  CAMLparam2(vdoc, vpage);
  ensure_loaded_or_fail();
  void *doc = ptr_of_value(vdoc);
  int page_index = Int_val(vpage);
  void *page = pLoadPage(doc, page_index);
  if (!page) CAMLreturn(caml_alloc_string(0));
  void *text_page = pTextLoadPage(page);
  if (!text_page) {
    pClosePage(page);
    CAMLreturn(caml_alloc_string(0));
  }
  int count = pTextCountChars(text_page);
  if (count <= 0) {
    pTextClosePage(text_page);
    pClosePage(page);
    CAMLreturn(caml_alloc_string(0));
  }
  if (count > 2000000) count = 2000000;
  value res = caml_alloc_string((mlsize_t)count * 4 * 8);
  char *dst = (char *)Bytes_val(res);
  for (int i = 0; i < count; i++) {
    double left = 0.0, right = 0.0, bottom = 0.0, top = 0.0;
    if (!pTextGetCharBox(text_page, i, &left, &right, &bottom, &top)) {
      left = right = bottom = top = 0.0;
    }
    char *p = dst + (size_t)i * 32;
    memcpy(p, &left, 8);
    memcpy(p + 8, &right, 8);
    memcpy(p + 16, &bottom, 8);
    memcpy(p + 24, &top, 8);
  }
  pTextClosePage(text_page);
  pClosePage(page);
  CAMLreturn(res);
}

CAMLprim value lab_pdfium_render(value vdoc, value vpage, value vmaxw, value vmaxh) {
  CAMLparam4(vdoc, vpage, vmaxw, vmaxh);
  CAMLlocal3(res, s, s2);
  ensure_loaded_or_fail();
  void *doc = ptr_of_value(vdoc);
  int page_index = Int_val(vpage);
  int max_w = Int_val(vmaxw);
  int max_h = Int_val(vmaxh);
  if (max_w < 1) max_w = 1;
  if (max_h < 1) max_h = 1;
  if (max_w > 8192) max_w = 8192;
  if (max_h > 8192) max_h = 8192;

  FS_SIZEF sz;
  sz.width = 0;
  sz.height = 0;
  if (!pGetPageSizeByIndexF(doc, page_index, &sz)
      || sz.width <= 0.0f || sz.height <= 0.0f) {
    fail_pdfium("Failed to read PDF page size", pGetLastError ? pGetLastError() : 0);
  }
  double sx = (double)max_w / (double)sz.width;
  double sy = (double)max_h / (double)sz.height;
  double scale = sx < sy ? sx : sy;
  int out_w = (int)((double)sz.width * scale + 0.5);
  int out_h = (int)((double)sz.height * scale + 0.5);
  if (out_w < 1) out_w = 1;
  if (out_h < 1) out_h = 1;
  long long pixels = (long long)out_w * (long long)out_h;
  if (pixels > 64LL * 1024LL * 1024LL) {
    caml_failwith("PDF page render size is too large");
  }

  void *page = pLoadPage(doc, page_index);
  if (!page) {
    fail_pdfium("Failed to load PDF page", pGetLastError ? pGetLastError() : 0);
  }
  uint8_t *buf = (uint8_t *)calloc((size_t)pixels, 4);
  if (!buf) {
    pClosePage(page);
    caml_failwith("Out of memory while rendering PDF page");
  }
  void *bitmap = pBitmapCreateEx(out_w, out_h, 4 /* FPDFBitmap_BGRA */,
                                 buf, out_w * 4);
  if (!bitmap) {
    free(buf);
    pClosePage(page);
    caml_failwith("Failed to create PDFium bitmap");
  }
  pBitmapFillRect(bitmap, 0, 0, out_w, out_h, 0xFFFFFFFFUL);
  pRenderPageBitmap(bitmap, page, 0, 0, out_w, out_h, 0, 1 /* FPDF_ANNOT */);
  pBitmapDestroy(bitmap);
  pClosePage(page);

  /* BGRA -> RGBA, opaque white background already filled */
  size_t count = (size_t)pixels;
  for (size_t i = 0; i < count; i++) {
    uint8_t b = buf[i * 4 + 0];
    uint8_t g = buf[i * 4 + 1];
    uint8_t r = buf[i * 4 + 2];
    buf[i * 4 + 0] = r;
    buf[i * 4 + 1] = g;
    buf[i * 4 + 2] = b;
    buf[i * 4 + 3] = 255;
  }

  int png_len = 0;
  unsigned char *png = stbi_write_png_to_mem(buf, (ptrdiff_t)out_w * 4,
                                             out_w, out_h, 4, &png_len);
  free(buf);
  if (!png || png_len <= 0) {
    if (png) free(png);
    caml_failwith("Failed to encode PDF page PNG");
  }
  s = caml_alloc_string(png_len);
  memcpy((char *)Bytes_val(s), png, (size_t)png_len);
  free(png);
  res = caml_alloc_tuple(3);
  Store_field(res, 0, s);
  Store_field(res, 1, Val_int(out_w));
  Store_field(res, 2, Val_int(out_h));
  CAMLreturn(res);
}

#else /* !_WIN32 */

CAMLprim value lab_pdfium_available(value unit) {
  (void)unit;
  return Val_false;
}
CAMLprim value lab_pdfium_open(value vpath) {
  (void)vpath;
  caml_failwith("PDFium backend is only available on Windows");
}
CAMLprim value lab_pdfium_close(value vdoc) { (void)vdoc; return Val_unit; }
CAMLprim value lab_pdfium_page_count(value vdoc) { (void)vdoc; return Val_int(0); }
CAMLprim value lab_pdfium_page_size(value vdoc, value vpage) {
  (void)vdoc; (void)vpage; caml_failwith("PDFium backend is only available on Windows");
}
CAMLprim value lab_pdfium_page_label(value vdoc, value vpage) {
  (void)vdoc; (void)vpage; return caml_alloc_string(0);
}
CAMLprim value lab_pdfium_meta(value vdoc, value vtag) {
  (void)vdoc; (void)vtag; return caml_alloc_string(0);
}
CAMLprim value lab_pdfium_bookmark_first(value vdoc, value vparent) {
  (void)vdoc; (void)vparent; return Val_int(0);
}
CAMLprim value lab_pdfium_bookmark_next(value vdoc, value vbm) {
  (void)vdoc; (void)vbm; return Val_int(0);
}
CAMLprim value lab_pdfium_bookmark_title(value vbm) {
  (void)vbm; return caml_alloc_string(0);
}
CAMLprim value lab_pdfium_bookmark_page(value vdoc, value vbm) {
  (void)vdoc; (void)vbm; return Val_int(-1);
}
CAMLprim value lab_pdfium_page_units(value vdoc, value vpage) {
  (void)vdoc; (void)vpage; return caml_alloc_string(0);
}
CAMLprim value lab_pdfium_page_boxes(value vdoc, value vpage) {
  (void)vdoc; (void)vpage; return caml_alloc_string(0);
}
CAMLprim value lab_pdfium_render(value vdoc, value vpage, value vmaxw, value vmaxh) {
  (void)vdoc; (void)vpage; (void)vmaxw; (void)vmaxh;
  caml_failwith("PDFium backend is only available on Windows");
}

#endif
