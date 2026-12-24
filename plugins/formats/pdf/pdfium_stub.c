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

#include <zlib.h>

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

typedef struct FS_MATRIX_ {
  float a;
  float b;
  float c;
  float d;
  float e;
  float f;
} FS_MATRIX;

typedef int (*fn_page_count_objects_t)(void *);
typedef void *(*fn_page_get_object_t)(void *, int);
typedef int (*fn_obj_get_type_t)(void *);
typedef int (*fn_obj_get_bounds_t)(void *, float *, float *, float *, float *);
typedef int (*fn_form_count_objects_t)(void *);
typedef void *(*fn_form_get_object_t)(void *, unsigned long);
typedef int (*fn_obj_get_matrix_t)(void *, FS_MATRIX *);
typedef int (*fn_page_get_rotation_t)(void *);

typedef struct FS_RECTF_ {
  float left;
  float top;
  float right;
  float bottom;
} FS_RECTF;

typedef int (*fn_link_enumerate_t)(void *page, int *start_pos, void **link_annot);
typedef int (*fn_link_get_annot_rect_t)(void *link_annot, FS_RECTF *rect);
typedef void *(*fn_link_get_t)(void *doc_or_link, void *link);
typedef void *(*fn_link_action_t)(void *link);
typedef unsigned long (*fn_action_uri_t)(void *doc, void *action, void *buffer,
                                         unsigned long buflen);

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
static fn_page_count_objects_t pPageCountObjects = NULL;
static fn_page_get_object_t pPageGetObject = NULL;
static fn_obj_get_type_t pObjGetType = NULL;
static fn_obj_get_bounds_t pObjGetBounds = NULL;
static fn_form_count_objects_t pFormCountObjects = NULL;
static fn_form_get_object_t pFormGetObject = NULL;
static fn_obj_get_matrix_t pObjGetMatrix = NULL;
static fn_page_get_rotation_t pPageGetRotation = NULL;
static fn_link_enumerate_t pLinkEnumerate = NULL;
static fn_link_get_annot_rect_t pLinkGetAnnotRect = NULL;
static fn_link_get_t pLinkGetDest = NULL;
static fn_link_action_t pLinkGetAction = NULL;
static fn_action_uri_t pActionGetUriPath = NULL;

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
  pPageCountObjects = (fn_page_count_objects_t)GetProcAddress(g_pdfium, "FPDFPage_CountObjects");
  pPageGetObject = (fn_page_get_object_t)GetProcAddress(g_pdfium, "FPDFPage_GetObject");
  pObjGetType = (fn_obj_get_type_t)GetProcAddress(g_pdfium, "FPDFPageObj_GetType");
  pObjGetBounds = (fn_obj_get_bounds_t)GetProcAddress(g_pdfium, "FPDFPageObj_GetBounds");
  pFormCountObjects = (fn_form_count_objects_t)GetProcAddress(g_pdfium, "FPDFFormObj_CountObjects");
  pFormGetObject = (fn_form_get_object_t)GetProcAddress(g_pdfium, "FPDFFormObj_GetObject");
  pObjGetMatrix = (fn_obj_get_matrix_t)GetProcAddress(g_pdfium, "FPDFPageObj_GetMatrix");
  pPageGetRotation = (fn_page_get_rotation_t)GetProcAddress(g_pdfium, "FPDFPage_GetRotation");
  pLinkEnumerate = (fn_link_enumerate_t)GetProcAddress(g_pdfium, "FPDFLink_Enumerate");
  pLinkGetAnnotRect = (fn_link_get_annot_rect_t)GetProcAddress(g_pdfium, "FPDFLink_GetAnnotRect");
  pLinkGetDest = (fn_link_get_t)GetProcAddress(g_pdfium, "FPDFLink_GetDest");
  pLinkGetAction = (fn_link_action_t)GetProcAddress(g_pdfium, "FPDFLink_GetAction");
  pActionGetUriPath = (fn_action_uri_t)GetProcAddress(g_pdfium, "FPDFAction_GetURIPath");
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

static void *open_pdfium_document(const char *path, const char *password) {
  void *doc = pLoadDocument(path, password);
  if (!doc) {
    unsigned long err = pGetLastError ? pGetLastError() : 1;
    if (err == 4 /* FPDF_ERR_PASSWORD */) {
      caml_failwith("PDF_PASSWORD_REQUIRED");
    }
    fail_pdfium("Failed to open PDF", err);
  }
  return doc;
}

CAMLprim value lab_pdfium_open(value vpath) {
  CAMLparam1(vpath);
  ensure_loaded_or_fail();
  void *doc = open_pdfium_document(String_val(vpath), NULL);
  CAMLreturn(value_of_ptr(doc));
}

CAMLprim value lab_pdfium_open_password(value vpath, value vpass) {
  CAMLparam2(vpath, vpass);
  ensure_loaded_or_fail();
  const char *pass = String_val(vpass);
  void *doc = open_pdfium_document(String_val(vpath),
                                   (pass && pass[0]) ? pass : NULL);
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

#define MAX_KEEP_IMAGE_RECTS 64

typedef struct page_image_rect_s {
  float x0, y0, x1, y1; /* page coordinates, origin bottom-left */
} page_image_rect;

static void page_matrix_mul(const float p[6], const float m[6], float out[6]) {
  out[0] = p[0] * m[0] + p[2] * m[1];
  out[1] = p[1] * m[0] + p[3] * m[1];
  out[2] = p[0] * m[2] + p[2] * m[3];
  out[3] = p[1] * m[2] + p[3] * m[3];
  out[4] = p[0] * m[4] + p[2] * m[5] + p[4];
  out[5] = p[1] * m[4] + p[3] * m[5] + p[5];
}

static int page_matrix_is_identity(const float m[6]) {
  return m[0] == 1.0f && m[1] == 0.0f && m[2] == 0.0f &&
         m[3] == 1.0f && m[4] == 0.0f && m[5] == 0.0f;
}

/* Collect bounding boxes of large image objects (in page coordinates). Small
   images (icons/rasterized glyphs) are not preserved so they follow the theme
   mapping as well. Recurses into form XObjects with accumulated transforms. */
static void collect_keep_image_rects(void *obj, int depth, const float pm[6],
                                     page_image_rect *rects, int *nrects,
                                     float min_area) {
  if (!obj || depth > 8) return;
  int typ = pObjGetType ? pObjGetType(obj) : 0;
  if (typ == 3) {
    float l = 0, b = 0, r = 0, t = 0;
    if (pObjGetBounds && pObjGetBounds(obj, &l, &b, &r, &t)) {
      float x0, y0, x1, y1;
      if (page_matrix_is_identity(pm)) {
        x0 = l; y0 = b; x1 = r; y1 = t;
      } else {
        float xs[4], ys[4];
        const float cx[4] = {l, l, r, r};
        const float cy[4] = {b, t, b, t};
        for (int k = 0; k < 4; k++) {
          xs[k] = pm[0] * cx[k] + pm[2] * cy[k] + pm[4];
          ys[k] = pm[1] * cx[k] + pm[3] * cy[k] + pm[5];
        }
        x0 = xs[0]; x1 = xs[0]; y0 = ys[0]; y1 = ys[0];
        for (int k = 1; k < 4; k++) {
          if (xs[k] < x0) x0 = xs[k];
          if (xs[k] > x1) x1 = xs[k];
          if (ys[k] < y0) y0 = ys[k];
          if (ys[k] > y1) y1 = ys[k];
        }
      }
      if (x1 > x0 && y1 > y0 && (x1 - x0) * (y1 - y0) >= min_area &&
          *nrects < MAX_KEEP_IMAGE_RECTS) {
        page_image_rect *rc = &rects[(*nrects)++];
        rc->x0 = x0; rc->y0 = y0; rc->x1 = x1; rc->y1 = y1;
      }
    }
  } else if (typ == 5 && pFormCountObjects && pFormGetObject) {
    int n = pFormCountObjects(obj);
    if (n <= 0) return;
    if (n > 4096) n = 4096;
    float child_pm[6];
    FS_MATRIX m;
    if (pObjGetMatrix && pObjGetMatrix(obj, &m)) {
      float fm[6] = {m.a, m.b, m.c, m.d, m.e, m.f};
      page_matrix_mul(pm, fm, child_pm);
    } else {
      memcpy(child_pm, pm, sizeof(child_pm));
    }
    for (int i = 0; i < n; i++) {
      void *ch = pFormGetObject(obj, (unsigned long)i);
      collect_keep_image_rects(ch, depth + 1, child_pm, rects, nrects, min_area);
    }
  }
}

static uint8_t theme_clamp_u8(double v) {
  if (v <= 0.0) return 0;
  if (v >= 1.0) return 255;
  return (uint8_t)(v * 255.0 + 0.5);
}

static void png_put_be32(unsigned char *p, uint32_t v) {
  p[0] = (unsigned char)(v >> 24);
  p[1] = (unsigned char)(v >> 16);
  p[2] = (unsigned char)(v >> 8);
  p[3] = (unsigned char)(v & 0xFF);
}

static unsigned char *png_chunk(unsigned char *p, const char *type,
                                const unsigned char *data, uint32_t len) {
  png_put_be32(p, len);
  memcpy(p + 4, type, 4);
  if (len > 0) memcpy(p + 8, data, len);
  uLong c = crc32(0L, Z_NULL, 0);
  c = crc32(c, (const Bytef *)(p + 4), 4 + len);
  png_put_be32(p + 8 + len, (uint32_t)c);
  return p + 12 + len;
}

/* Encode RGBA pixels as PNG using zlib level 1 with the Up row filter.
   PDF page images are mostly white with text, so a fixed filter plus fast
   native deflate is dramatically faster than stb_image_write's built-in
   compressor while remaining lossless. */
static unsigned char *encode_png_rgba(const unsigned char *buf, int w, int h,
                                      int *out_len) {
  size_t row_bytes = (size_t)w * 4;
  size_t raw_len = (row_bytes + 1) * (size_t)h;
  unsigned char *raw = (unsigned char *)malloc(raw_len);
  if (!raw) return NULL;
  for (int y = 0; y < h; y++) {
    const unsigned char *cur = buf + (size_t)y * row_bytes;
    const unsigned char *prev = y > 0 ? cur - row_bytes : NULL;
    unsigned char *dst = raw + (size_t)y * (row_bytes + 1);
    dst[0] = 2; /* Up filter */
    if (prev) {
      for (size_t i = 0; i < row_bytes; i++)
        dst[1 + i] = (unsigned char)(cur[i] - prev[i]);
    } else {
      memcpy(dst + 1, cur, row_bytes);
    }
  }
  uLongf zcap = compressBound((uLong)raw_len);
  unsigned char *z = (unsigned char *)malloc((size_t)zcap);
  if (!z) { free(raw); return NULL; }
  if (compress2(z, &zcap, raw, (uLong)raw_len, 1) != Z_OK) {
    free(z); free(raw); return NULL;
  }
  free(raw);
  size_t zlen = (size_t)zcap;
  size_t total = 8 + (12 + 13) + (12 + zlen) + 12;
  unsigned char *out = (unsigned char *)malloc(total);
  if (!out) { free(z); return NULL; }
  static const unsigned char sig[8] = {137,80,78,71,13,10,26,10};
  memcpy(out, sig, 8);
  unsigned char *p = out + 8;
  unsigned char ihdr[13];
  png_put_be32(ihdr, (uint32_t)w);
  png_put_be32(ihdr + 4, (uint32_t)h);
  ihdr[8] = 8;  /* bit depth */
  ihdr[9] = 6;  /* RGBA */
  ihdr[10] = 0; /* compression */
  ihdr[11] = 0; /* filter */
  ihdr[12] = 0; /* interlace */
  p = png_chunk(p, "IHDR", ihdr, 13);
  p = png_chunk(p, "IDAT", z, (uint32_t)zlen);
  p = png_chunk(p, "IEND", NULL, 0);
  free(z);
  *out_len = (int)(p - out);
  return out;
}

/* Render one page into a PNG buffer. When theme_pixels is non-NULL it must
   point to 6 bytes: background R,G,B followed by foreground R,G,B. The pixel
   transform maps white to the theme background and black to the theme
   foreground while preserving per-pixel chroma (so colored content keeps its
   hue). Returns a malloc'ed PNG in *out_png. */
static void render_page_png(void *doc, int page_index, int max_w, int max_h,
                            const unsigned char *theme_pixels,
                            unsigned char **out_png, int *out_len,
                            int *out_w_ptr, int *out_h_ptr) {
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

  page_image_rect keep_rects[MAX_KEEP_IMAGE_RECTS];
  int n_keep_rects = 0;
  if (theme_pixels && pPageGetRotation && pPageCountObjects &&
      pPageGetObject && pObjGetType && pObjGetBounds) {
    int rot = pPageGetRotation(page);
    if (rot == 0) {
      float page_area = sz.width * sz.height;
      float min_area = page_area * 0.02f;
      if (min_area < 1.0f) min_area = 1.0f;
      int nobj = pPageCountObjects(page);
      float ident[6] = {1.0f, 0.0f, 0.0f, 1.0f, 0.0f, 0.0f};
      for (int i = 0; i < nobj; i++) {
        void *obj = pPageGetObject(page, i);
        collect_keep_image_rects(obj, 0, ident, keep_rects, &n_keep_rects,
                                 min_area);
      }
    }
  }
  pBitmapDestroy(bitmap);
  pClosePage(page);

  uint8_t *keep_mask = NULL;
  if (theme_pixels && n_keep_rects > 0) {
    for (int ri = 0; ri < n_keep_rects; ri++) {
      const page_image_rect *rc = &keep_rects[ri];
      float nx0 = rc->x0 / sz.width;
      float nx1 = rc->x1 / sz.width;
      float ny0 = (sz.height - rc->y1) / sz.height;
      float ny1 = (sz.height - rc->y0) / sz.height;
      if (nx0 < 0.0f) nx0 = 0.0f;
      if (nx1 > 1.0f) nx1 = 1.0f;
      if (ny0 < 0.0f) ny0 = 0.0f;
      if (ny1 > 1.0f) ny1 = 1.0f;
      int rx0 = (int)(nx0 * out_w + 0.5f);
      int rx1 = (int)(nx1 * out_w + 0.5f);
      int ry0 = (int)(ny0 * out_h + 0.5f);
      int ry1 = (int)(ny1 * out_h + 0.5f);
      if (rx0 < 0) rx0 = 0;
      if (ry0 < 0) ry0 = 0;
      if (rx1 > out_w) rx1 = out_w;
      if (ry1 > out_h) ry1 = out_h;
      if (rx1 <= rx0 || ry1 <= ry0) continue;
      /* Measure colorfulness: preserve colorful photos/artwork as-is, but
         keep grayscale/scan images themed (e.g. dark background). */
      long long area = (long long)(rx1 - rx0) * (long long)(ry1 - ry0);
      int step = 1;
      while (area / ((long long)step * step) > 4096) step++;
      int samples = 0, colorful = 0;
      for (int yy = ry0; yy < ry1; yy += step) {
        for (int xx = rx0; xx < rx1; xx += step) {
          const uint8_t *p = buf + ((size_t)yy * out_w + xx) * 4;
          int b0 = p[0], g0 = p[1], r0 = p[2];
          int mx = r0 > g0 ? r0 : g0;
          if (b0 > mx) mx = b0;
          int mn = r0 < g0 ? r0 : g0;
          if (b0 < mn) mn = b0;
          if (mx - mn >= 24) colorful++;
          samples++;
        }
      }
      if (samples > 0 && (double)colorful / (double)samples >= 0.08) {
        if (!keep_mask) {
          keep_mask = (uint8_t *)calloc((size_t)pixels, 1);
          if (!keep_mask) break;
        }
        for (int yy = ry0; yy < ry1; yy++) {
          memset(keep_mask + (size_t)yy * out_w + rx0, 1,
                 (size_t)(rx1 - rx0));
        }
      }
    }
  }

  size_t count = (size_t)pixels;
  if (theme_pixels) {
    /* BGRA -> RGBA with luminance/chroma mapping to theme colors. Pixels in
       preserved image regions keep their original colors. */
    double bg_r = theme_pixels[0] / 255.0;
    double bg_g = theme_pixels[1] / 255.0;
    double bg_b = theme_pixels[2] / 255.0;
    double fg_r = theme_pixels[3] / 255.0;
    double fg_g = theme_pixels[4] / 255.0;
    double fg_b = theme_pixels[5] / 255.0;
    for (size_t i = 0; i < count; i++) {
      if (keep_mask && keep_mask[i]) {
        uint8_t b0 = buf[i * 4 + 0];
        uint8_t g0 = buf[i * 4 + 1];
        uint8_t r0 = buf[i * 4 + 2];
        buf[i * 4 + 0] = r0;
        buf[i * 4 + 1] = g0;
        buf[i * 4 + 2] = b0;
        buf[i * 4 + 3] = 255;
        continue;
      }
      double r = buf[i * 4 + 2] / 255.0;
      double g = buf[i * 4 + 1] / 255.0;
      double b = buf[i * 4 + 0] / 255.0;
      double y = 0.299 * r + 0.587 * g + 0.114 * b;
      if (y < 0.0) y = 0.0;
      else if (y > 1.0) y = 1.0;
      double nr = fg_r * (1.0 - y) + bg_r * y + (r - y);
      double ng = fg_g * (1.0 - y) + bg_g * y + (g - y);
      double nb = fg_b * (1.0 - y) + bg_b * y + (b - y);
      buf[i * 4 + 0] = theme_clamp_u8(nr);
      buf[i * 4 + 1] = theme_clamp_u8(ng);
      buf[i * 4 + 2] = theme_clamp_u8(nb);
      buf[i * 4 + 3] = 255;
    }
    free(keep_mask);
  } else {
    /* BGRA -> RGBA, opaque white background already filled. */
    for (size_t i = 0; i < count; i++) {
      uint8_t b = buf[i * 4 + 0];
      uint8_t g = buf[i * 4 + 1];
      uint8_t r = buf[i * 4 + 2];
      buf[i * 4 + 0] = r;
      buf[i * 4 + 1] = g;
      buf[i * 4 + 2] = b;
      buf[i * 4 + 3] = 255;
    }
  }

  int png_len = 0;
  unsigned char *png = encode_png_rgba(buf, out_w, out_h, &png_len);
  free(buf);
  if (!png || png_len <= 0) {
    if (png) free(png);
    caml_failwith("Failed to encode PDF page PNG");
  }
  *out_png = png;
  *out_len = png_len;
  *out_w_ptr = out_w;
  *out_h_ptr = out_h;
}

CAMLprim value lab_pdfium_render(value vdoc, value vpage, value vmaxw, value vmaxh) {
  CAMLparam4(vdoc, vpage, vmaxw, vmaxh);
  CAMLlocal3(res, s, s2);
  ensure_loaded_or_fail();
  unsigned char *png = NULL;
  int png_len = 0, out_w = 0, out_h = 0;
  render_page_png(ptr_of_value(vdoc), Int_val(vpage),
                  Int_val(vmaxw), Int_val(vmaxh), NULL,
                  &png, &png_len, &out_w, &out_h);
  s = caml_alloc_string(png_len);
  memcpy((char *)Bytes_val(s), png, (size_t)png_len);
  free(png);
  res = caml_alloc_tuple(3);
  Store_field(res, 0, s);
  Store_field(res, 1, Val_int(out_w));
  Store_field(res, 2, Val_int(out_h));
  CAMLreturn(res);
}

CAMLprim value lab_pdfium_render_theme(value vdoc, value vpage, value vmaxw,
                                       value vmaxh, value vtheme) {
  CAMLparam5(vdoc, vpage, vmaxw, vmaxh, vtheme);
  CAMLlocal3(res, s, s2);
  ensure_loaded_or_fail();
  const unsigned char *theme = (const unsigned char *)String_val(vtheme);
  unsigned char *png = NULL;
  int png_len = 0, out_w = 0, out_h = 0;
  render_page_png(ptr_of_value(vdoc), Int_val(vpage),
                  Int_val(vmaxw), Int_val(vmaxh), theme,
                  &png, &png_len, &out_w, &out_h);
  s = caml_alloc_string(png_len);
  memcpy((char *)Bytes_val(s), png, (size_t)png_len);
  free(png);
  res = caml_alloc_tuple(3);
  Store_field(res, 0, s);
  Store_field(res, 1, Val_int(out_w));
  Store_field(res, 2, Val_int(out_h));
  CAMLreturn(res);
}

/* Extract link annotations of one page into a binary blob:
   each record is [uint8 kind][int32 target_or_uri_len][float64 x0][y0][x1][y1]
   followed (for kind=2 URI) by uri_len bytes of UTF-8 URI.
   kind 1 = internal Goto page index, kind 2 = external URI. */
CAMLprim value lab_pdfium_page_links(value vdoc, value vpage) {
  CAMLparam2(vdoc, vpage);
  ensure_loaded_or_fail();
  if (!pLinkEnumerate || !pLinkGetAnnotRect || !pLinkGetDest ||
      !pLinkGetAction || !pActionGetType || !pActionGetDest ||
      !pDestGetDestPageIndex || !pActionGetUriPath || !pGetPageSizeByIndexF) {
    CAMLreturn(caml_alloc_string(0));
  }
  void *doc = ptr_of_value(vdoc);
  int page_index = Int_val(vpage);
  FS_SIZEF sz;
  sz.width = 0;
  sz.height = 0;
  if (!pGetPageSizeByIndexF(doc, page_index, &sz) ||
      sz.width <= 0.0f || sz.height <= 0.0f) {
    CAMLreturn(caml_alloc_string(0));
  }
  void *page = pLoadPage(doc, page_index);
  if (!page) CAMLreturn(caml_alloc_string(0));

  char *buf = NULL;
  size_t len = 0;
  size_t cap = 0;
  int start_pos = 0;
  void *link = NULL;
  int guard = 0;
  while (guard++ < 10000) {
    int prev_pos = start_pos;
    link = NULL;
    if (!pLinkEnumerate(page, &start_pos, &link)) break;
    if (!link) {
      if (start_pos <= prev_pos) break;
      continue;
    }
    if (start_pos <= prev_pos) start_pos = prev_pos + 1;

    FS_RECTF rect;
    memset(&rect, 0, sizeof(rect));
    if (!pLinkGetAnnotRect(link, &rect)) continue;

    int kind = 0;
    int target = -1;
    char *uri = NULL;
    size_t uri_len = 0;

    void *dest = pLinkGetDest(doc, link);
    void *act = pLinkGetAction(link);
    if (dest) {
      int p = pDestGetDestPageIndex(doc, dest);
      if (p >= 0) {
        kind = 1;
        target = p;
      }
    }
    if (kind == 0 && act) {
      unsigned long typ = pActionGetType(act);
      if (typ == 3 /* PDFACTION_URI */) {
        unsigned long need = pActionGetUriPath(doc, act, NULL, 0);
        if (need > 1 && need < 65536) {
          char *ub = (char *)malloc((size_t)need + 1);
          if (ub) {
            memset(ub, 0, (size_t)need + 1);
            unsigned long got = pActionGetUriPath(doc, act, ub, need);
            size_t n = (size_t)(got < need ? got : need);
            while (n > 0 && ub[n - 1] == 0) n--;
            if (n > 0) {
              uri = ub;
              uri_len = n;
              kind = 2;
            } else {
              free(ub);
            }
          }
        }
      } else if (typ == 1 /* PDFACTION_GOTO */) {
        void *d2 = pActionGetDest(doc, act);
        if (d2) {
          int p = pDestGetDestPageIndex(doc, d2);
          if (p >= 0) {
            kind = 1;
            target = p;
          }
        }
      }
    }
    if (kind != 0) {
      float left = rect.left, right = rect.right;
      float top = rect.top, bottom = rect.bottom;
      if (right < left) {
        float t = left; left = right; right = t;
      }
      if (top < bottom) {
        float t = top; top = bottom; bottom = t;
      }
      double x0 = (double)left / (double)sz.width;
      double x1 = (double)right / (double)sz.width;
      double y0 = ((double)sz.height - (double)top) / (double)sz.height;
      double y1 = ((double)sz.height - (double)bottom) / (double)sz.height;
      if (x0 < 0.0) x0 = 0.0;
      if (y0 < 0.0) y0 = 0.0;
      if (x1 > 1.0) x1 = 1.0;
      if (y1 > 1.0) y1 = 1.0;
      if (x1 > x0 && y1 > y0) {
        size_t rec_len = 37 + (kind == 2 ? uri_len : 0);
        if (len + rec_len > cap) {
          size_t new_cap = cap ? cap * 2 : 256;
          while (new_cap < len + rec_len) new_cap *= 2;
          char *nb = (char *)realloc(buf, new_cap);
          if (nb) {
            buf = nb;
            cap = new_cap;
          }
        }
        if (len + rec_len <= cap) {
          char *p = buf + len;
          memset(p, 0, rec_len);
          p[0] = (char)kind;
          int32_t iv = (kind == 1) ? (int32_t)target : (int32_t)uri_len;
          memcpy(p + 1, &iv, 4);
          memcpy(p + 5, &x0, 8);
          memcpy(p + 13, &y0, 8);
          memcpy(p + 21, &x1, 8);
          memcpy(p + 29, &y1, 8);
          if (kind == 2 && uri && uri_len > 0) {
            memcpy(p + 37, uri, uri_len);
          }
          len += rec_len;
        }
      }
    }
    if (uri) free(uri);
  }
  pClosePage(page);
  value res = caml_alloc_string(len);
  if (len > 0 && buf) memcpy(Bytes_val(res), buf, len);
  free(buf);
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
CAMLprim value lab_pdfium_open_password(value vpath, value vpass) {
  (void)vpath; (void)vpass;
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
CAMLprim value lab_pdfium_page_links(value vdoc, value vpage) {
  (void)vdoc; (void)vpage; return caml_alloc_string(0);
}
CAMLprim value lab_pdfium_render(value vdoc, value vpage, value vmaxw, value vmaxh) {
  (void)vdoc; (void)vpage; (void)vmaxw; (void)vmaxh;
  caml_failwith("PDFium backend is only available on Windows");
}
CAMLprim value lab_pdfium_render_theme(value vdoc, value vpage, value vmaxw,
                                       value vmaxh, value vtheme) {
  (void)vdoc; (void)vpage; (void)vmaxw; (void)vmaxh; (void)vtheme;
  caml_failwith("PDFium backend is only available on Windows");
}

#endif
