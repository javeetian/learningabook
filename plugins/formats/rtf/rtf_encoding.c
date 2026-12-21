/* Convert legacy single/multi-byte RTF code pages (GBK/CP936, CP1251, etc.)
   to UTF-8 using the Windows code page API. */

#include <caml/mlvalues.h>
#include <caml/alloc.h>
#include <caml/memory.h>
#include <stdlib.h>
#include <string.h>

#ifdef _WIN32
#include <windows.h>
#endif

CAMLprim value lab_rtf_convert_codepage(value vcp, value vs) {
  CAMLparam2(vcp, vs);
  int cp = Int_val(vcp);
  mlsize_t len = caml_string_length(vs);
  if (len == 0 || cp <= 0) {
    CAMLreturn(caml_alloc_string(0));
  }
#ifdef _WIN32
  const char *src = String_val(vs);
  int wlen = MultiByteToWideChar((UINT)cp, 0, src, (int)len, NULL, 0);
  if (wlen <= 0) {
    CAMLreturn(caml_alloc_string(0));
  }
  wchar_t *wbuf = (wchar_t *)malloc((size_t)wlen * sizeof(wchar_t));
  if (wbuf == NULL) {
    CAMLreturn(caml_alloc_string(0));
  }
  if (MultiByteToWideChar((UINT)cp, 0, src, (int)len, wbuf, wlen) <= 0) {
    free(wbuf);
    CAMLreturn(caml_alloc_string(0));
  }
  int ulen = WideCharToMultiByte(CP_UTF8, 0, wbuf, wlen, NULL, 0, NULL, NULL);
  if (ulen <= 0) {
    free(wbuf);
    CAMLreturn(caml_alloc_string(0));
  }
  value res = caml_alloc_string(ulen);
  char *dst = (char *)String_val(res);
  WideCharToMultiByte(CP_UTF8, 0, wbuf, wlen, dst, ulen, NULL, NULL);
  free(wbuf);
  CAMLreturn(res);
#else
  CAMLreturn(caml_alloc_string(0));
#endif
}
