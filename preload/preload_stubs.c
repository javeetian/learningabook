/* Load a native DLL into the current process (Windows).
   Used by Preload before tsdl/bogue initialize, so symbols such as IMG_Load
   and TTF_OpenFont are available for ctypes default symbol lookup. */

#include <caml/mlvalues.h>
#include <caml/memory.h>

#ifdef _WIN32
#include <windows.h>
#include <stdlib.h>

CAMLprim value caml_preload_load_dll(value vpath) {
  CAMLparam1(vpath);
  const char *path = String_val(vpath);
  int len = MultiByteToWideChar(CP_UTF8, 0, path, -1, NULL, 0);
  if (len <= 0) CAMLreturn(Val_false);
  wchar_t *w = (wchar_t *)malloc((size_t)len * sizeof(wchar_t));
  if (!w) CAMLreturn(Val_false);
  int n = MultiByteToWideChar(CP_UTF8, 0, path, -1, w, len);
  HMODULE h = NULL;
  if (n > 0) h = LoadLibraryW(w);
  free(w);
  CAMLreturn(Val_bool(h != NULL));
}

#else

CAMLprim value caml_preload_load_dll(value vpath) {
  (void)vpath;
  return Val_false;
}

#endif
