/* Logical drive enumeration for the custom file dialog (Windows only). */

#include <caml/mlvalues.h>
#include <caml/alloc.h>
#include <caml/memory.h>

#ifdef _WIN32

#include <windows.h>

CAMLprim value caml_list_drives(value v_unit) {
  CAMLparam1(v_unit);
  CAMLlocal3(res, cons, s);
  DWORD mask;
  UINT old_mode;
  int i;

  res = Val_emptylist;
  mask = GetLogicalDrives();
  old_mode = SetErrorMode(SEM_FAILCRITICALERRORS | SEM_NOOPENFILEERRORBOX);
  /* Iterate backwards and prepend so the resulting list is A:..Z:. */
  for (i = 25; i >= 0; --i) {
    if (mask & (1u << i)) {
      char root[4];
      wchar_t wroot[4];
      UINT kind;
      root[0] = (char)('A' + i);
      root[1] = ':';
      root[2] = '\\';
      root[3] = 0;
      wroot[0] = (wchar_t)('A' + i);
      wroot[1] = L':';
      wroot[2] = L'\\';
      wroot[3] = 0;
      kind = GetDriveTypeW(wroot);
      if (kind == DRIVE_FIXED || kind == DRIVE_REMOVABLE ||
          kind == DRIVE_REMOTE || kind == DRIVE_RAMDISK) {
        s = caml_copy_string(root);
        cons = caml_alloc(2, 0);
        Store_field(cons, 0, s);
        Store_field(cons, 1, res);
        res = cons;
      }
    }
  }
  SetErrorMode(old_mode);
  CAMLreturn(res);
}

#else

CAMLprim value caml_list_drives(value v_unit) {
  CAMLparam1(v_unit);
  CAMLreturn(Val_emptylist);
}

#endif
