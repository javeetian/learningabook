/* Dynamic SDL2 drag-and-drop watcher.
   Resolves SDL_AddEventWatch/SDL_free/SDL_EventState from the already loaded
   SDL2.dll at runtime so no extra link-time dependency is required. */

#include <caml/mlvalues.h>
#include <caml/alloc.h>
#include <caml/memory.h>
#include <string.h>

#ifdef _WIN32

#include <windows.h>

#ifndef SDL_DROPFILE
#define SDL_DROPFILE 0x1000u
#endif

typedef int (__cdecl *sdl_event_filter)(void *, void *);
typedef int (__cdecl *sdl_add_event_watch_fn)(sdl_event_filter, void *);
typedef void (__cdecl *sdl_free_fn)(void *);
typedef unsigned char (__cdecl *sdl_event_state_fn)(unsigned int, int);

static sdl_free_fn g_sdl_free = NULL;
static int g_registered = 0;
static volatile LONG g_drop_flag = 0;
static char g_drop_path[4096];

/* SDL_DropEvent layout on SDL2:
   Uint32 type; Uint32 timestamp; char *file; Uint32 windowID; */
static int __cdecl drop_filter(void *userdata, void *ev) {
  (void)userdata;
  if (ev && *(unsigned int *)ev == SDL_DROPFILE) {
    char *file = *(char **)((char *)ev + 8);
    if (file && file[0]) {
      size_t i = 0;
      for (; i + 1 < sizeof(g_drop_path) && file[i]; ++i) {
        g_drop_path[i] = file[i];
      }
      g_drop_path[i] = 0;
      InterlockedExchange(&g_drop_flag, 1);
    }
    if (g_sdl_free && file) g_sdl_free(file);
  }
  return 0;
}

CAMLprim value caml_init_drop_watch(value v_unit) {
  (void)v_unit;
  if (g_registered) return Val_bool(1);
  HMODULE h = GetModuleHandleW(L"SDL2.dll");
  if (!h) h = LoadLibraryW(L"SDL2.dll");
  if (!h) return Val_bool(0);
  sdl_add_event_watch_fn add_watch =
      (sdl_add_event_watch_fn)(void *)GetProcAddress(h, "SDL_AddEventWatch");
  g_sdl_free = (sdl_free_fn)(void *)GetProcAddress(h, "SDL_free");
  sdl_event_state_fn set_state =
      (sdl_event_state_fn)(void *)GetProcAddress(h, "SDL_EventState");
  if (!add_watch) return Val_bool(0);
  if (set_state) set_state(SDL_DROPFILE, 1);
  if (add_watch(drop_filter, NULL) != 0) return Val_bool(0);
  g_registered = 1;
  return Val_bool(1);
}

CAMLprim value caml_poll_drop_file(value v_unit) {
  CAMLparam1(v_unit);
  CAMLlocal1(res);
  if (InterlockedCompareExchange(&g_drop_flag, 0, 0) != 0) {
    if (InterlockedExchange(&g_drop_flag, 0) != 0) {
      res = caml_copy_string(g_drop_path);
      g_drop_path[0] = 0;
      CAMLreturn(res);
    }
  }
  res = caml_copy_string("");
  CAMLreturn(res);
}

#else

CAMLprim value caml_init_drop_watch(value v_unit) {
  (void)v_unit;
  return Val_bool(0);
}

CAMLprim value caml_poll_drop_file(value v_unit) {
  (void)v_unit;
  return caml_copy_string("");
}

#endif
