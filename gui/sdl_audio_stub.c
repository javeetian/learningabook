/* 动态加载 SDL2 音频子系统，提供课堂语音的采集/播放接口。
   与 sdl_drop_stub.c 相同，运行时从已加载的 SDL2 动态库解析符号，
   不额外增加链接期依赖（未初始化音频/无音频设备时返回失败由 OCaml 处理）。 */

#include <caml/alloc.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>
#include <stdint.h>
#include <stdio.h>
#include <string.h>

#ifdef _WIN32
#include <windows.h>
#define AUDIO_CALL __cdecl
#else
#include <dlfcn.h>
#define AUDIO_CALL
#endif

typedef struct SdlAudioSpec {
  int freq;
  uint16_t format;
  uint8_t channels;
  uint8_t silence;
  uint16_t samples;
  uint16_t padding;
  uint32_t size;
  void (*cb)(void *userdata, uint8_t *stream, int len);
  void *userdata;
} SdlAudioSpec;

typedef int (AUDIO_CALL *fn_init_subsystem)(uint32_t);
typedef const char *(AUDIO_CALL *fn_get_error)(void);
typedef uint32_t (AUDIO_CALL *fn_open_audio_device)(const char *, int,
                                                    const SdlAudioSpec *,
                                                    SdlAudioSpec *, int);
typedef void (AUDIO_CALL *fn_close_audio_device)(uint32_t);
typedef void (AUDIO_CALL *fn_pause_audio_device)(uint32_t, int);
typedef int (AUDIO_CALL *fn_queue_audio)(uint32_t, const void *, uint32_t);
typedef uint32_t (AUDIO_CALL *fn_dequeue_audio)(uint32_t, void *, uint32_t);
typedef uint32_t (AUDIO_CALL *fn_get_queued_audio_size)(uint32_t);
typedef void (AUDIO_CALL *fn_clear_queued_audio)(uint32_t);

#define SDL_INIT_AUDIO 0x00000010u
#define SDL_AUDIO_ALLOW_FREQ_CHANNELS (0x00000001u | 0x00000004u)
#define SDL_AUDIO_S16LSB 0x8010u
#define SDL_AUDIO_S16MSB 0x9010u

static int g_init_done = 0;
static int g_init_ok = 0;
static char g_error[256] = "";

static fn_init_subsystem p_init_subsystem = NULL;
static fn_get_error p_get_error = NULL;
static fn_open_audio_device p_open_audio_device = NULL;
static fn_close_audio_device p_close_audio_device = NULL;
static fn_pause_audio_device p_pause_audio_device = NULL;
static fn_queue_audio p_queue_audio = NULL;
static fn_dequeue_audio p_dequeue_audio = NULL;
static fn_get_queued_audio_size p_get_queued_audio_size = NULL;
static fn_clear_queued_audio p_clear_queued_audio = NULL;

static uint32_t g_out_dev = 0;
static int g_out_freq = 0;
static int g_out_channels = 0;
static int g_out_format = 0;
static uint32_t g_in_dev = 0;
static int g_in_freq = 0;
static int g_in_channels = 0;
static int g_in_format = 0;

static void set_err(const char *prefix, const char *detail) {
  if (detail && detail[0]) {
    snprintf(g_error, sizeof(g_error), "%s: %s", prefix, detail);
  } else {
    snprintf(g_error, sizeof(g_error), "%s", prefix);
  }
  g_error[sizeof(g_error) - 1] = 0;
}

static const char *sdl_error(void) {
  if (p_get_error) {
    const char *e = p_get_error();
    if (e && e[0]) return e;
  }
  return "unknown SDL audio error";
}

#ifdef _WIN32
static void *load_sdl_library(void) {
  HMODULE h = GetModuleHandleW(L"SDL2.dll");
  if (!h) h = LoadLibraryW(L"SDL2.dll");
  return (void *)h;
}
static void *load_symbol(void *lib, const char *name) {
  return (void *)GetProcAddress((HMODULE)lib, name);
}
#else
static void *load_sdl_library(void) {
  const char *candidates[] = {
      "libSDL2-2.0.so.0", "libSDL2.so", "libSDL2-2.0.0.dylib", "libSDL2.dylib",
      NULL};
  for (int i = 0; candidates[i]; ++i) {
    void *h = dlopen(candidates[i], RTLD_NOW | RTLD_GLOBAL);
    if (h) return h;
  }
  return dlopen(NULL, RTLD_NOW);
}
static void *load_symbol(void *lib, const char *name) {
  return lib ? dlsym(lib, name) : NULL;
}
#endif

static int ensure_audio(void) {
  if (g_init_done) return g_init_ok;
  g_init_done = 1;
  void *lib = load_sdl_library();
  if (!lib) {
    set_err("cannot load SDL2 library", NULL);
    return 0;
  }
  p_init_subsystem = (fn_init_subsystem)load_symbol(lib, "SDL_InitSubSystem");
  p_get_error = (fn_get_error)load_symbol(lib, "SDL_GetError");
  p_open_audio_device =
      (fn_open_audio_device)load_symbol(lib, "SDL_OpenAudioDevice");
  p_close_audio_device =
      (fn_close_audio_device)load_symbol(lib, "SDL_CloseAudioDevice");
  p_pause_audio_device =
      (fn_pause_audio_device)load_symbol(lib, "SDL_PauseAudioDevice");
  p_queue_audio = (fn_queue_audio)load_symbol(lib, "SDL_QueueAudio");
  p_dequeue_audio = (fn_dequeue_audio)load_symbol(lib, "SDL_DequeueAudio");
  p_get_queued_audio_size = (fn_get_queued_audio_size)load_symbol(
      lib, "SDL_GetQueuedAudioSize");
  p_clear_queued_audio =
      (fn_clear_queued_audio)load_symbol(lib, "SDL_ClearQueuedAudio");
  if (!p_init_subsystem || !p_get_error || !p_open_audio_device ||
      !p_close_audio_device || !p_pause_audio_device || !p_queue_audio ||
      !p_dequeue_audio || !p_get_queued_audio_size || !p_clear_queued_audio) {
    set_err("SDL2 audio symbols missing", NULL);
    return 0;
  }
  if (p_init_subsystem(SDL_INIT_AUDIO) != 0) {
    set_err("SDL audio init failed", sdl_error());
    return 0;
  }
  g_init_ok = 1;
  return 1;
}

static int is_s16_format(uint16_t f) {
  return f == SDL_AUDIO_S16LSB || f == SDL_AUDIO_S16MSB;
}

static uint32_t open_best(int is_capture, int *out_freq, int *out_channels,
                          int *out_format) {
  static const int candidates[][2] = {{8000, 1},  {16000, 1}, {48000, 2},
                                      {44100, 2}, {48000, 1}, {44100, 1}};
  const int n = (int)(sizeof(candidates) / sizeof(candidates[0]));
  for (int i = 0; i < n; ++i) {
    SdlAudioSpec desired;
    SdlAudioSpec obtained;
    memset(&desired, 0, sizeof(desired));
    memset(&obtained, 0, sizeof(obtained));
    desired.freq = candidates[i][0];
    desired.format = SDL_AUDIO_S16LSB;
    desired.channels = (uint8_t)candidates[i][1];
    desired.samples = 1024;
    desired.cb = NULL;
    desired.userdata = NULL;
    uint32_t dev = p_open_audio_device(
        NULL, is_capture ? 1 : 0, &desired, &obtained,
        SDL_AUDIO_ALLOW_FREQ_CHANNELS);
    if (dev != 0) {
      if (is_s16_format(obtained.format) && obtained.freq > 0 &&
          obtained.channels >= 1 && obtained.channels <= 2) {
        *out_freq = obtained.freq;
        *out_channels = (int)obtained.channels;
        *out_format = (int)obtained.format;
        p_pause_audio_device(dev, 0);
        return dev;
      }
      p_close_audio_device(dev);
    }
  }
  set_err(is_capture ? "cannot open microphone" : "cannot open audio output",
          sdl_error());
  return 0;
}

CAMLprim value caml_sdl_audio_init(value v_unit) {
  CAMLparam1(v_unit);
  int ok = ensure_audio() ? 1 : 0;
  CAMLreturn(Val_bool(ok));
}

CAMLprim value caml_sdl_audio_error(value v_unit) {
  CAMLparam1(v_unit);
  CAMLlocal1(res);
  res = caml_copy_string(g_error);
  CAMLreturn(res);
}

CAMLprim value caml_sdl_audio_open_capture(value v_unit) {
  CAMLparam1(v_unit);
  int ok = 0;
  if (ensure_audio()) {
    if (g_in_dev != 0) {
      p_close_audio_device(g_in_dev);
      g_in_dev = 0;
    }
    g_in_freq = 0;
    g_in_channels = 0;
    g_in_format = 0;
    g_in_dev = open_best(1, &g_in_freq, &g_in_channels, &g_in_format);
    ok = g_in_dev != 0;
  }
  CAMLreturn(Val_bool(ok));
}

CAMLprim value caml_sdl_audio_capture_info(value v_unit) {
  CAMLparam1(v_unit);
  CAMLlocal3(t, a, b);
  t = caml_alloc_tuple(3);
  a = Val_int(g_in_freq);
  b = Val_int(g_in_channels);
  Store_field(t, 0, a);
  Store_field(t, 1, b);
  Store_field(t, 2, Val_int(g_in_format));
  CAMLreturn(t);
}

CAMLprim value caml_sdl_audio_capture_read(value vbuf, value voff, value vlen) {
  CAMLparam3(vbuf, voff, vlen);
  int off = Int_val(voff);
  int len = Int_val(vlen);
  uint32_t got = 0;
  if (g_in_dev != 0 && len > 0) {
    got = p_dequeue_audio(g_in_dev, (uint8_t *)Bytes_val(vbuf) + off,
                          (uint32_t)len);
  }
  CAMLreturn(Val_int((int)got));
}

CAMLprim value caml_sdl_audio_close_capture(value v_unit) {
  CAMLparam1(v_unit);
  if (g_in_dev != 0) {
    p_close_audio_device(g_in_dev);
    g_in_dev = 0;
  }
  g_in_freq = 0;
  g_in_channels = 0;
  g_in_format = 0;
  CAMLreturn(Val_unit);
}

CAMLprim value caml_sdl_audio_open_playback(value v_unit) {
  CAMLparam1(v_unit);
  int ok = 0;
  if (ensure_audio()) {
    if (g_out_dev != 0) {
      p_close_audio_device(g_out_dev);
      g_out_dev = 0;
    }
    g_out_freq = 0;
    g_out_channels = 0;
    g_out_format = 0;
    g_out_dev = open_best(0, &g_out_freq, &g_out_channels, &g_out_format);
    ok = g_out_dev != 0;
  }
  CAMLreturn(Val_bool(ok));
}

CAMLprim value caml_sdl_audio_playback_info(value v_unit) {
  CAMLparam1(v_unit);
  CAMLlocal3(t, a, b);
  t = caml_alloc_tuple(3);
  a = Val_int(g_out_freq);
  b = Val_int(g_out_channels);
  Store_field(t, 0, a);
  Store_field(t, 1, b);
  Store_field(t, 2, Val_int(g_out_format));
  CAMLreturn(t);
}

CAMLprim value caml_sdl_audio_playback_queue(value vbuf, value voff,
                                             value vlen) {
  CAMLparam3(vbuf, voff, vlen);
  int off = Int_val(voff);
  int len = Int_val(vlen);
  int rc = -1;
  if (g_out_dev != 0 && len > 0) {
    rc = p_queue_audio(g_out_dev, (const uint8_t *)Bytes_val(vbuf) + off,
                       (uint32_t)len);
  } else if (len == 0) {
    rc = 0;
  }
  CAMLreturn(Val_int(rc));
}

CAMLprim value caml_sdl_audio_playback_queued(value v_unit) {
  CAMLparam1(v_unit);
  uint32_t n = 0;
  if (g_out_dev != 0) n = p_get_queued_audio_size(g_out_dev);
  CAMLreturn(Val_int((int)n));
}

CAMLprim value caml_sdl_audio_playback_clear(value v_unit) {
  CAMLparam1(v_unit);
  if (g_out_dev != 0) p_clear_queued_audio(g_out_dev);
  CAMLreturn(Val_unit);
}

CAMLprim value caml_sdl_audio_close_playback(value v_unit) {
  CAMLparam1(v_unit);
  if (g_out_dev != 0) {
    p_close_audio_device(g_out_dev);
    g_out_dev = 0;
  }
  g_out_freq = 0;
  g_out_channels = 0;
  g_out_format = 0;
  CAMLreturn(Val_unit);
}
