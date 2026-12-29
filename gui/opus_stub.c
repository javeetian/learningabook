/* 动态加载 libopus（Opus 编解码器），提供 8kHz 单声道 VOIP 编码/解码。
   与 sdl_audio_stub.c 相同，运行时解析符号；未安装 libopus 时 available 返回 false，
   应用自动回退 G.711 μ-law。 */

#include <caml/alloc.h>
#include <caml/custom.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>
#include <stdint.h>
#include <string.h>

#ifdef _WIN32
#include <windows.h>
#define OPUS_CALL __cdecl
#else
#include <dlfcn.h>
#define OPUS_CALL
#endif

typedef struct OpusEncoder OpusEncoder;
typedef struct OpusDecoder OpusDecoder;

typedef OpusEncoder *(OPUS_CALL *fn_encoder_create)(int, int, int, int *);
typedef int (OPUS_CALL *fn_encode)(OpusEncoder *, const int16_t *, int,
                                   unsigned char *, int);
typedef void (OPUS_CALL *fn_encoder_destroy)(OpusEncoder *);
typedef int (OPUS_CALL *fn_encoder_ctl)(OpusEncoder *, int, ...);
typedef OpusDecoder *(OPUS_CALL *fn_decoder_create)(int, int, int *);
typedef int (OPUS_CALL *fn_decode)(OpusDecoder *, const unsigned char *, int,
                                   int16_t *, int, int);
typedef void (OPUS_CALL *fn_decoder_destroy)(OpusDecoder *);

#define OPUS_APPLICATION_VOIP 2048
#define OPUS_SET_BITRATE 4002
#define OPUS_SET_VBR 4006
#define OPUS_SET_COMPLEXITY 4010
#define OPUS_SET_PACKET_LOSS_PERC 4014
#define OPUS_SET_INBAND_FEC 4042
#define OPUS_SET_DTX 4040

static int g_opus_checked = 0;
static int g_opus_ok = 0;

static fn_encoder_create p_encoder_create = NULL;
static fn_encode p_encode = NULL;
static fn_encoder_destroy p_encoder_destroy = NULL;
static fn_encoder_ctl p_encoder_ctl = NULL;
static fn_decoder_create p_decoder_create = NULL;
static fn_decode p_decode = NULL;
static fn_decoder_destroy p_decoder_destroy = NULL;

static void *load_opus_library(void) {
#ifdef _WIN32
  HMODULE h = GetModuleHandleW(L"libopus-0.dll");
  if (!h) h = LoadLibraryW(L"libopus-0.dll");
  return (void *)h;
#else
  const char *candidates[] = {"libopus.so.0", "libopus.so",
                              "libopus.0.dylib", "libopus.dylib", NULL};
  for (int i = 0; candidates[i]; ++i) {
    void *h = dlopen(candidates[i], RTLD_NOW | RTLD_GLOBAL);
    if (h) return h;
  }
  return NULL;
#endif
}

static void *load_opus_symbol(void *lib, const char *name) {
#ifdef _WIN32
  return (void *)GetProcAddress((HMODULE)lib, name);
#else
  return lib ? dlsym(lib, name) : NULL;
#endif
}

static int ensure_opus(void) {
  if (g_opus_checked) return g_opus_ok;
  g_opus_checked = 1;
  void *lib = load_opus_library();
  if (!lib) return 0;
  p_encoder_create =
      (fn_encoder_create)load_opus_symbol(lib, "opus_encoder_create");
  p_encode = (fn_encode)load_opus_symbol(lib, "opus_encode");
  p_encoder_destroy =
      (fn_encoder_destroy)load_opus_symbol(lib, "opus_encoder_destroy");
  p_encoder_ctl =
      (fn_encoder_ctl)load_opus_symbol(lib, "opus_encoder_ctl");
  p_decoder_create =
      (fn_decoder_create)load_opus_symbol(lib, "opus_decoder_create");
  p_decode = (fn_decode)load_opus_symbol(lib, "opus_decode");
  p_decoder_destroy =
      (fn_decoder_destroy)load_opus_symbol(lib, "opus_decoder_destroy");
  if (!p_encoder_create || !p_encode || !p_encoder_destroy ||
      !p_decoder_create || !p_decode || !p_decoder_destroy) {
    return 0;
  }
  g_opus_ok = 1;
  return 1;
}

struct opus_box {
  void *ptr;
};

static void encoder_finalize(value v) {
  struct opus_box *b = (struct opus_box *)Data_custom_val(v);
  if (b->ptr && p_encoder_destroy) {
    p_encoder_destroy((OpusEncoder *)b->ptr);
    b->ptr = NULL;
  }
}

static void decoder_finalize(value v) {
  struct opus_box *b = (struct opus_box *)Data_custom_val(v);
  if (b->ptr && p_decoder_destroy) {
    p_decoder_destroy((OpusDecoder *)b->ptr);
    b->ptr = NULL;
  }
}

static struct custom_operations encoder_ops = {
    "labb.opus.encoder", encoder_finalize, custom_compare_default,
    custom_hash_default, custom_serialize_default,
    custom_deserialize_default, custom_compare_ext_default,
    custom_fixed_length_default};

static struct custom_operations decoder_ops = {
    "labb.opus.decoder", decoder_finalize, custom_compare_default,
    custom_hash_default, custom_serialize_default,
    custom_deserialize_default, custom_compare_ext_default,
    custom_fixed_length_default};

CAMLprim value caml_opus_available(value v_unit) {
  CAMLparam1(v_unit);
  CAMLreturn(Val_bool(ensure_opus()));
}

CAMLprim value caml_opus_encoder_create(value v_unit) {
  CAMLparam1(v_unit);
  CAMLlocal3(res, box, some);
  if (!ensure_opus()) CAMLreturn(Val_int(0));
  int err = 0;
  OpusEncoder *enc = p_encoder_create(8000, 1, OPUS_APPLICATION_VOIP, &err);
  if (!enc || err != 0) CAMLreturn(Val_int(0));
  if (p_encoder_ctl) {
    p_encoder_ctl(enc, OPUS_SET_BITRATE, 16000);
    p_encoder_ctl(enc, OPUS_SET_VBR, 1);
    p_encoder_ctl(enc, OPUS_SET_COMPLEXITY, 5);
    p_encoder_ctl(enc, OPUS_SET_PACKET_LOSS_PERC, 10);
    p_encoder_ctl(enc, OPUS_SET_INBAND_FEC, 1);
    p_encoder_ctl(enc, OPUS_SET_DTX, 1);
  }
  box = caml_alloc_custom(&encoder_ops, sizeof(struct opus_box), 0, 1);
  ((struct opus_box *)Data_custom_val(box))->ptr = enc;
  some = caml_alloc(1, 0);
  Store_field(some, 0, box);
  CAMLreturn(some);
}

CAMLprim value caml_opus_encoder_encode(value v_enc, value v_pcm) {
  CAMLparam2(v_enc, v_pcm);
  CAMLlocal1(res);
  struct opus_box *box = (struct opus_box *)Data_custom_val(v_enc);
  if (!ensure_opus() || !box->ptr || caml_string_length(v_pcm) != 320)
    CAMLreturn(caml_copy_string(""));
  unsigned char out[1024];
  int n = p_encode((OpusEncoder *)box->ptr,
                   (const int16_t *)String_val(v_pcm), 160, out, 1024);
  if (n <= 0) CAMLreturn(caml_copy_string(""));
  res = caml_alloc_string(n);
  memcpy(Bytes_val(res), out, n);
  CAMLreturn(res);
}

CAMLprim value caml_opus_decoder_create(value v_unit) {
  CAMLparam1(v_unit);
  CAMLlocal2(box, some);
  if (!ensure_opus()) CAMLreturn(Val_int(0));
  int err = 0;
  OpusDecoder *dec = p_decoder_create(8000, 1, &err);
  if (!dec || err != 0) CAMLreturn(Val_int(0));
  box = caml_alloc_custom(&decoder_ops, sizeof(struct opus_box), 0, 1);
  ((struct opus_box *)Data_custom_val(box))->ptr = dec;
  some = caml_alloc(1, 0);
  Store_field(some, 0, box);
  CAMLreturn(some);
}

CAMLprim value caml_opus_decoder_decode(value v_dec, value v_data) {
  CAMLparam2(v_dec, v_data);
  CAMLlocal1(res);
  struct opus_box *box = (struct opus_box *)Data_custom_val(v_dec);
  if (!ensure_opus() || !box->ptr) CAMLreturn(caml_copy_string(""));
  int len = (int)caml_string_length(v_data);
  const unsigned char *data =
      len > 0 ? (const unsigned char *)String_val(v_data) : NULL;
  int16_t out[160];
  memset(out, 0, sizeof(out));
  int n = p_decode((OpusDecoder *)box->ptr, data, len, out, 160, 0);
  if (n < 0) CAMLreturn(caml_copy_string(""));
  res = caml_alloc_string(320);
  memset(Bytes_val(res), 0, 320);
  int copy = n > 160 ? 160 : n;
  if (copy > 0) memcpy(Bytes_val(res), out, (size_t)copy * 2);
  CAMLreturn(res);
}
