(** SDL2 音频设备 OCaml 封装（动态加载 sdl_audio_stub.c）。
    仅负责设备打开/采集读取/播放队列；编解码、抖动缓冲与混音在 Classroom_audio/Classroom_voice。 *)

type device_info = {
  di_freq : int;
  di_channels : int;
  di_format : int;
}

external init : unit -> bool = "caml_sdl_audio_init"
external error : unit -> string = "caml_sdl_audio_error"
external open_capture : unit -> bool = "caml_sdl_audio_open_capture"
external capture_info : unit -> int * int * int = "caml_sdl_audio_capture_info"
external capture_read : bytes -> int -> int -> int =
  "caml_sdl_audio_capture_read"
external close_capture : unit -> unit = "caml_sdl_audio_close_capture"
external open_playback : unit -> bool = "caml_sdl_audio_open_playback"
external playback_info : unit -> int * int * int =
  "caml_sdl_audio_playback_info"
external playback_queue : bytes -> int -> int -> int =
  "caml_sdl_audio_playback_queue"
external playback_queued : unit -> int = "caml_sdl_audio_playback_queued"
external playback_clear : unit -> unit = "caml_sdl_audio_playback_clear"
external close_playback : unit -> unit = "caml_sdl_audio_close_playback"

let info_of_triple (freq, channels, format) =
  { di_freq = freq; di_channels = max 1 channels; di_format = format }

let capture_device_info () = info_of_triple (capture_info ())
let playback_device_info () = info_of_triple (playback_info ())

(** SDL AUDIO_S16MSB=0x9010；其他按小端处理 *)
let is_big_endian_format (fmt : int) = fmt = 0x9010

let playback_big_endian () =
  let d = playback_device_info () in
  is_big_endian_format d.di_format

let capture_big_endian () =
  let d = capture_device_info () in
  is_big_endian_format d.di_format
