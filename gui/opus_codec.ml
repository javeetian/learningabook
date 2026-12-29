(** Opus 编解码 OCaml 封装（动态加载 libopus-0.dll / libopus.so.0）。
    固定 8kHz 单声道、20ms（160 采样）帧；libopus 不可用时 available() 返回 false。 *)

type encoder
type decoder

external available_raw : unit -> bool = "caml_opus_available"
external encoder_create_raw : unit -> encoder option = "caml_opus_encoder_create"
external encoder_encode_raw : encoder -> string -> string =
  "caml_opus_encoder_encode"
external decoder_create_raw : unit -> decoder option = "caml_opus_decoder_create"
external decoder_decode_raw : decoder -> string -> string =
  "caml_opus_decoder_decode"

let available () = available_raw ()
let encoder_create () = try encoder_create_raw () with _ -> None
let decoder_create () = try decoder_create_raw () with _ -> None

let pcm_bytes_of_frame (samples : int array) : string =
  let n = min 160 (Array.length samples) in
  let b = Bytes.create 320 in
  let big = Sys.big_endian in
  for i = 0 to n - 1 do
    let s = max (-32768) (min 32767 samples.(i)) land 0xFFFF in
    let lo = Char.chr (s land 0xFF) and hi = Char.chr ((s lsr 8) land 0xFF) in
    if big then begin
      Bytes.set b (i * 2) hi;
      Bytes.set b (i * 2 + 1) lo
    end else begin
      Bytes.set b (i * 2) lo;
      Bytes.set b (i * 2 + 1) hi
    end
  done;
  Bytes.unsafe_to_string b

let frame_of_pcm_bytes (raw : string) : int array =
  let arr = Array.make 160 0 in
  let n = min 160 (String.length raw / 2) in
  let big = Sys.big_endian in
  for i = 0 to n - 1 do
    let b0 = Char.code raw.[i * 2] in
    let b1 = Char.code raw.[i * 2 + 1] in
    let v = if big then (b0 lsl 8) lor b1 else (b1 lsl 8) lor b0 in
    arr.(i) <- if v >= 32768 then v - 65536 else v
  done;
  arr

let encoder_encode (enc : encoder) (samples : int array) : string option =
  if Array.length samples <> 160 then None
  else
    let raw = encoder_encode_raw enc (pcm_bytes_of_frame samples) in
    if String.length raw = 0 then None else Some raw

let decoder_decode (dec : decoder) (packet : string) : int array option =
  let raw = decoder_decode_raw dec packet in
  if String.length raw = 0 then None
  else Some (frame_of_pcm_bytes raw)

(** 丢包隐藏（Opus PLC）：传入空包让 libopus 生成 concealment 帧 *)
let decoder_plc (dec : decoder) : int array option =
  let raw = decoder_decode_raw dec "" in
  if String.length raw = 0 then None
  else Some (frame_of_pcm_bytes raw)
