(** 课堂实时语音纯逻辑：G.711 μ-law 编解码、UDP 音频帧头、抖动缓冲与 PCM 混音/重采样。
    不依赖 GUI、音频设备或套接字，便于单元测试。 *)

let sample_rate = 8000
let frame_samples = 160          (* 20ms @ 8kHz *)
let frame_ms = 20
let codec_pcmu = 1
let codec_opus = 2
let protocol_version = 1
let magic = "LABA"
let header_size = 64
let token_bytes = 16
let speaker_bytes = 32
let max_payload_bytes = 1024

let flag_hello = 1
let flag_vad = 2
let flag_end = 4
let flag_encrypted = 8

let codec_to_string c =
  if c = codec_opus then "opus" else "pcmu"

let codec_of_string s =
  match String.lowercase_ascii (String.trim s) with
  | "opus" -> codec_opus
  | _ -> codec_pcmu

type frame = {
  af_codec : int;
  af_flags : int;
  af_seq : int;
  af_ts_ms : int;
  af_token : string;
  af_speaker : string;
  af_payload : string;
}

type audio_packet = {
  ap_codec : int;
  ap_payload : string;
}

let set_u32 (b : bytes) (off : int) (v : int) : unit =
  Bytes.set b off (Char.chr ((v lsr 24) land 0xff));
  Bytes.set b (off + 1) (Char.chr ((v lsr 16) land 0xff));
  Bytes.set b (off + 2) (Char.chr ((v lsr 8) land 0xff));
  Bytes.set b (off + 3) (Char.chr (v land 0xff))

let get_u32 (s : string) (off : int) : int =
  ((Char.code s.[off] lsl 24)
   lor (Char.code s.[off + 1] lsl 16)
   lor (Char.code s.[off + 2] lsl 8)
   lor Char.code s.[off + 3]) land 0xFFFFFFFF

let clean_cstring (s : string) (off : int) (max_len : int) : string =
  let n = ref 0 in
  while !n < max_len && s.[off + !n] <> '\000' do incr n done;
  String.sub s off !n

let encode_frame (f : frame) : string option =
  let token = f.af_token in
  let speaker = f.af_speaker in
  let payload = f.af_payload in
  if String.length token = 0 || String.length token > token_bytes then None
  else if String.length speaker = 0 || String.length speaker > speaker_bytes then None
  else if f.af_codec <> codec_pcmu && f.af_codec <> codec_opus then None
  else if String.length payload > max_payload_bytes then None
  else begin
    let b = Bytes.make (header_size + String.length payload) '\000' in
    Bytes.blit_string magic 0 b 0 4;
    Bytes.set b 4 (Char.chr protocol_version);
    Bytes.set b 5 (Char.chr f.af_codec);
    Bytes.set b 6 (Char.chr (f.af_flags land 0xff));
    Bytes.set b 7 (Char.chr (String.length speaker));
    set_u32 b 8 f.af_seq;
    set_u32 b 12 f.af_ts_ms;
    Bytes.blit_string token 0 b 16 (String.length token);
    Bytes.blit_string speaker 0 b 32 (String.length speaker);
    Bytes.blit_string payload 0 b header_size (String.length payload);
    Some (Bytes.unsafe_to_string b)
  end

(** 中继转发前清除发送者 token，避免泄露给同房间其他成员。 *)
let strip_token (raw : string) : string =
  if String.length raw < header_size then raw
  else
    let b = Bytes.of_string raw in
    for i = 16 to 31 do Bytes.set b i '\000' done;
    Bytes.unsafe_to_string b

let decode_frame (s : string) : frame option =
  if String.length s < header_size then None
  else if String.sub s 0 4 <> magic then None
  else if Char.code s.[4] <> protocol_version then None
  else
    let codec = Char.code s.[5] in
    if codec <> codec_pcmu && codec <> codec_opus then None
    else
      let flags = Char.code s.[6] in
      let speaker_len = Char.code s.[7] in
      if speaker_len = 0 || speaker_len > speaker_bytes then None
      else
        (* 转发后的帧 token 可被清空；发送端 encode_frame 仍要求非空 token *)
        let token = clean_cstring s 16 token_bytes in
        let speaker = String.sub s 32 speaker_len in
        let payload =
          String.sub s header_size (String.length s - header_size)
        in
        if String.length payload > max_payload_bytes then None
        else
          Some {
            af_codec = codec;
            af_flags = flags;
            af_seq = get_u32 s 8;
            af_ts_ms = get_u32 s 12;
            af_token = token;
            af_speaker = speaker;
            af_payload = payload;
          }

(** 加密帧 AAD：绑定 codec/flags/seq/ts/speaker（不含 token，中继会清零 token）。 *)
let frame_aad (f : frame) : string =
  Printf.sprintf "LABA1:%d:%d:%d:%d:%s"
    f.af_codec f.af_flags f.af_seq f.af_ts_ms f.af_speaker

(* ── G.711 μ-law（PCMU） ── *)

let bias = 0x84
let clip = 32635

(** 16-bit 线性 PCM 采样 -> μ-law 字节（0..255） *)
let encode_ulaw_sample (sample : int) : int =
  let sign = if sample < 0 then 0x80 else 0 in
  let mag = if sample < 0 then -sample else sample in
  let mag = if mag > clip then clip else mag in
  let mag = mag + bias in
  let exponent = ref 7 in
  let mask = ref 0x4000 in
  while !exponent > 0 && (mag land !mask) = 0 do
    decr exponent;
    mask := !mask lsr 1
  done;
  let mantissa = (mag lsr (!exponent + 3)) land 0x0F in
  ((sign lor (!exponent lsl 4) lor mantissa) lxor 0xFF) land 0xFF

(** μ-law 字节（0..255） -> 16-bit 线性 PCM 采样 *)
let decode_ulaw_sample (u : int) : int =
  let u = (u lxor 0xFF) land 0xFF in
  let exponent = (u lsr 4) land 0x07 in
  let mantissa = u land 0x0F in
  let t = ((mantissa lsl 3) + bias) lsl exponent in
  if u land 0x80 <> 0 then bias - t else t - bias

let encode_ulaw_pcm16 ~(big_endian : bool) (pcm : string) : string =
  let n = String.length pcm / 2 in
  let out = Bytes.create n in
  for i = 0 to n - 1 do
    let b0 = Char.code pcm.[i * 2] in
    let b1 = Char.code pcm.[i * 2 + 1] in
    let sample =
      if big_endian then (b0 lsl 8) lor b1
      else (b1 lsl 8) lor b0
    in
    let sample = if sample >= 32768 then sample - 65536 else sample in
    Bytes.set out i (Char.chr (encode_ulaw_sample sample))
  done;
  Bytes.unsafe_to_string out

let decode_ulaw_samples (ulaw : string) : int array =
  Array.init (String.length ulaw) (fun i ->
    decode_ulaw_sample (Char.code ulaw.[i]))

let write_pcm16_sample (b : bytes) (off : int) (sample : int)
    ~(big_endian : bool) : unit =
  let s = max (-32768) (min 32767 sample) in
  let u = s land 0xFFFF in
  if big_endian then begin
    Bytes.set b off (Char.chr ((u lsr 8) land 0xFF));
    Bytes.set b (off + 1) (Char.chr (u land 0xFF))
  end else begin
    Bytes.set b off (Char.chr (u land 0xFF));
    Bytes.set b (off + 1) (Char.chr ((u lsr 8) land 0xFF))
  end

let encode_ulaw_samples (samples : int array) : string =
  let out = Bytes.create (Array.length samples) in
  Array.iteri (fun i s ->
    Bytes.set out i (Char.chr (encode_ulaw_sample s))) samples;
  Bytes.unsafe_to_string out

let mix_pcm_frames (frames : int array list) : int array =
  let out = Array.make frame_samples 0 in
  List.iter (fun a ->
    let n = min frame_samples (Array.length a) in
    for i = 0 to n - 1 do
      out.(i) <- out.(i) + a.(i)
    done) frames;
  Array.iteri (fun i s ->
    out.(i) <- max (-32768) (min 32767 s)) out;
  out

let decode_pcmu_packet (payload : string) : int array =
  let out = Array.make frame_samples 0 in
  let n = min frame_samples (String.length payload) in
  for i = 0 to n - 1 do
    out.(i) <- decode_ulaw_sample (Char.code payload.[i])
  done;
  out

let encode_pcmu_packet (samples : int array) : string =
  let out = Bytes.create frame_samples in
  let n = min frame_samples (Array.length samples) in
  for i = 0 to n - 1 do
    Bytes.set out i (Char.chr (encode_ulaw_sample samples.(i)))
  done;
  Bytes.unsafe_to_string out

(** 混合多路 μ-law 帧（每路 160 采样），返回 160 个 PCM16 采样 *)
let mix_ulaw_payloads (payloads : string list) : int array =
  mix_pcm_frames (List.map decode_pcmu_packet payloads)

(** 把 8kHz 单声道混合帧重采样为输出设备的 PCM16 字节（线性插值 + 声道复制） *)
let pcm8k_to_output ~(out_freq : int) ~(out_channels : int)
    ~(big_endian : bool) (samples : int array) : string =
  let in_len = Array.length samples in
  if in_len = 0 || out_freq <= 0 || out_channels <= 0 then ""
  else begin
    let out_len = max 1 (out_freq / 50) in  (* 20ms 输出帧 *)
    let total = out_len * out_channels in
    let b = Bytes.create (total * 2) in
    let in_freq = float_of_int sample_rate in
    let out_freq_f = float_of_int out_freq in
    for j = 0 to out_len - 1 do
      let pos = float_of_int j *. in_freq /. out_freq_f in
      let i0 = int_of_float (floor pos) mod in_len in
      let i1 = (i0 + 1) mod in_len in
      let frac = pos -. floor pos in
      let s0 = float_of_int samples.(i0) in
      let s1 = float_of_int samples.(i1) in
      let s = int_of_float (s0 +. (s1 -. s0) *. frac) in
      for c = 0 to out_channels - 1 do
        write_pcm16_sample b ((j * out_channels + c) * 2) s ~big_endian
      done
    done;
    Bytes.unsafe_to_string b
  end

(* ── 抖动缓冲 ── *)

type jitter_stream = {
  mutable js_next_seq : int;
  mutable js_start_ms : int;
  mutable js_last_arrival_ms : int;
  js_frames : (int, audio_packet) Hashtbl.t;
  mutable js_received : int;
  mutable js_lost : int;
  mutable js_duplicates : int;
}

type jitter_buffer = {
  jb_streams : (string, jitter_stream) Hashtbl.t;
  jb_jitter_ms : int;
  jb_stale_ms : int;
  jb_max_window : int;
}

let create_jitter_buffer ?(jitter_ms = 80) ?(stale_ms = 800)
    ?(max_window = 250) () : jitter_buffer =
  { jb_streams = Hashtbl.create 4;
    jb_jitter_ms = max 0 jitter_ms;
    jb_stale_ms = max 100 stale_ms;
    jb_max_window = max 8 max_window }

let new_stream ~jitter_ms ~now_ms ~seq = {
  js_next_seq = seq;
  js_start_ms = now_ms + jitter_ms;
  js_last_arrival_ms = now_ms;
  js_frames = Hashtbl.create 16;
  js_received = 0;
  js_lost = 0;
  js_duplicates = 0;
}

(** 收到一个音频帧：按序号缓存，拒绝重复/过期/过远跳号；长时间无帧的流重新建立 *)
let jitter_push (jb : jitter_buffer) ~(speaker : string) ~(seq : int)
    ~(packet : audio_packet) ~(now_ms : int) : unit =
  let st =
    match Hashtbl.find_opt jb.jb_streams speaker with
    | None ->
        let st = new_stream ~jitter_ms:jb.jb_jitter_ms ~now_ms ~seq in
        Hashtbl.replace jb.jb_streams speaker st;
        st
    | Some st ->
        if now_ms - st.js_last_arrival_ms > jb.jb_stale_ms then begin
          let fresh = new_stream ~jitter_ms:jb.jb_jitter_ms ~now_ms ~seq in
          Hashtbl.replace jb.jb_streams speaker fresh;
          fresh
        end else begin
          st.js_last_arrival_ms <- now_ms;
          st
        end
  in
  if seq < st.js_next_seq then
    st.js_duplicates <- st.js_duplicates + 1
  else if seq > st.js_next_seq + jb.jb_max_window then
    ()  (* 异常跳号，按损坏包丢弃 *)
  else if Hashtbl.mem st.js_frames seq then
    st.js_duplicates <- st.js_duplicates + 1
  else begin
    Hashtbl.replace st.js_frames seq packet;
    st.js_received <- st.js_received + 1
  end

let jitter_speakers (jb : jitter_buffer) : string list =
  Hashtbl.fold (fun k _ acc -> k :: acc) jb.jb_streams []

let jitter_stats (jb : jitter_buffer) ~(speaker : string) :
    (int * int * int) option =
  match Hashtbl.find_opt jb.jb_streams speaker with
  | None -> None
  | Some st -> Some (st.js_received, st.js_lost, st.js_duplicates)

(** 每个 20ms 播放 tick 调用一次：
    - `Inactive：该流不存在/已超时清理
    - `Silence：尚未到起始抖动延迟
    - `Lost：当前序号缺失（丢包隐藏/静音）
    - `Audio packet：取出当前应播放的一帧并推进序号 *)
let jitter_pull (jb : jitter_buffer) ~(speaker : string) ~(now_ms : int) :
    [ `Inactive | `Silence | `Lost | `Audio of audio_packet ] =
  match Hashtbl.find_opt jb.jb_streams speaker with
  | None -> `Inactive
  | Some st ->
      if now_ms - st.js_last_arrival_ms > jb.jb_stale_ms then begin
        Hashtbl.remove jb.jb_streams speaker;
        `Inactive
      end else if now_ms < st.js_start_ms then
        `Silence
      else
        match Hashtbl.find_opt st.js_frames st.js_next_seq with
        | Some packet ->
            Hashtbl.remove st.js_frames st.js_next_seq;
            st.js_next_seq <- st.js_next_seq + 1;
            let cutoff = st.js_next_seq - 64 in
            let stale = Hashtbl.fold (fun k _ acc ->
              if k < cutoff then k :: acc else acc) st.js_frames [] in
            List.iter (Hashtbl.remove st.js_frames) stale;
            `Audio packet
        | None ->
            st.js_lost <- st.js_lost + 1;
            st.js_next_seq <- st.js_next_seq + 1;
            `Lost

let jitter_prune (jb : jitter_buffer) ~(now_ms : int) : unit =
  let expired =
    Hashtbl.fold (fun k st acc ->
      if now_ms - st.js_last_arrival_ms > jb.jb_stale_ms then k :: acc
      else acc) jb.jb_streams []
  in
  List.iter (Hashtbl.remove jb.jb_streams) expired
