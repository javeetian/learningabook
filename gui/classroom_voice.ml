(** 课堂实时语音设备线程：SDL2 采集/播放、Opus/μ-law 编码、抖动缓冲、
    轻量 AEC/降噪/AGC 与本地混音。
    仅由 Classroom 插件在用户开启语音/麦克风时调用；不默认打开麦克风，也不录音。 *)

let active_session : Classroom_session.t option ref = ref None

let playback_thread : Thread.t option ref = ref None
let playback_stop = ref false
let playback_device_open = ref false
let playback_error : string option ref = ref None
let last_playback_attempt = ref 0.0

let capture_thread : Thread.t option ref = ref None
let capture_stop = ref false
let capture_active = ref false
let capture_device_open = ref false
let capture_error : string option ref = ref None
let mic_level = ref 0

(* 处理开关（由插件从 SQLite 设置加载；默认开启） *)
let aec_enabled = ref true
let ns_enabled = ref true
let agc_enabled = ref true

let set_dsp_config ~(aec : bool) ~(ns : bool) ~(agc : bool) : unit =
  aec_enabled := aec;
  ns_enabled := ns;
  agc_enabled := agc

(* ── 远端播放参考信号（供 AEC 使用） ── *)

let aec_filter_len = 512
let far_window_len = aec_filter_len + Classroom_audio.frame_samples
let far_buf = Array.make far_window_len 0.0
let far_mutex = Mutex.create ()

let push_far_frame (samples : int array) : unit =
  let n = min (Array.length samples) far_window_len in
  Mutex.lock far_mutex;
  let keep = far_window_len - n in
  for i = 0 to keep - 1 do
    far_buf.(i) <- far_buf.(i + n)
  done;
  for i = 0 to n - 1 do
    far_buf.(keep + i) <- float_of_int samples.(i)
  done;
  Mutex.unlock far_mutex

let read_far_window () : float array =
  Mutex.lock far_mutex;
  let a = Array.copy far_buf in
  Mutex.unlock far_mutex;
  a

let clear_far_buffer () : unit =
  Mutex.lock far_mutex;
  Array.fill far_buf 0 far_window_len 0.0;
  Mutex.unlock far_mutex

let session_allows_capture (snap : Classroom_session.snapshot) : bool =
  snap.Classroom_session.snap_status = Classroom_session.Connected
  && snap.Classroom_session.snap_audio_available
  && snap.Classroom_session.snap_audio_key_ready
  && snap.Classroom_session.snap_audio.Classroom_protocol.ause_enabled
  &&
  match snap.Classroom_session.snap_role with
  | Classroom_session.Teacher ->
      not snap.Classroom_session.snap_audio.Classroom_protocol.ause_teacher_muted
  | Classroom_session.Student ->
      snap.Classroom_session.snap_audio.Classroom_protocol.ause_allowed_student_id
      = snap.Classroom_session.snap_id
      && not
           snap.Classroom_session.snap_audio.Classroom_protocol.ause_all_muted
      && not
           (List.mem snap.Classroom_session.snap_id
              snap.Classroom_session.snap_audio.Classroom_protocol.ause_muted_ids)

let playback_wanted (snap : Classroom_session.snapshot) : bool =
  snap.Classroom_session.snap_status = Classroom_session.Connected
  && snap.Classroom_session.snap_audio_available
  && snap.Classroom_session.snap_audio_key_ready
  && snap.Classroom_session.snap_audio.Classroom_protocol.ause_enabled

(* ── 播放 ── *)

type decoder_state = {
  mutable ds_codec : int;
  mutable ds_opus : Opus_codec.decoder option;
}

let playback_loop (t : Classroom_session.t)
    (info : Sdl_audio.device_info) : unit =
  let jb = Classroom_audio.create_jitter_buffer ~jitter_ms:80 () in
  let big_endian = Sdl_audio.is_big_endian_format info.Sdl_audio.di_format in
  (* 保持较低播放队列（约 40ms），减小声学回声延迟并让 AEC 参考窗更贴近实际播放 *)
  let queued_limit =
    max 1024 (info.Sdl_audio.di_freq * info.Sdl_audio.di_channels * 2 * 40 / 1000)
  in
  let decoders : (string, decoder_state) Hashtbl.t = Hashtbl.create 4 in
  let zeros () = Array.make Classroom_audio.frame_samples 0 in
  let decode_packet (speaker : string) (packet : Classroom_audio.audio_packet) :
      int array =
    match packet.Classroom_audio.ap_codec with
    | codec when codec = Classroom_audio.codec_opus ->
        let ds =
          match Hashtbl.find_opt decoders speaker with
          | Some ds -> ds
          | None ->
              let ds = { ds_codec = codec; ds_opus = None } in
              Hashtbl.replace decoders speaker ds;
              ds
        in
        ds.ds_codec <- Classroom_audio.codec_opus;
        let dec =
          match ds.ds_opus with
          | Some d -> Some d
          | None ->
              (match Opus_codec.decoder_create () with
               | Some d -> ds.ds_opus <- Some d; Some d
               | None -> None)
        in
        (match dec with
         | Some d ->
             (match Opus_codec.decoder_decode d packet.Classroom_audio.ap_payload with
              | Some a -> a
              | None -> zeros ())
         | None -> zeros ())
    | _ ->
        (match Hashtbl.find_opt decoders speaker with
         | Some ds -> ds.ds_codec <- Classroom_audio.codec_pcmu
         | None -> ());
        Classroom_audio.decode_pcmu_packet packet.Classroom_audio.ap_payload
  in
  let decode_lost (speaker : string) : int array =
    match Hashtbl.find_opt decoders speaker with
    | Some ds when ds.ds_codec = Classroom_audio.codec_opus ->
        (match ds.ds_opus with
         | Some d ->
             (match Opus_codec.decoder_plc d with Some a -> a | None -> zeros ())
         | None -> zeros ())
    | _ -> zeros ()
  in
  let next_tick = ref (int_of_float (Unix.gettimeofday () *. 1000.0) + 20) in
  (try
     while not !playback_stop do
       let now_ms = int_of_float (Unix.gettimeofday () *. 1000.0) in
       let frames = Classroom_session.poll_audio_frames t in
       List.iter (fun (fr : Classroom_audio.frame) ->
         Classroom_audio.jitter_push jb
           ~speaker:fr.Classroom_audio.af_speaker
           ~seq:fr.Classroom_audio.af_seq
           ~packet:{ Classroom_audio.ap_codec = fr.Classroom_audio.af_codec;
                     ap_payload = fr.Classroom_audio.af_payload }
           ~now_ms) frames;
       let guard = ref 0 in
       while now_ms >= !next_tick && !guard < 10 do
         incr guard;
         let speakers = Classroom_audio.jitter_speakers jb in
         let any_active = ref false in
         let decoded = ref [] in
         List.iter (fun sp ->
           match
             Classroom_audio.jitter_pull jb ~speaker:sp ~now_ms:!next_tick
           with
           | `Inactive | `Silence -> ()
           | `Lost ->
               any_active := true;
               decoded := decode_lost sp :: !decoded
           | `Audio packet ->
               any_active := true;
               decoded := decode_packet sp packet :: !decoded) speakers;
         if !any_active then begin
           let mixed = Classroom_audio.mix_pcm_frames !decoded in
           push_far_frame mixed;
           let out =
             Classroom_audio.pcm8k_to_output
               ~out_freq:info.Sdl_audio.di_freq
               ~out_channels:info.Sdl_audio.di_channels
               ~big_endian mixed
           in
           if String.length out > 0
              && Sdl_audio.playback_queued () <= queued_limit
           then ignore
               (Sdl_audio.playback_queue (Bytes.of_string out) 0
                  (String.length out))
         end;
         next_tick := !next_tick + Classroom_audio.frame_ms
       done;
       if now_ms - !next_tick > 500 then next_tick := now_ms + 20;
       Classroom_audio.jitter_prune jb ~now_ms;
       Thread.delay 0.01
     done
   with _ -> ())

let stop_playback () : unit =
  playback_stop := true;
  (match !playback_thread with
   | Some th ->
       (try Thread.join th with _ -> ());
       playback_thread := None
   | None -> ());
  if !playback_device_open then begin
    (try Sdl_audio.playback_clear () with _ -> ());
    (try Sdl_audio.close_playback () with _ -> ());
    playback_device_open := false
  end;
  clear_far_buffer ()

let start_playback (t : Classroom_session.t) : unit =
  let now = Unix.gettimeofday () in
  if now -. !last_playback_attempt >= 2.0 then begin
    last_playback_attempt := now;
    if Sdl_audio.init () && Sdl_audio.open_playback () then begin
      playback_device_open := true;
      let info = Sdl_audio.playback_device_info () in
      playback_error := None;
      playback_stop := false;
      clear_far_buffer ();
      playback_thread :=
        Some (Thread.create (fun () -> playback_loop t info) ())
    end else
      playback_error := Some (Sdl_audio.error ())
  end

(* ── 采集与处理管线 ── *)

let capture_loop (t : Classroom_session.t)
    (info : Sdl_audio.device_info) : unit =
  let freq = info.Sdl_audio.di_freq in
  let channels = max 1 info.Sdl_audio.di_channels in
  let big_endian = Sdl_audio.is_big_endian_format info.Sdl_audio.di_format in
  let read_buf = Bytes.create (max 4096 (channels * 2048)) in
  let step =
    float_of_int freq /. float_of_int Classroom_audio.sample_rate
  in
  let phase = ref 0.0 in
  let acc_sum = ref 0.0 in
  let acc_cnt = ref 0 in
  let frame = Array.make Classroom_audio.frame_samples 0 in
  let frame_len = ref 0 in
  let aec = Classroom_dsp.create_aec ~filter_len:aec_filter_len () in
  let ns = Classroom_dsp.create_ns () in
  let agc = Classroom_dsp.create_agc () in
  let opus_enc : Opus_codec.encoder option ref = ref None in
  let last_level_ms = ref 0.0 in
  let process_frame () : unit =
    let near = Array.copy frame in
    let near =
      if !aec_enabled then
        Classroom_dsp.process_aec aec ~near ~far:(read_far_window ())
      else near
    in
    let near = if !ns_enabled then Classroom_dsp.process_ns ns near else near in
    let near = if !agc_enabled then Classroom_dsp.process_agc agc near else near in
    let now = Unix.gettimeofday () in
    if now -. !last_level_ms >= 0.1 then begin
      let rms = Classroom_dsp.frame_rms near in
      mic_level :=
        if rms <= 1.0 then 0
        else min 100 (int_of_float (rms /. 8000.0 *. 100.0));
      last_level_ms := now
    end;
    let snap = Classroom_session.snapshot t in
    let want_opus =
      snap.Classroom_session.snap_audio.Classroom_protocol.ause_codec = "opus"
      && Opus_codec.available ()
    in
    let codec_id, payload =
      if want_opus then begin
        let enc =
          match !opus_enc with
          | Some e -> Some e
          | None ->
              (match Opus_codec.encoder_create () with
               | Some e -> opus_enc := Some e; Some e
               | None -> None)
        in
        match enc with
        | Some e ->
            (match Opus_codec.encoder_encode e near with
             | Some p -> (Classroom_audio.codec_opus, p)
             | None ->
                 (Classroom_audio.codec_pcmu,
                  Classroom_audio.encode_pcmu_packet near))
        | None ->
            (Classroom_audio.codec_pcmu,
             Classroom_audio.encode_pcmu_packet near)
      end else
        (Classroom_audio.codec_pcmu,
         Classroom_audio.encode_pcmu_packet near)
    in
    if not (Classroom_session.send_audio_packet t ~codec_id payload) then
      capture_stop := true
  in
  let push_mono (sample : int) : unit =
    acc_sum := !acc_sum +. float_of_int sample;
    incr acc_cnt;
    phase := !phase +. 1.0;
    if !phase >= step && !acc_cnt > 0 then begin
      let avg = int_of_float (!acc_sum /. float_of_int !acc_cnt) in
      acc_sum := 0.0;
      acc_cnt := 0;
      phase := !phase -. step;
      frame.(!frame_len) <- avg;
      incr frame_len;
      if !frame_len >= Classroom_audio.frame_samples then begin
        frame_len := 0;
        process_frame ()
      end
    end
  in
  (try
     while not !capture_stop do
       let n = Sdl_audio.capture_read read_buf 0 (Bytes.length read_buf) in
       if n <= 0 then Thread.delay 0.01
       else begin
         let frames = n / (channels * 2) in
         for f = 0 to frames - 1 do
           let sum = ref 0 in
           for c = 0 to channels - 1 do
             let off = (f * channels + c) * 2 in
             let b0 = Char.code (Bytes.get read_buf off) in
             let b1 = Char.code (Bytes.get read_buf (off + 1)) in
             let raw =
               if big_endian then (b0 lsl 8) lor b1
               else (b1 lsl 8) lor b0
             in
             let s = if raw >= 32768 then raw - 65536 else raw in
             sum := !sum + s
           done;
           push_mono (!sum / channels)
         done
       end
     done
   with _ -> ());
  capture_active := false;
  mic_level := 0

let stop_capture () : unit =
  capture_stop := true;
  (match !capture_thread with
   | Some th ->
       (try Thread.join th with _ -> ());
       capture_thread := None
   | None -> ());
  if !capture_device_open then begin
    (try Sdl_audio.close_capture () with _ -> ());
    capture_device_open := false
  end;
  capture_active := false;
  mic_level := 0

let set_mic (t : Classroom_session.t) (enabled : bool) : (unit, string) result =
  if not enabled then begin
    stop_capture ();
    Ok ()
  end else begin
    let snap = Classroom_session.snapshot t in
    if not snap.Classroom_session.snap_audio_available then
      Error "audio is unavailable"
    else if not snap.Classroom_session.snap_audio_key_ready then
      Error "audio encryption key is not ready"
    else if not snap.Classroom_session.snap_audio.Classroom_protocol.ause_enabled
    then Error "voice is not enabled"
    else if not (session_allows_capture snap) then
      Error "not allowed to speak now"
    else begin
      stop_capture ();
      capture_error := None;
      if not (Sdl_audio.init ()) then begin
        let msg = Sdl_audio.error () in
        capture_error := Some msg;
        Error msg
      end else if not (Sdl_audio.open_capture ()) then begin
        let msg = Sdl_audio.error () in
        capture_error := Some msg;
        Error msg
      end else begin
        capture_device_open := true;
        let info = Sdl_audio.capture_device_info () in
        capture_stop := false;
        capture_active := true;
        capture_thread :=
          Some (Thread.create (fun () -> capture_loop t info) ());
        Ok ()
      end
    end
  end

let stop_all () : unit =
  stop_capture ();
  stop_playback ();
  active_session := None

let sync (t : Classroom_session.t) : unit =
  (match !active_session with
   | Some old when old != t ->
       stop_all ();
       active_session := Some t
   | None -> active_session := Some t
   | Some _ -> ());
  if not !capture_active && !capture_thread <> None then stop_capture ();
  let snap = Classroom_session.snapshot t in
  if playback_wanted snap then begin
    if !playback_thread = None then start_playback t
  end else if !playback_thread <> None then
    stop_playback ();
  if !capture_active && not (session_allows_capture snap) then
    stop_capture ()

let mic_active () : bool = !capture_active
let mic_level () : int = !mic_level
let mic_error () : string option = !capture_error
let playback_error () : string option = !playback_error
let playback_active () : bool = !playback_thread <> None
