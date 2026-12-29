(** 课堂实时语音设备线程：SDL2 采集/播放、μ-law 8kHz 帧、抖动缓冲与混音。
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

let session_allows_capture (snap : Classroom_session.snapshot) : bool =
  snap.Classroom_session.snap_status = Classroom_session.Connected
  && snap.Classroom_session.snap_audio_available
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
  && snap.Classroom_session.snap_audio.Classroom_protocol.ause_enabled

let playback_loop (t : Classroom_session.t)
    (info : Sdl_audio.device_info) : unit =
  let jb = Classroom_audio.create_jitter_buffer ~jitter_ms:80 () in
  let big_endian = Sdl_audio.is_big_endian_format info.Sdl_audio.di_format in
  let queued_limit =
    max 1024 (info.Sdl_audio.di_freq * info.Sdl_audio.di_channels * 2 * 15 / 100)
  in
  let next_tick = ref (int_of_float (Unix.gettimeofday () *. 1000.0) + 20) in
  (try
     while not !playback_stop do
       let now_ms = int_of_float (Unix.gettimeofday () *. 1000.0) in
       let frames = Classroom_session.poll_audio_frames t in
       List.iter (fun (fr : Classroom_audio.frame) ->
         if String.length fr.Classroom_audio.af_payload
            = Classroom_audio.frame_samples
         then
           Classroom_audio.jitter_push jb
             ~speaker:fr.Classroom_audio.af_speaker
             ~seq:fr.Classroom_audio.af_seq
             ~payload:fr.Classroom_audio.af_payload
             ~now_ms) frames;
       let guard = ref 0 in
       while now_ms >= !next_tick && !guard < 10 do
         incr guard;
         let speakers = Classroom_audio.jitter_speakers jb in
         let any_active = ref false in
         let payloads = ref [] in
         List.iter (fun sp ->
           match
             Classroom_audio.jitter_pull jb ~speaker:sp ~now_ms:!next_tick
           with
           | `Inactive -> ()
           | `Silence -> any_active := true
           | `Audio p ->
               any_active := true;
               payloads := p :: !payloads) speakers;
         if !any_active then begin
           let mixed =
             if !payloads = [] then
               Array.make Classroom_audio.frame_samples 0
             else Classroom_audio.mix_ulaw_payloads !payloads
           in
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
  end

let start_playback (t : Classroom_session.t) : unit =
  let now = Unix.gettimeofday () in
  if now -. !last_playback_attempt >= 2.0 then begin
    last_playback_attempt := now;
    if Sdl_audio.init () && Sdl_audio.open_playback () then begin
      playback_device_open := true;
      let info = Sdl_audio.playback_device_info () in
      playback_error := None;
      playback_stop := false;
      playback_thread :=
        Some (Thread.create (fun () -> playback_loop t info) ())
    end else
      playback_error := Some (Sdl_audio.error ())
  end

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
  let out_frame = Bytes.create Classroom_audio.frame_samples in
  let frame_len = ref 0 in
  let rms_acc = ref 0.0 in
  let rms_n = ref 0 in
  let last_level_ms = ref 0.0 in
  let push_mono (sample : int) : unit =
    acc_sum := !acc_sum +. float_of_int sample;
    incr acc_cnt;
    phase := !phase +. 1.0;
    if !phase >= step && !acc_cnt > 0 then begin
      let avg = int_of_float (!acc_sum /. float_of_int !acc_cnt) in
      acc_sum := 0.0;
      acc_cnt := 0;
      phase := !phase -. step;
      Bytes.set out_frame !frame_len
        (Char.chr (Classroom_audio.encode_ulaw_sample avg));
      incr frame_len;
      rms_acc := !rms_acc +. float_of_int avg *. float_of_int avg;
      incr rms_n;
      if !frame_len >= Classroom_audio.frame_samples then begin
        let payload =
          Bytes.sub_string out_frame 0 Classroom_audio.frame_samples
        in
        frame_len := 0;
        let now = Unix.gettimeofday () in
        if now -. !last_level_ms >= 0.1 then begin
          let rms =
            if !rms_n > 0 then sqrt (!rms_acc /. float_of_int !rms_n)
            else 0.0
          in
          mic_level :=
            if rms <= 1.0 then 0
            else min 100 (int_of_float (rms /. 8000.0 *. 100.0));
          rms_acc := 0.0;
          rms_n := 0;
          last_level_ms := now
        end;
        if not (Classroom_session.send_audio_frame t payload) then
          capture_stop := true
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
