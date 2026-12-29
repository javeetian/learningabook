(** 课堂语音轻量 DSP：自动增益（AGC）、降噪（高通 + 自适应噪声门）、
    回声消除（NLMS 自适应滤波 + 双讲保护）。
    纯 OCaml 实现，按 8kHz 单声道 20ms（160 采样）帧处理，便于单元测试。
    属于轻量实现，不等同于 WebRTC APM；建议课堂使用者佩戴耳机并可按需关闭。 *)

let frame_samples = 160

let clamp_int s = max (-32768) (min 32767 s)

let frame_rms (frame : int array) : float =
  let n = Array.length frame in
  if n = 0 then 0.0
  else begin
    let sum = ref 0.0 in
    for i = 0 to n - 1 do
      let x = float_of_int frame.(i) in
      sum := !sum +. x *. x
    done;
    sqrt (!sum /. float_of_int n)
  end

let frame_energy (frame : int array) : float =
  let sum = ref 0.0 in
  Array.iter (fun s ->
    let x = float_of_int s in sum := !sum +. x *. x) frame;
  !sum

(* ── 自动增益（AGC） ── *)

type agc = {
  mutable agc_gain : float;
  agc_target_rms : float;
  agc_max_gain : float;
  agc_min_gain : float;
}

let create_agc ?(target_rms = 3000.0) ?(max_gain = 4.0) () : agc =
  { agc_gain = 1.0;
    agc_target_rms = max 100.0 target_rms;
    agc_max_gain = max 1.0 max_gain;
    agc_min_gain = 0.25 }

(** 安静时保持/回落增益，有语音时向目标 RMS 平滑收敛，避免削波 *)
let process_agc (a : agc) (frame : int array) : int array =
  let n = Array.length frame in
  let rms = frame_rms frame in
  if rms < 5.0 then begin
    a.agc_gain <- a.agc_gain +. 0.02 *. (1.0 -. a.agc_gain);
    Array.copy frame
  end else begin
    let desired =
      max a.agc_min_gain (min a.agc_max_gain (a.agc_target_rms /. rms))
    in
    let rate = if desired > a.agc_gain then 0.25 else 0.08 in
    a.agc_gain <- a.agc_gain +. rate *. (desired -. a.agc_gain);
    let g = a.agc_gain in
    Array.init n (fun i ->
      clamp_int (int_of_float (float_of_int frame.(i) *. g)))
  end

let agc_current_gain (a : agc) : float = a.agc_gain

(* ── 降噪（高通 + 自适应噪声门） ── *)

type noise_suppressor = {
  mutable ns_hp_x1 : float;
  mutable ns_hp_y1 : float;
  mutable ns_noise_floor : float;
  mutable ns_gate : float;
}

let create_ns () : noise_suppressor =
  { ns_hp_x1 = 0.0; ns_hp_y1 = 0.0;
    ns_noise_floor = 100.0; ns_gate = 1.0 }

let process_ns (ns : noise_suppressor) (frame : int array) : int array =
  let n = Array.length frame in
  (* 一阶高通 ~100Hz @ 8kHz，去直流与低频隆隆声 *)
  let alpha = 0.93 in
  let hp = Array.make n 0.0 in
  for i = 0 to n - 1 do
    let x = float_of_int frame.(i) in
    let y = alpha *. (ns.ns_hp_y1 +. x -. ns.ns_hp_x1) in
    ns.ns_hp_x1 <- x;
    ns.ns_hp_y1 <- y;
    hp.(i) <- y
  done;
  let sum_sq = ref 0.0 in
  for i = 0 to n - 1 do sum_sq := !sum_sq +. hp.(i) *. hp.(i) done;
  let rms = if n = 0 then 0.0 else sqrt (!sum_sq /. float_of_int n) in
  if rms < ns.ns_noise_floor then
    ns.ns_noise_floor <- 0.85 *. ns.ns_noise_floor +. 0.15 *. rms
  else
    ns.ns_noise_floor <- 0.999 *. ns.ns_noise_floor +. 0.001 *. rms;
  let threshold = max 120.0 (ns.ns_noise_floor *. 3.0) in
  let target = if rms > threshold then 1.0 else 0.12 in
  let rate = if target > ns.ns_gate then 0.4 else 0.08 in
  ns.ns_gate <- ns.ns_gate +. rate *. (target -. ns.ns_gate);
  let g = ns.ns_gate in
  Array.init n (fun i ->
    clamp_int (int_of_float (hp.(i) *. g)))

let ns_current_gain (ns : noise_suppressor) : float = ns.ns_gate

(* ── 回声消除（NLMS） ── *)

type echo_canceller = {
  aec_filter_len : int;
  aec_w : float array;
  aec_mu : float;
  mutable aec_last_near_energy : float;
  mutable aec_last_residual_energy : float;
  mutable aec_last_far_energy : float;
  mutable aec_adapting : bool;
}

let create_aec ?(filter_len = 256) ?(mu = 0.25) () : echo_canceller =
  let len = max 8 filter_len in
  { aec_filter_len = len;
    aec_w = Array.make len 0.0;
    aec_mu = max 0.001 (min 1.0 mu);
    aec_last_near_energy = 0.0;
    aec_last_residual_energy = 0.0;
    aec_last_far_energy = 0.0;
    aec_adapting = false }

(** [far] 长度为 [filter_len + frame_len]，按时间从旧到新排列；
    near 第 i 个采样对应 far 的参考窗口中心 [filter_len + i]，过去 tap k 取
    [filter_len + i - k]，覆盖约 filter_len 个 8kHz 采样的回声尾长。 *)
let process_aec (a : echo_canceller) ~(near : int array)
    ~(far : float array) : int array =
  let n = Array.length near in
  let l = a.aec_filter_len in
  if Array.length far < l + n || n = 0 then Array.copy near
  else begin
    let far_energy = ref 0.0 in
    for i = 0 to n - 1 do
      let x = far.(l + i) in
      far_energy := !far_energy +. x *. x
    done;
    let far_energy = !far_energy in
    if far_energy < 1.0 then begin
      a.aec_last_near_energy <- frame_energy near;
      a.aec_last_residual_energy <- a.aec_last_near_energy;
      a.aec_last_far_energy <- 0.0;
      a.aec_adapting <- false;
      Array.copy near
    end else begin
      let near_energy = frame_energy near in
      (* 近端能量远大于远端（双讲/近端说话）时冻结自适应，避免发散 *)
      let adapting = near_energy < far_energy *. 6.0 in
      let out = Array.make n 0 in
      let w = a.aec_w in
      let eps = 1e-3 in
      for i = 0 to n - 1 do
        let base = l + i in
        let y = ref 0.0 in
        let norm = ref eps in
        for k = 0 to l - 1 do
          let xk = far.(base - k) in
          y := !y +. w.(k) *. xk;
          norm := !norm +. xk *. xk
        done;
        let d = float_of_int near.(i) in
        let err = d -. !y in
        let ec = max (-32768.0) (min 32767.0 err) in
        out.(i) <-
          int_of_float (if ec >= 0.0 then floor (ec +. 0.5) else ceil (ec -. 0.5));
        if adapting then begin
          let step = a.aec_mu *. err /. !norm in
          for k = 0 to l - 1 do
            w.(k) <- (w.(k) *. 0.9999) +. step *. far.(base - k)
          done
        end
      done;
      a.aec_last_near_energy <- near_energy;
      a.aec_last_residual_energy <- frame_energy out;
      a.aec_last_far_energy <- far_energy;
      a.aec_adapting <- adapting;
      out
    end
  end

let aec_last_residual_energy (a : echo_canceller) = a.aec_last_residual_energy
let aec_last_near_energy (a : echo_canceller) = a.aec_last_near_energy
let aec_is_adapting (a : echo_canceller) = a.aec_adapting
