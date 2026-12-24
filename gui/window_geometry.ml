(** 窗口尺寸/位置换算辅助：Bogue 逻辑像素与 SDL 像素互算、屏幕可见性检查、精确设置窗口位置尺寸。 *)

open Runtime_state

external set_window_exact_size : int -> int -> bool = "caml_set_window_exact_size"
external get_window_pos_x : unit -> int = "caml_get_window_pos_x"
external get_window_pos_y : unit -> int = "caml_get_window_pos_y"
external set_window_pos_exact : int -> int -> bool = "caml_set_window_pos_exact"

let logical_width_of_sdl s =
  let dpi = !Bogue__B_draw.dpi_xscale in
  let scale = !Bogue__B_theme.scale in
  let phys = int_of_float (Float.round (float s *. dpi)) in
  int_of_float (Float.round (float phys /. scale))
(* 把窗口调整为指定逻辑宽度时对应的 SDL 像素宽度；
   挑选使窗口尺寸换算回的逻辑宽度精确等于目标值的像素宽度，避免取整
   差 1px 导致阅读区宽度变化而重排。 *)
let sdl_width_for_logical target_w old_sdl_w old_logical_w =
  let guess =
    int_of_float
      (Float.round
         (float target_w *. float old_sdl_w /. float (max 1 old_logical_w)))
  in
  let found = ref None in
  let rec try_offset k =
    if k <= 8 then begin
      let s1 = guess - k and s2 = guess + k in
      if s1 >= 1 && logical_width_of_sdl s1 = target_w then found := Some s1
      else if s2 >= 1 && logical_width_of_sdl s2 = target_w then found := Some s2
      else try_offset (k + 1)
    end
  in
  try_offset 0;
  match !found with
  | Some s -> s
  | None ->
      (* 理论上有精确值；若没有则选最接近的 *)
      let best = ref guess and best_diff = ref max_int in
      for s = max 1 (guess - 8) to guess + 8 do
        let d = abs (logical_width_of_sdl s - target_w) in
        if d < !best_diff then begin best := s; best_diff := d end
      done;
      !best
let logical_height_of_sdl s =
  let dpi = !Bogue__B_draw.dpi_yscale in
  let scale = !Bogue__B_theme.scale in
  let phys = int_of_float (Float.round (float s *. dpi)) in
  int_of_float (Float.round (float phys /. scale))
let sdl_height_for_logical target_h old_sdl_h old_logical_h =
  let guess =
    int_of_float
      (Float.round
         (float target_h *. float old_sdl_h /. float (max 1 old_logical_h)))
  in
  let found = ref None in
  let rec try_offset k =
    if k <= 8 then begin
      let s1 = guess - k and s2 = guess + k in
      if s1 >= 1 && logical_height_of_sdl s1 = target_h then found := Some s1
      else if s2 >= 1 && logical_height_of_sdl s2 = target_h then found := Some s2
      else try_offset (k + 1)
    end
  in
  try_offset 0;
  match !found with
  | Some s -> s
  | None ->
      let best = ref guess and best_diff = ref max_int in
      for s = max 1 (guess - 8) to guess + 8 do
        let d = abs (logical_height_of_sdl s - target_h) in
        if d < !best_diff then begin best := s; best_diff := d end
      done;
      !best
(* 检查保存的窗口坐标是否至少有一部分落在某个显示器范围内；
   避免窗口最小化时 GetWindowRect 返回的 -32000 等离屏坐标被恢复 *)
let window_pos_on_screen ~(x : int) ~(y : int) ~(w : int) ~(h : int) : bool =
  match Tsdl.Sdl.get_num_video_displays () with
  | Ok n when n > 0 ->
      let rec loop i =
        if i >= n then false
        else
          match Tsdl.Sdl.get_display_bounds i with
          | Ok r ->
              let rx = Tsdl.Sdl.Rect.x r
              and ry = Tsdl.Sdl.Rect.y r
              and rw = Tsdl.Sdl.Rect.w r
              and rh = Tsdl.Sdl.Rect.h r in
              if x + w > rx + 60 && x < rx + rw - 60
                 && y + h > ry + 30 && y < ry + rh - 30
              then true
              else loop (i + 1)
          | Error _ -> loop (i + 1)
      in
      loop 0
  | _ -> true
let set_window_size_exact win ~w ~h =
  if !custom_titlebar_active_ref then
    ignore (set_window_exact_size w h)
  else
    Tsdl.Sdl.set_window_size win ~w ~h
let get_window_pos_exact win =
  if !custom_titlebar_active_ref then
    (get_window_pos_x (), get_window_pos_y ())
  else
    Tsdl.Sdl.get_window_position win
let set_window_pos_exact_named win ~x ~y =
  if !custom_titlebar_active_ref then
    ignore (set_window_pos_exact x y)
  else
    Tsdl.Sdl.set_window_position win ~x ~y
