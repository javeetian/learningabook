(** 自绘窗口标题栏（Windows 10 自定义标题栏）。

    Windows 10 的 DWM 只支持黑/白标题栏，无法按主题设置标题栏颜色，
    因此移除系统标题栏后在应用内绘制一条随主题变色的标题栏：
    左侧标题、右侧最小化/最大化/关闭按钮；空白处由 Win32 WM_NCHITTEST
    返回 HTCAPTION 交给系统拖动/双击最大化，窗口边缘仍可拖拽缩放。 *)

let height = 30
let button_width = 42
let button_count = 3

type t = {
  widget : Bogue.Widget.t;
  area : Bogue.Sdl_area.t;
  font : Engine.font;
  title : string;
  mutable width : int;
  mutable bg : int * int * int;
  mutable fg : int * int * int;
  mutable hover : int;    (* -1 无，0 最小化，1 最大化/还原，2 关闭 *)
  mutable pressed : int;
  on_minimize : unit -> unit;
  on_toggle_max : unit -> unit;
  on_close : unit -> unit;
  mutable room : Bogue.Layout.t option;
  icon_path : string option;
  mutable icon_disp_w : int;
  icon_tex : (Tsdl.Sdl.renderer * Tsdl.Sdl.texture * int * int) option ref;
}

let clamp_byte v = max 0 (min 255 v)

let mix ((r1, g1, b1) : int * int * int) ((r2, g2, b2) : int * int * int) t =
  let f x y = clamp_byte (int_of_float (float x *. t +. float y *. (1. -. t) +. 0.5)) in
  (f r1 r2, f g1 g2, f b1 b2)

let button_at (t : t) (x : int) : int =
  let left = t.width - button_count * button_width in
  if x >= left && x < t.width && x >= 0 then
    let idx = (x - left) / button_width in
    max 0 (min (button_count - 1) idx)
  else -1

let is_maximized (t : t) : bool =
  match t.room with
  | None -> false
  | Some r ->
      (try
         match Bogue.Layout.window_opt r with
         | Some win ->
             let flags = Tsdl.Sdl.get_window_flags win in
             Tsdl.Sdl.Window.test flags Tsdl.Sdl.Window.maximized
         | None -> false
       with _ -> false)

let render (t : t) : unit =
  let (br, bg, bb) = t.bg in
  let (fr, fg, fb) = t.fg in
  let bw = button_width in
  let h = height in
  let maximized = is_maximized t in
  Bogue.Sdl_area.clear t.area;
  Bogue.Sdl_area.add t.area ~name:"bg" (fun renderer ->
      ignore (Tsdl.Sdl.set_render_draw_color renderer br bg bb 255);
      ignore (Tsdl.Sdl.render_clear renderer);
      (* 底部一条细分隔线，提升标题栏与下方菜单栏的层次 *)
      let (lr, lg, lb) = mix t.fg t.bg 0.18 in
      ignore (Tsdl.Sdl.set_render_draw_color renderer lr lg lb 255);
      let rect = Tsdl.Sdl.Rect.create ~x:0 ~y:(h - 1) ~w:t.width ~h:1 in
      ignore (Tsdl.Sdl.render_fill_rect renderer (Some rect)));
  (* 左侧应用图标（与窗口/任务栏图标一致），标题文字排在图标右侧 *)
  (match t.icon_path with
   | None -> ()
   | Some path ->
       Bogue.Sdl_area.add t.area ~name:"icon" (fun renderer ->
           let entry =
             match !(t.icon_tex) with
             | Some (r, tex, w, hgt) when r == renderer -> Some (tex, w, hgt)
             | _ ->
                 (try
                    Engine.ensure_image_init ();
                    match Tsdl_image.Image.load path with
                    | Ok surface ->
                        let w, hgt = Tsdl.Sdl.get_surface_size surface in
                        (match Tsdl.Sdl.create_texture_from_surface renderer surface with
                         | Ok tex ->
                             Tsdl.Sdl.free_surface surface;
                             t.icon_tex := Some (renderer, tex, w, hgt);
                             Some (tex, w, hgt)
                         | Error _ ->
                             Tsdl.Sdl.free_surface surface;
                             None)
                    | Error _ -> None
                  with _ -> None)
           in
           match entry with
           | Some (tex, _w, _hgt) ->
               let ih = 18 in
               let iw = max 1 t.icon_disp_w in
               ignore (Tsdl.Sdl.set_render_draw_blend_mode renderer
                         Tsdl.Sdl.Blend.mode_blend);
               let dst =
                 Tsdl.Sdl.Rect.create ~x:12 ~y:((h - ih) / 2) ~w:iw ~h:ih
               in
               ignore (Tsdl.Sdl.render_copy renderer tex ~dst);
               ignore (Tsdl.Sdl.set_render_draw_blend_mode renderer
                         Tsdl.Sdl.Blend.mode_none)
           | None -> ()));
  let title_x =
    match t.icon_path with
    | Some _ -> 12 + max 1 t.icon_disp_w + 8
    | None -> 12
  in
  if t.title <> "" then
    Bogue.Sdl_area.add t.area ~name:"title" (fun renderer ->
        let color = Tsdl.Sdl.Color.create ~r:fr ~g:fg ~b:fb ~a:255 in
        match Tsdl_ttf.Ttf.render_utf8_blended t.font.Engine.ttf t.title color with
        | Ok surface ->
            (match Tsdl.Sdl.create_texture_from_surface renderer surface with
             | Ok tex ->
                 (match Tsdl.Sdl.query_texture tex with
                  | Ok (_, _, (tw, th)) ->
                      let dst =
                        Tsdl.Sdl.Rect.create ~x:title_x ~y:((h - th) / 2)
                          ~w:tw ~h:th
                      in
                      ignore (Tsdl.Sdl.render_copy renderer tex ~dst)
                  | Error _ -> ());
                 Tsdl.Sdl.destroy_texture tex
             | Error _ -> ());
            Tsdl.Sdl.free_surface surface
        | Error _ -> ());
  Bogue.Sdl_area.add t.area ~name:"buttons" (fun renderer ->
      for i = 0 to button_count - 1 do
        let bx = t.width - (button_count - i) * bw in
        let active = t.hover = i || t.pressed = i in
        let is_close = i = 2 in
        let (cr, cg, cb) =
          if active then
            if is_close then
              if t.pressed = i then (164, 32, 21) else (196, 43, 28)
            else
              mix t.fg t.bg (if t.pressed = i then 0.24 else 0.12)
          else t.bg
        in
        ignore (Tsdl.Sdl.set_render_draw_color renderer cr cg cb 255);
        let rect = Tsdl.Sdl.Rect.create ~x:bx ~y:0 ~w:bw ~h:h in
        ignore (Tsdl.Sdl.render_fill_rect renderer (Some rect));
        let (ir, ig, ib) =
          if is_close && active then (255, 255, 255) else t.fg
        in
        ignore (Tsdl.Sdl.set_render_draw_color renderer ir ig ib 255);
        let cx = bx + bw / 2 in
        let cy = h / 2 in
        (match i with
         | 0 ->
             let r = Tsdl.Sdl.Rect.create ~x:(cx - 5) ~y:(cy - 1) ~w:10 ~h:2 in
             ignore (Tsdl.Sdl.render_fill_rect renderer (Some r))
         | 1 ->
             if maximized then begin
               let back_l = cx - 3 and back_r = cx + 5 in
               let back_t = cy - 5 and back_b = cy + 3 in
               ignore (Tsdl.Sdl.render_draw_line renderer back_l back_t back_r back_t);
               ignore (Tsdl.Sdl.render_draw_line renderer back_r back_t back_r back_b);
               ignore (Tsdl.Sdl.render_draw_line renderer back_l back_t (back_l + 2) back_t);
               let front = Tsdl.Sdl.Rect.create ~x:(cx - 5) ~y:(cy - 3) ~w:8 ~h:8 in
               ignore (Tsdl.Sdl.render_draw_rect renderer (Some front))
             end else begin
               let r = Tsdl.Sdl.Rect.create ~x:(cx - 5) ~y:(cy - 5) ~w:10 ~h:10 in
               ignore (Tsdl.Sdl.render_draw_rect renderer (Some r))
             end
         | _ ->
             ignore (Tsdl.Sdl.render_draw_line renderer (cx - 4) (cy - 4) (cx + 4) (cy + 4));
             ignore (Tsdl.Sdl.render_draw_line renderer (cx - 4) (cy + 4) (cx + 4) (cy - 4)));
      done);
  Bogue.Sdl_area.update t.area;
  Bogue.Widget.update t.widget

let set_width (t : t) (w : int) : unit =
  let w = max 120 w in
  if w <> t.width then begin
    t.width <- w;
    render t
  end

let set_theme (t : t) ~(bg : int * int * int) ~(fg : int * int * int) : unit =
  if bg <> t.bg || fg <> t.fg then begin
    t.bg <- bg;
    t.fg <- fg;
    render t
  end

let attach_room (t : t) (r : Bogue.Layout.t) : unit =
  t.room <- Some r

let refresh (t : t) : unit = render t

let create ~(icon_path : string option) ~(font_path : string) ~(title : string)
    ~(bg : int * int * int) ~(fg : int * int * int)
    ~(on_minimize : unit -> unit)
    ~(on_toggle_max : unit -> unit)
    ~(on_close : unit -> unit) : t =
  let font =
    try Engine.open_font ~size:14 font_path
    with _ -> Engine.open_font ~size:14 Engine.default_font_path
  in
  let icon_h = 18 in
  let icon_path, icon_disp_w =
    match icon_path with
    | Some p when p <> "" && Sys.file_exists p ->
        (try
           Engine.ensure_image_init ();
           match Tsdl_image.Image.load p with
           | Ok surface ->
               let w, h = Tsdl.Sdl.get_surface_size surface in
               Tsdl.Sdl.free_surface surface;
               (Some p,
                max 1 (int_of_float
                         (float w *. float icon_h /. float (max 1 h) +. 0.5)))
           | Error _ -> (None, 0)
         with _ -> (None, 0))
    | _ -> (None, 0)
  in
  let initial_w = 580 in
  let style = Bogue.Style.of_bg (Bogue.Style.opaque_bg bg) in
  let widget =
    Bogue.Widget.sdl_area ~w:initial_w ~h:height ~style ()
  in
  let area = Bogue.Widget.get_sdl_area widget in
  let t = {
    widget; area; font; title;
    width = initial_w;
    bg; fg;
    hover = -1;
    pressed = -1;
    on_minimize; on_toggle_max; on_close;
    room = None;
    icon_path; icon_disp_w;
    icon_tex = ref None;
  } in
  let pointer_x ev =
    try
      let x, _ = Bogue.Mouse.pointer_pos ev in
      let x0 =
        match t.room with
        | Some r -> Bogue.Layout.xpos r
        | None -> 0
      in
      x - x0
    with _ -> -100000
  in
  Bogue.Widget.add_connection widget
    (Bogue.Widget.connect_main widget widget
       (fun _ _ ev ->
         match Bogue.Trigger.event_kind ev with
         | `Mouse_motion ->
             let b = button_at t (pointer_x ev) in
             if b <> t.hover then begin
               t.hover <- b;
               render t
             end
         | `Bogue_mouse_leave ->
             if t.hover <> -1 || t.pressed <> -1 then begin
               t.hover <- -1;
               t.pressed <- -1;
               render t
             end
         | _ -> ())
       (Bogue.Trigger.pointer_motion @ [Bogue.Trigger.mouse_leave]));
  Bogue.Widget.add_connection widget
    (Bogue.Widget.connect_main widget widget
       (fun _ _ ev ->
         let kind = Bogue.Trigger.event_kind ev in
         let button =
           if kind = `Mouse_button_down
           then Tsdl.Sdl.Event.get ev Tsdl.Sdl.Event.mouse_button_button
           else 0
         in
         if kind = `Finger_down || button = 1 then begin
           let b = button_at t (pointer_x ev) in
           if b >= 0 then begin
             t.pressed <- b;
             t.hover <- b;
             render t
           end
         end)
       Bogue.Trigger.buttons_down);
  Bogue.Widget.add_connection widget
    (Bogue.Widget.connect_main widget widget
       (fun _ _ ev ->
         let kind = Bogue.Trigger.event_kind ev in
         let button =
           if kind = `Mouse_button_up
           then Tsdl.Sdl.Event.get ev Tsdl.Sdl.Event.mouse_button_button
           else 0
         in
         if kind = `Finger_up || button = 1 then begin
           let b = t.pressed in
           t.pressed <- -1;
           if b >= 0 then begin
             t.hover <- button_at t (pointer_x ev);
             render t;
             match b with
             | 0 -> t.on_minimize ()
             | 1 ->
                 t.on_toggle_max ();
                 ignore (Bogue.Timeout.add 120 (fun () -> render t))
             | 2 -> t.on_close ()
             | _ -> ()
           end
         end)
       Bogue.Trigger.buttons_up);
  Bogue.Sync.push (fun () -> render t);
  t

let widget (t : t) : Bogue.Widget.t = t.widget
