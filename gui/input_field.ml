(** 单行输入框：基于 Bogue Sdl_area 自绘文本与清晰的竖线光标，
    支持中文输入法、字符过滤、最大长度、点击定位光标，样式跟随应用主题。
    替代 Bogue 内置 TextInput（其 FontAwesome 光标在输入框里只是一个小点）。 *)

type t = {
  widget : Bogue.Widget.t;
  area : Bogue.Sdl_area.t;
  width : int;
  height : int;
  font : Engine.font;
  prompt : string;
  filter : string -> bool;
  max_chars : int;
  bg_rgb : int * int * int;
  fg_rgb : int * int * int;
  prompt_rgb : int * int * int;
  border_rgb : int * int * int;
  on_change : t -> unit;
  on_submit : t -> unit;  (* 按回车或失去焦点时触发，用于提交延迟重排 *)
  mutable text : string;
  mutable cursor : int;   (* 字节偏移，始终在 UTF-8 字符边界 *)
  mutable offset : int;   (* 水平滚动像素 *)
  mutable sel_anchor : int option;  (* 鼠标拖选的起点（字节偏移） *)
  mutable dragging : bool;  (* 是否正在鼠标拖选 *)
  mutable caret_visible : bool;  (* 光标闪烁当前是否可见 *)
  mutable blink_gen : int;  (* 闪烁定时器代际，输入后重置 *)
  mutable blink_timeout : Bogue.Timeout.t option;
  mutable room : Bogue.Layout.t option;
  mutable caret_x : int;
  mutable caret_y : int;
  mutable caret_h : int;
}

let active_input : t option ref = ref None

let is_active (t : t) =
  match !active_input with
  | Some a -> a == t
  | None -> false

let has_keyboard_focus (t : t) =
  match t.room with
  | Some r ->
      (try
         let room : Bogue__B_layout.room = Obj.magic r in
         room.Bogue__B_layout.keyboard_focus = Some true
       with _ -> true)
  | None -> false

let prev_utf8 (s : string) (pos : int) : int =
  let rec back p =
    if p <= 0 then 0
    else if (Char.code s.[p - 1]) land 0xC0 = 0x80 then back (p - 1)
    else p - 1
  in
  back (min pos (String.length s))

let count_chars (s : string) : int =
  let n = String.length s in
  let i = ref 0 and c = ref 0 in
  while !i < n do
    i := Engine.utf8_next_pos s !i;
    incr c
  done;
  !c

(** 当前鼠标拖选范围（字节偏移），无选区时返回 None *)
let selection_range (t : t) : (int * int) option =
  match t.sel_anchor with
  | Some anchor when anchor <> t.cursor ->
      let n = String.length t.text in
      let norm p = Engine.clamp_utf8_boundary t.text (max 0 (min n p)) in
      let s = norm (min anchor t.cursor) in
      let e = norm (max anchor t.cursor) in
      if e > s then Some (s, e) else None
  | _ -> None

let motion_left_pressed ev =
  let state = Tsdl.Sdl.Event.get ev Tsdl.Sdl.Event.mouse_motion_state in
  Int32.logand state Tsdl.Sdl.Button.lmask <> 0l

(** 通知 SDL/IME 当前光标位置（中文候选框跟随输入框） *)
let update_text_input_rect (t : t) : unit =
  match t.room with
  | Some r ->
      (try
         let x = Bogue.Layout.xpos r + t.caret_x in
         let y = Bogue.Layout.ypos r + t.caret_y in
         let px, py = Bogue.Draw.to_pixels (x, y) in
         let pw, ph = Bogue.Draw.to_pixels (2, max 1 t.caret_h) in
         let rect =
           Tsdl.Sdl.Rect.create ~x:px ~y:py ~w:(max 1 pw) ~h:(max 1 ph)
         in
         Tsdl.Sdl.set_text_input_rect (Some rect)
       with _ -> ())
  | None -> ()

(** 每帧渲染后重新应用光标矩形（工具栏/菜单等也会覆盖 SDL 输入法矩形） *)
let refresh_active_text_input_rect () : unit =
  match !active_input with
  | Some t when has_keyboard_focus t -> update_text_input_rect t
  | _ -> ()

let render (t : t) : unit =
  let (br, bg, bb) = t.bg_rgb in
  let (fr, fg, fb) = t.fg_rgb in
  let (pr, pg, pb) = t.prompt_rgb in
  let (er, eg, eb) = t.border_rgb in
  let active = is_active t in
  let prefix = String.sub t.text 0 (max 0 (min t.cursor (String.length t.text))) in
  let caret_pw = Engine.display_width t.font ~char_spacing:0 prefix in
  let avail = max 10 (t.width - 12) in
  let offset = t.offset in
  let offset =
    if caret_pw - offset > avail then caret_pw - avail
    else if caret_pw - offset < 0 then caret_pw
    else offset
  in
  let offset = max 0 offset in
  t.offset <- offset;
  let text_x = 6 - offset in
  let line_h = max 1 t.font.Engine.line_skip in
  let caret_h = max 8 (min (t.height - 6) (line_h - 2)) in
  let caret_y = max 2 ((t.height - caret_h) / 2) in
  let caret_x = 6 + caret_pw - offset in
  t.caret_x <- caret_x;
  t.caret_y <- caret_y;
  t.caret_h <- caret_h;
  let show_prompt = t.text = "" && not active in
  let draw_text, color =
    if show_prompt then
      (t.prompt, Tsdl.Sdl.Color.create ~r:pr ~g:pg ~b:pb ~a:255)
    else
      (t.text, Tsdl.Sdl.Color.create ~r:fr ~g:fg ~b:fb ~a:255)
  in
  Bogue.Sdl_area.clear t.area;
  Bogue.Sdl_area.add t.area ~name:"bg" (fun renderer ->
    ignore (Tsdl.Sdl.set_render_draw_color renderer br bg bb 255);
    ignore (Tsdl.Sdl.render_clear renderer);
    ignore (Tsdl.Sdl.set_render_draw_color renderer er eg eb 255);
    let rect = Tsdl.Sdl.Rect.create ~x:0 ~y:0 ~w:t.width ~h:t.height in
    ignore (Tsdl.Sdl.render_draw_rect renderer (Some rect)));
  (* 鼠标拖选的背景高亮（在文字下方绘制） *)
  (match selection_range t with
   | Some (s, e) ->
       let sub p =
         Engine.display_width t.font ~char_spacing:0
           (String.sub t.text 0 (max 0 (min (String.length t.text) p)))
       in
       let x0 = max 0 (6 + sub s - offset) in
       let x1 = min t.width (6 + sub e - offset) in
       if x1 > x0 then begin
         let (br, bg, bb) = t.bg_rgb in
         let (sr, sg, sb) =
           if br + bg + bb < 360 then (58, 96, 140) else (184, 212, 240)
         in
         Bogue.Sdl_area.add t.area ~name:"selection" (fun renderer ->
             ignore (Tsdl.Sdl.set_render_draw_color renderer sr sg sb 255);
             let rect =
               Tsdl.Sdl.Rect.create ~x:x0 ~y:2 ~w:(x1 - x0)
                 ~h:(max 1 (t.height - 4))
             in
             ignore (Tsdl.Sdl.render_fill_rect renderer (Some rect)))
       end
   | None -> ());
  if draw_text <> "" then
    Bogue.Sdl_area.add t.area ~name:"text" (fun renderer ->
      match Tsdl_ttf.Ttf.render_utf8_blended t.font.Engine.ttf draw_text color with
      | Ok surface ->
          (match Tsdl.Sdl.create_texture_from_surface renderer surface with
           | Ok tex ->
               (match Tsdl.Sdl.query_texture tex with
                | Ok (_, _, (tw, th)) ->
                    let dst =
                      Tsdl.Sdl.Rect.create ~x:text_x
                        ~y:((t.height - th) / 2) ~w:tw ~h:th
                    in
                    ignore (Tsdl.Sdl.render_copy renderer tex ~dst)
                | Error _ -> ());
               Tsdl.Sdl.destroy_texture tex
           | Error _ -> ());
          Tsdl.Sdl.free_surface surface
      | Error _ -> ());
  if active && t.caret_visible then
    Bogue.Sdl_area.add t.area ~name:"cursor" (fun renderer ->
      ignore (Tsdl.Sdl.set_render_draw_color renderer fr fg fb 255);
      let rect =
        Tsdl.Sdl.Rect.create ~x:caret_x ~y:caret_y ~w:2 ~h:caret_h
      in
      ignore (Tsdl.Sdl.render_fill_rect renderer (Some rect)));
  Bogue.Sdl_area.update t.area;
  Bogue.Widget.update t.widget;
  if active then update_text_input_rect t

(** 光标闪烁：约 530ms 切换一次，仅在输入框处于激活状态时运行 *)
let blink_interval_ms = 530

let cancel_blink (t : t) : unit =
  (match t.blink_timeout with
   | Some tm ->
       Bogue.Timeout.cancel tm;
       t.blink_timeout <- None
   | None -> ());
  t.blink_gen <- t.blink_gen + 1

let rec schedule_blink (t : t) : unit =
  let gen = t.blink_gen in
  t.blink_timeout <-
    Some (Bogue.Timeout.add blink_interval_ms (fun () ->
      t.blink_timeout <- None;
      if t.blink_gen = gen && is_active t then begin
        t.caret_visible <- not t.caret_visible;
        render t;
        schedule_blink t
      end else
        t.caret_visible <- true))

(** 用户刚输入/移动光标/点击时让光标立刻显示并重新计时 *)
let wake_caret (t : t) : unit =
  cancel_blink t;
  t.caret_visible <- true;
  schedule_blink t

(** 光标活动并重绘 *)
let touch (t : t) : unit =
  wake_caret t;
  render t

let commit (t : t) : unit =
  wake_caret t;
  render t;
  t.on_change t

let set_cursor_from_x (t : t) (lx : int) : unit =
  match t.room with
  | None -> ()
  | Some _ ->
      let target = lx - 6 + t.offset in
      let n = String.length t.text in
      let best = ref 0 and best_diff = ref max_int in
      let pos = ref 0 in
      while !pos <= n do
        let prefix = String.sub t.text 0 !pos in
        let w = Engine.display_width t.font ~char_spacing:0 prefix in
        let d = abs (w - target) in
        if d < !best_diff then begin best := !pos; best_diff := d end;
        if !pos < n then pos := Engine.utf8_next_pos t.text !pos
        else pos := n + 1
      done;
      t.cursor <- !best;
      touch t

let focus (t : t) : unit =
  let prev = !active_input in
  active_input := Some t;
  (match prev with
   | Some p when p != t ->
       p.on_submit p;
       p.dragging <- false;
       p.sel_anchor <- None;
       cancel_blink p;
       p.caret_visible <- true;
       render p
   | _ -> ());
  (match t.room with
   | Some r -> (try Bogue.Layout.claim_keyboard_focus r with _ -> ())
   | None -> ());
  (try Tsdl.Sdl.start_text_input () with _ -> ());
  touch t;
  update_text_input_rect t;
  ignore (Bogue.Timeout.add 30 (fun () ->
    match !active_input with
    | Some e when e == t && has_keyboard_focus t -> update_text_input_rect t
    | _ -> ()))

let any_active () : bool =
  match !active_input with
  | Some t -> is_active t && has_keyboard_focus t
  | None -> false

let clear_active ?(submit = true) () : unit =
  (match !active_input with
   | Some t ->
       active_input := None;
       t.dragging <- false;
       t.sel_anchor <- None;
       cancel_blink t;
       t.caret_visible <- true;
       render t;
       if submit then t.on_submit t
   | None -> ());
  (try Tsdl.Sdl.stop_text_input () with _ -> ())

let delete_selection (t : t) : bool =
  match selection_range t with
  | None -> false
  | Some (s, e) ->
      let n = String.length t.text in
      t.text <- String.sub t.text 0 s ^ String.sub t.text e (n - e);
      t.cursor <- s;
      t.sel_anchor <- None;
      t.dragging <- false;
      true

let insert_text (t : t) (s : string) : unit =
  (* 有选区时先删除选中文字，再在光标处插入 *)
  let had_sel = delete_selection t in
  if not had_sel then begin
    t.sel_anchor <- None;
    t.dragging <- false
  end;
  (* 过滤输入字符（如数字输入框只接受数字），并限制最大字符数 *)
  let buf = Buffer.create (String.length s) in
  let count = ref (count_chars t.text) in
  let n = String.length s in
  let i = ref 0 in
  while !i < n do
    let next = Engine.utf8_next_pos s !i in
    let ch = String.sub s !i (next - !i) in
    if !count < t.max_chars && (ch <> "\n" && ch <> "\r") && t.filter ch then begin
      Buffer.add_string buf ch;
      incr count
    end;
    i := next
  done;
  let ins = Buffer.contents buf in
  if ins <> "" then begin
    let ntext = String.length t.text in
    let c = max 0 (min t.cursor ntext) in
    t.text <- String.sub t.text 0 c ^ ins ^ String.sub t.text c (ntext - c);
    t.cursor <- c + String.length ins;
    commit t
  end else if had_sel then
    commit t

let delete_prev (t : t) : unit =
  if delete_selection t then commit t
  else begin
    t.sel_anchor <- None;
    t.dragging <- false;
    if t.cursor > 0 then begin
      let p = prev_utf8 t.text t.cursor in
      let n = String.length t.text in
      t.text <- String.sub t.text 0 p ^ String.sub t.text t.cursor (n - t.cursor);
      t.cursor <- p;
      commit t
    end
  end

let delete_next (t : t) : unit =
  if delete_selection t then commit t
  else begin
    t.sel_anchor <- None;
    t.dragging <- false;
    let n = String.length t.text in
    if t.cursor < n then begin
      let next = Engine.utf8_next_pos t.text t.cursor in
      t.text <- String.sub t.text 0 t.cursor ^ String.sub t.text next (n - next);
      commit t
    end
  end

let move_left ?(select = false) (t : t) : unit =
  (match selection_range t with
   | Some (s, _) when not select ->
       t.cursor <- s;
       t.sel_anchor <- None;
       t.dragging <- false
   | _ ->
       if select then begin
         if t.sel_anchor = None then t.sel_anchor <- Some t.cursor
       end else begin
         t.sel_anchor <- None;
         t.dragging <- false
       end;
       if t.cursor > 0 then t.cursor <- prev_utf8 t.text t.cursor);
  touch t

let move_right ?(select = false) (t : t) : unit =
  (match selection_range t with
   | Some (_, e) when not select ->
       t.cursor <- e;
       t.sel_anchor <- None;
       t.dragging <- false
   | _ ->
       if select then begin
         if t.sel_anchor = None then t.sel_anchor <- Some t.cursor
       end else begin
         t.sel_anchor <- None;
         t.dragging <- false
       end;
       let n = String.length t.text in
       if t.cursor < n then t.cursor <- Engine.utf8_next_pos t.text t.cursor);
  touch t

let move_home ?(select = false) (t : t) : unit =
  if select then begin
    if t.sel_anchor = None then t.sel_anchor <- Some t.cursor
  end else begin
    t.sel_anchor <- None;
    t.dragging <- false
  end;
  t.cursor <- 0;
  touch t

let move_end ?(select = false) (t : t) : unit =
  if select then begin
    if t.sel_anchor = None then t.sel_anchor <- Some t.cursor
  end else begin
    t.sel_anchor <- None;
    t.dragging <- false
  end;
  t.cursor <- String.length t.text;
  touch t

let select_all (t : t) : unit =
  let n = String.length t.text in
  if n > 0 then begin
    t.sel_anchor <- Some 0;
    t.cursor <- n;
    touch t
  end

let copy_selection (t : t) : unit =
  match selection_range t with
  | Some (s, e) ->
      let text = String.sub t.text s (e - s) in
      if text <> "" then
        (try ignore (Tsdl.Sdl.set_clipboard_text text) with _ -> ())
  | None -> ()

let cut_selection (t : t) : unit =
  match selection_range t with
  | Some _ ->
      copy_selection t;
      if delete_selection t then commit t
  | None -> ()

let paste_clipboard (t : t) : unit =
  match Tsdl.Sdl.get_clipboard_text () with
  | Ok s -> insert_text t s
  | Error _ -> ()

let key_down ?(shift = false) (t : t) (key : int) : unit =
  if key = Tsdl.Sdl.K.return || key = Tsdl.Sdl.K.kp_enter then t.on_submit t
  else if key = Tsdl.Sdl.K.backspace then delete_prev t
  else if key = Tsdl.Sdl.K.delete then delete_next t
  else if key = Tsdl.Sdl.K.left then move_left ~select:shift t
  else if key = Tsdl.Sdl.K.right then move_right ~select:shift t
  else if key = Tsdl.Sdl.K.home then move_home ~select:shift t
  else if key = Tsdl.Sdl.K.kend then move_end ~select:shift t

let get_text (t : t) : string = t.text
let set_text (t : t) (s : string) : unit =
  t.text <- s;
  t.cursor <- String.length s;
  t.offset <- 0;
  t.sel_anchor <- None;
  t.dragging <- false;
  touch t;
  t.on_change t
let widget (t : t) : Bogue.Widget.t = t.widget
let layout (t : t) : Bogue.Layout.t option = t.room
let height (t : t) : int = t.height
let uint_filter s =
  String.length s = 1 && s.[0] >= '0' && s.[0] <= '9'

let create ?(font_size = 14) ?(prompt = "") ?(filter = fun _ -> true)
    ?(max_chars = 256) ?(bg_rgb = (255, 255, 255))
    ?(fg_rgb = (30, 30, 30)) ?(prompt_rgb = (140, 140, 140))
    ?(border_rgb = (180, 180, 180)) ?(on_change = fun _ -> ())
    ?(on_submit = fun _ -> ())
    ~(width : int) ~(height : int) (initial : string) : t =
  let font =
    try Engine.open_font ~size:font_size Engine.default_font_path
    with _ -> Engine.open_font ~size:font_size Engine.default_font_path
  in
  let style = Bogue.Style.of_bg (Bogue.Style.opaque_bg bg_rgb) in
  let widget =
    Bogue.Widget.sdl_area ~w:width ~h:height ~style ()
  in
  let area = Bogue.Widget.get_sdl_area widget in
  let initial =
    if String.length initial > 0 then initial else ""
  in
  let t = {
    widget; area; width; height; font;
    prompt; filter; max_chars;
    bg_rgb; fg_rgb; prompt_rgb; border_rgb; on_change; on_submit;
    text = initial;
    cursor = String.length initial;
    offset = 0;
    sel_anchor = None;
    dragging = false;
    caret_visible = true;
    blink_gen = 0;
    blink_timeout = None;
    room = None;
    caret_x = 6; caret_y = 4; caret_h = max 8 (font.Engine.line_skip - 2);
  } in
  let handle _ _ ev =
    match Bogue.Trigger.event_kind ev with
    | `Text_input ->
        let s = Tsdl.Sdl.Event.get ev Tsdl.Sdl.Event.text_input_text in
        insert_text t s
    | `Key_down ->
        let key = Tsdl.Sdl.Event.get ev Tsdl.Sdl.Event.keyboard_keycode in
        let mods = Tsdl.Sdl.Event.get ev Tsdl.Sdl.Event.keyboard_keymod in
        let ctrl =
          mods land (Tsdl.Sdl.Kmod.ctrl lor Tsdl.Sdl.Kmod.gui) <> 0
        in
        let shift = mods land Tsdl.Sdl.Kmod.shift <> 0 in
        if ctrl then begin
          if key = Tsdl.Sdl.K.a then select_all t
          else if key = Tsdl.Sdl.K.c then copy_selection t
          else if key = Tsdl.Sdl.K.x then cut_selection t
          else if key = Tsdl.Sdl.K.v then paste_clipboard t
        end else
          key_down ~shift t key
    | `Mouse_button_down | `Finger_down ->
        let is_left =
          match Bogue.Trigger.event_kind ev with
          | `Mouse_button_down ->
              Tsdl.Sdl.Event.get ev Tsdl.Sdl.Event.mouse_button_button = 1
          | _ -> true
        in
        if is_left then begin
          focus t;
          t.sel_anchor <- None;
          t.dragging <- true;
          (match t.room with
           | Some r ->
               let mx, _ = Bogue.Mouse.pointer_pos ev in
               set_cursor_from_x t (mx - Bogue.Layout.xpos r)
           | None -> ());
          t.sel_anchor <- Some t.cursor;
          touch t
        end
    | `Mouse_motion ->
        if t.dragging then begin
          if motion_left_pressed ev then begin
            match t.room with
            | Some r ->
                let mx, _ = Bogue.Mouse.pointer_pos ev in
                set_cursor_from_x t (mx - Bogue.Layout.xpos r)
            | None -> ()
          end else begin
            t.dragging <- false;
            (match t.sel_anchor with
             | Some a when a = t.cursor -> t.sel_anchor <- None
             | _ -> ());
            touch t
          end
        end
    | `Mouse_button_up | `Finger_up ->
        if t.dragging then begin
          t.dragging <- false;
          (match t.sel_anchor with
           | Some a when a = t.cursor -> t.sel_anchor <- None
           | _ -> ());
          touch t
        end
    | _ -> ()
  in
  Bogue.Widget.add_connection widget
    (Bogue.Widget.connect_main widget widget handle
       ([Bogue.Trigger.text_input; Bogue.Trigger.key_down]
        @ Bogue.Trigger.buttons_down
        @ Bogue.Trigger.buttons_up
        @ Bogue.Trigger.pointer_motion));
  let room =
    Bogue.Layout.resident ~w:width ~h:height ~keyboard_focus:true widget
  in
  t.room <- Some room;
  Bogue.Sync.push (fun () -> render t);
  t
