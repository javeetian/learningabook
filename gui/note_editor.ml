(** 多行笔记编辑器：基于 Bogue Sdl_area 自绘文本，支持回车换行、
    退格/删除、方向键移动光标、Home/End、软换行显示。
    编辑器高度随内容行数自适应（超过上限后在固定高度内滚动）。
    用于在笔记卡片中编辑笔记。 *)

type dline = {
  d_text : string;
  d_start : int;  (* 在原文中的字节起止 *)
  d_end : int;
}

(* 编辑器最大高度：内容再多也在框内滚动，避免撑出笔记栏 *)
let max_editor_height = 280

type t = {
  mutable widget : Bogue.Widget.t;
  area : Bogue.Sdl_area.t;
  width : int;
  mutable height : int;
  font : Engine.font;
  mutable text : string;
  mutable cursor : int;  (* 字节偏移，始终在 UTF-8 字符边界 *)
  mutable scroll : int;  (* 第一个可见显示行 *)
  mutable room : Bogue.Layout.t option;
  (* 当前光标/行在编辑器内的逻辑位置，用于设置 IME 候选框位置 *)
  mutable caret_x : int;
  mutable caret_y : int;
  mutable caret_h : int;
  bg_rgb : int * int * int;
  fg_rgb : int * int * int;
  on_cancel : unit -> unit;
  on_change : t -> unit;
  on_height_change : t -> unit;
}

let prev_utf8 (s : string) (pos : int) : int =
  let n = String.length s in
  let rec back p =
    if p <= 0 then 0
    else
      let c = Char.code s.[p - 1] in
      if c land 0xC0 <> 0x80 then p - 1 else back (p - 1)
  in
  back (min pos n)

(** 把文本按宽度软换行，并记录每个显示行对应的原文字节范围 *)
let display_lines ~(width : int) ~(font : Engine.font) (text : string)
    : dline list =
  let max_w = max 20 (width - 12) in
  let lines = ref [] in
  let add_line s a b = lines := { d_text = s; d_start = a; d_end = b } :: !lines in
  let n = String.length text in
  let flush_para s e =
    if s >= e then add_line "" s e
    else begin
      let cur_s = ref s in
      let cur_e = ref s in
      let cur_w = ref 0 in
      let i = ref s in
      while !i < e do
        let next = Engine.utf8_next_pos text !i in
        let ch = String.sub text !i (next - !i) in
        let w = Engine.display_width font ~char_spacing:0 ch in
        if !cur_w + w > max_w && !cur_e > !cur_s then begin
          add_line (String.sub text !cur_s (!cur_e - !cur_s)) !cur_s !cur_e;
          cur_s := !i;
          cur_e := !i;
          cur_w := 0
        end;
        cur_e := next;
        cur_w := !cur_w + w;
        i := next
      done;
      add_line (String.sub text !cur_s (!cur_e - !cur_s)) !cur_s !cur_e
    end
  in
  let i = ref 0 in
  let pstart = ref 0 in
  while !i <= n do
    if !i = n || text.[!i] = '\n' then begin
      flush_para !pstart !i;
      pstart := !i + 1
    end;
    incr i
  done;
  List.rev !lines

let line_height (font : Engine.font) : int = max 1 font.Engine.line_skip

(** 按当前文本的行数计算编辑器高度（适配内容高度） *)
let fit_height ~(width : int) ~(font : Engine.font) (text : string) : int =
  let n = max 1 (List.length (display_lines ~width ~font text)) in
  min max_editor_height (n * line_height font + 8)

let find_cursor_line (lines : dline array) (cursor : int) : int =
  let last = Array.length lines - 1 in
  let rec loop i =
    if i >= last then last
    else
      let l = lines.(i) in
      if cursor >= l.d_start && cursor <= l.d_end then i
      else loop (i + 1)
  in
  if last < 0 then 0 else loop 0

(** 告诉 SDL/IME 当前光标所在文字行的位置，Windows 下中文输入法候选词
    窗口依赖这个矩形定位；候选框应出现在当前编辑文字下方。 *)
let active_editor : t option ref = ref None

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

(** 重绘编辑器内容与光标 *)
let render (t : t) : unit =
  let lines = Array.of_list (display_lines ~width:t.width ~font:t.font t.text) in
  let line_h = line_height t.font in
  let vis = max 1 ((t.height - 8) / line_h) in
  let cline = find_cursor_line lines t.cursor in
  if cline < t.scroll then t.scroll <- cline
  else if cline >= t.scroll + vis then t.scroll <- cline - vis + 1;
  let max_scroll = max 0 (Array.length lines - vis) in
  t.scroll <- max 0 (min t.scroll max_scroll);
  let scroll = t.scroll in
  let (br, bg, bb) = t.bg_rgb in
  let (fr, fg, fb) = t.fg_rgb in
  let fg_color = Tsdl.Sdl.Color.create ~r:fr ~g:fg ~b:fb ~a:255 in
  Bogue.Sdl_area.clear t.area;
  Bogue.Sdl_area.add t.area ~name:"bg" (fun renderer ->
    ignore (Tsdl.Sdl.set_render_draw_color renderer br bg bb 255);
    ignore (Tsdl.Sdl.render_clear renderer));
  Array.iteri (fun idx (l : dline) ->
    if idx >= scroll && idx < scroll + vis && l.d_text <> "" then begin
      let y = 4 + (idx - scroll) * line_h in
      Bogue.Sdl_area.add t.area ~name:"line" (fun renderer ->
        match Tsdl_ttf.Ttf.render_utf8_blended t.font.Engine.ttf l.d_text fg_color with
        | Ok surface ->
            (match Tsdl.Sdl.create_texture_from_surface renderer surface with
             | Ok tex ->
                 (match Tsdl.Sdl.query_texture tex with
                  | Ok (_, _, (tw, th)) ->
                      let dst = Tsdl.Sdl.Rect.create ~x:6 ~y ~w:tw ~h:th in
                      ignore (Tsdl.Sdl.render_copy renderer tex ~dst)
                  | Error _ -> ());
                 Tsdl.Sdl.destroy_texture tex
             | Error _ -> ());
            Tsdl.Sdl.free_surface surface
        | Error _ -> ())
    end
  ) lines;
  let cl = if Array.length lines = 0 then { d_text = ""; d_start = 0; d_end = 0 }
           else lines.(max 0 (min cline (Array.length lines - 1))) in
  let local = max 0 (min (t.cursor - cl.d_start) (String.length cl.d_text)) in
  let local = Engine.clamp_utf8_boundary cl.d_text local in
  let prefix = String.sub cl.d_text 0 local in
  let cx = 6 + Engine.display_width t.font ~char_spacing:0 prefix in
  let cy = 4 + (max 0 (cline - scroll)) * line_h in
  t.caret_x <- cx;
  t.caret_y <- cy;
  t.caret_h <- max 1 line_h;
  Bogue.Sdl_area.add t.area ~name:"cursor" (fun renderer ->
    ignore (Tsdl.Sdl.set_render_draw_color renderer fr fg fb 255);
    let rect = Tsdl.Sdl.Rect.create ~x:cx ~y:cy ~w:2 ~h:(max 1 (line_h - 2)) in
    ignore (Tsdl.Sdl.render_fill_rect renderer (Some rect)));
  Bogue.Sdl_area.update t.area;
  Bogue.Widget.update t.widget;
  update_text_input_rect t

let editor_has_focus (t : t) : bool =
  match t.room with
  | Some r ->
      (try
         let room : Bogue__B_layout.room = Obj.magic r in
         room.Bogue__B_layout.keyboard_focus = Some true
       with _ -> true)
  | None -> false

(** 每帧渲染后重新应用光标矩形：工具栏的 Bogue TextInput 每帧都会用
    自己的位置覆盖 SDL 输入法矩形，必须在它们显示完之后再设置一次。 *)
let refresh_active_text_input_rect () : unit =
  match !active_editor with
  | Some t when editor_has_focus t -> update_text_input_rect t
  | _ -> ()

let clear_active_editor () : unit = active_editor := None

let any_active () : bool =
  match !active_editor with
  | Some t -> editor_has_focus t
  | None -> false

let focus (t : t) : unit =
  active_editor := Some t;
  (match t.room with
   | Some r -> (try Bogue.Layout.claim_keyboard_focus r with _ -> ())
   | None -> ());
  update_text_input_rect t;
  (try Tsdl.Sdl.start_text_input () with _ -> ());
  update_text_input_rect t;
  (* 布局位置可能在本帧稍后才更新，再补一次候选框位置 *)
  ignore (Bogue.Timeout.add 30 (fun () ->
    match !active_editor with
    | Some e when e == t -> update_text_input_rect t
    | _ -> ()))

(** 文本或光标改变后统一刷新：重绘、同步编辑草稿、行数变化时请求调整高度 *)
let commit (t : t) : unit =
  let needed = fit_height ~width:t.width ~font:t.font t.text in
  let size_changed = needed <> t.height in
  if size_changed then t.height <- needed;
  render t;
  t.on_change t;
  if size_changed then t.on_height_change t

let insert_text (t : t) (s : string) : unit =
  if s <> "" then begin
    let n = String.length t.text in
    let c = max 0 (min t.cursor n) in
    t.text <- String.sub t.text 0 c ^ s ^ String.sub t.text c (n - c);
    t.cursor <- c + String.length s;
    commit t
  end

let delete_prev (t : t) : unit =
  if t.cursor > 0 then begin
    let p = prev_utf8 t.text t.cursor in
    let n = String.length t.text in
    t.text <- String.sub t.text 0 p ^ String.sub t.text t.cursor (n - t.cursor);
    t.cursor <- p;
    commit t
  end

let delete_next (t : t) : unit =
  let n = String.length t.text in
  if t.cursor < n then begin
    let next = Engine.utf8_next_pos t.text t.cursor in
    t.text <- String.sub t.text 0 t.cursor ^ String.sub t.text next (n - next);
    commit t
  end

let move_left (t : t) : unit =
  if t.cursor > 0 then begin
    t.cursor <- prev_utf8 t.text t.cursor;
    commit t
  end

let move_right (t : t) : unit =
  let n = String.length t.text in
  if t.cursor < n then begin
    t.cursor <- Engine.utf8_next_pos t.text t.cursor;
    commit t
  end

let move_line (t : t) (dir : int) : unit =
  let lines = Array.of_list (display_lines ~width:t.width ~font:t.font t.text) in
  let cline = find_cursor_line lines t.cursor in
  let target = cline + dir in
  if target >= 0 && target < Array.length lines then begin
    let cur = lines.(cline) in
    let col = t.cursor - cur.d_start in
    let tl = lines.(target) in
    let local = max 0 (min col (String.length tl.d_text)) in
    let local = Engine.clamp_utf8_boundary tl.d_text local in
    t.cursor <- tl.d_start + local;
    commit t
  end

let move_home (t : t) : unit =
  let lines = Array.of_list (display_lines ~width:t.width ~font:t.font t.text) in
  let cline = find_cursor_line lines t.cursor in
  if Array.length lines > 0 then begin
    t.cursor <- lines.(cline).d_start;
    commit t
  end

let move_end (t : t) : unit =
  let lines = Array.of_list (display_lines ~width:t.width ~font:t.font t.text) in
  let cline = find_cursor_line lines t.cursor in
  if Array.length lines > 0 then begin
    t.cursor <- lines.(cline).d_end;
    commit t
  end

let key_down (t : t) (key : int) : unit =
  if key = Tsdl.Sdl.K.return || key = Tsdl.Sdl.K.kp_enter then insert_text t "\n"
  else if key = Tsdl.Sdl.K.backspace then delete_prev t
  else if key = Tsdl.Sdl.K.delete then delete_next t
  else if key = Tsdl.Sdl.K.left then move_left t
  else if key = Tsdl.Sdl.K.right then move_right t
  else if key = Tsdl.Sdl.K.up then move_line t (-1)
  else if key = Tsdl.Sdl.K.down then move_line t 1
  else if key = Tsdl.Sdl.K.home then move_home t
  else if key = Tsdl.Sdl.K.kend then move_end t
  else if key = Tsdl.Sdl.K.escape then t.on_cancel ()

let get_text (t : t) : string = t.text

let get_cursor (t : t) : int = t.cursor

let get_scroll (t : t) : int = t.scroll

let height (t : t) : int = t.height

let widget (t : t) : Bogue.Widget.t = t.widget

let layout (t : t) : Bogue.Layout.t option = t.room

let create ~(width : int) ~(initial : string)
    ~(font : Engine.font) ~(bg_rgb : int * int * int)
    ~(fg_rgb : int * int * int) ~(on_cancel : unit -> unit)
    ?(cursor_pos : int = -1) ?(scroll : int = 0)
    ?(on_change : t -> unit = fun _ -> ())
    ?(on_height_change : t -> unit = fun _ -> ())
    () : t =
  let height = fit_height ~width ~font initial in
  let style = Bogue.Style.of_bg (Bogue.Style.opaque_bg bg_rgb) in
  let widget = Bogue.Widget.sdl_area ~w:width ~h:height ~style () in
  let area = Bogue.Widget.get_sdl_area widget in
  let initial_len = String.length initial in
  let cursor =
    if cursor_pos < 0 then initial_len
    else Engine.clamp_utf8_boundary initial (min initial_len cursor_pos)
  in
  let t = {
    widget; area; width; height; font;
    text = initial;
    cursor;
    scroll = max 0 scroll;
    room = None;
    caret_x = 6;
    caret_y = 4;
    caret_h = line_height font;
    bg_rgb; fg_rgb; on_cancel; on_change; on_height_change;
  } in
  let handle _ _ ev =
    match Bogue.Trigger.event_kind ev with
    | `Text_input ->
        let s = Tsdl.Sdl.Event.get ev Tsdl.Sdl.Event.text_input_text in
        insert_text t s
    | `Key_down ->
        let key = Tsdl.Sdl.Event.get ev Tsdl.Sdl.Event.keyboard_keycode in
        key_down t key
    | `Mouse_button_down | `Finger_down ->
        focus t
    | _ -> ()
  in
  Bogue.Widget.add_connection widget
    (Bogue.Widget.connect_main widget widget handle
       ([Bogue.Trigger.text_input; Bogue.Trigger.key_down]
        @ Bogue.Trigger.buttons_down));
  let room =
    Bogue.Layout.resident ~w:width ~h:height
      ~keyboard_focus:true widget
  in
  t.room <- Some room;
  (* 下一帧窗口就绪后请求键盘焦点并激活 SDL 文本输入 *)
  Bogue.Sync.push (fun () -> focus t; render t);
  t
