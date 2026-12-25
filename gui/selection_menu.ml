(** 阅读区右键菜单：高亮色板/样式、笔记新建与删除、复制、翻译入口及弹出定位。 *)

open Runtime_state
open Ui_colors
open Annotation_model
open Fixed_page_render

type host = {
  h_add_highlight_range : color:string -> style:string -> int -> int -> int -> unit;
  h_create_blank_note_for_range : int -> int -> int -> Db.highlight option -> unit;
  h_delete_highlight_by_id : int -> unit;
  h_delete_note_by_id : int -> unit;
  h_refresh_page_highlights : unit -> unit;
  h_reset_selection : unit -> unit;
  h_selected_text : int -> int -> int -> string;
}

let host_ref : host option ref = ref None
let set_host h = host_ref := Some h
let get_host () = match !host_ref with Some h -> h | None -> failwith "selection menu host not initialized"
let h_add_highlight_range ?(color = default_highlight_color) ?(style = "highlight") ch s e =
  (get_host ()).h_add_highlight_range ~color ~style ch s e
let h_create_blank_note_for_range a0 a1 a2 a3 = (get_host ()).h_create_blank_note_for_range a0 a1 a2 a3
let h_delete_highlight_by_id a0 = (get_host ()).h_delete_highlight_by_id a0
let h_delete_note_by_id a0 = (get_host ()).h_delete_note_by_id a0
let h_refresh_page_highlights () = (get_host ()).h_refresh_page_highlights ()
let h_reset_selection () = (get_host ()).h_reset_selection ()
let h_selected_text a0 a1 a2 = (get_host ()).h_selected_text a0 a1 a2

let cancel_palette_click () =
  incr palette_click_gen;
  (match !palette_click_timeout with
   | Some t -> Bogue.Timeout.cancel t; palette_click_timeout := None
   | None -> ());
  palette_click_pending := false


(* ── 右键菜单：高亮/取消高亮、笔记/删除笔记、翻译 ── *)

let stop_selection_menu_poll () =
  incr selection_menu_gen;
  (match !selection_menu_poll with
   | Some t -> Bogue.Timeout.cancel t
   | None -> ());
  selection_menu_poll := None;
  selection_menu_bounds := None;
  selection_menu_armed := false

let close_selection_menu () =
  cancel_palette_click ();
  stop_selection_menu_poll ();
  match !selection_menu_ref with
  | Some (popup, screen) ->
      Bogue.Layout.hide ~duration:0 popup;
      Bogue.Layout.hide ~duration:0 screen
  | None -> ()

let () = close_selection_menu_ref := close_selection_menu

(** 主题/语言变化后销毁旧的右键菜单，下次右键时按当前配色和文案重新创建 *)
let reset_selection_menu () =
  close_selection_menu ();
  match !selection_menu_ref with
  | None -> ()
  | Some (popup, screen) ->
      (match !root_layout_ref with
       | Some root ->
           (try
              let rooms = Bogue.Layout.get_rooms root in
              let same_room a b =
                Bogue__B_layout.equal
                  (Obj.magic a : Bogue__B_layout.room)
                  (Obj.magic b : Bogue__B_layout.room)
              in
              let kept =
                List.filter (fun r ->
                    not (same_room r popup)
                    && not (same_room r screen)) rooms
              in
              Bogue.Layout.set_rooms root ~sync:false kept
            with _ -> ())
       | None -> ());
      selection_menu_ref := None;
      selection_menu_highlight_btn := None;
      selection_menu_note_btn := None;
      selection_menu_palette_btn := None

let rec poll_selection_menu gen =
  if gen <> !selection_menu_gen then ()
  else match !selection_menu_bounds with
  | None -> ()
  | Some (bx, by, bw, bh) ->
      let mask, _ = Tsdl.Sdl.get_mouse_state () in
      (* 只响应左键：右键用于打开/重新定位菜单，避免按住或快速连点右键时误关 *)
      let left_pressed = Int32.logand mask Tsdl.Sdl.Button.lmask <> 0l in
      let elapsed = Unix.gettimeofday () -. !selection_menu_opened_at in
      if elapsed >= 0.12 then begin
        if not !selection_menu_armed then begin
          (* 打开菜单的那次点击先松开，之后再检测下一次点击 *)
          if not left_pressed then selection_menu_armed := true
        end else if left_pressed then begin
          let x, y = Bogue.Mouse.pos () in
          if x < bx || x > bx + bw || y < by || y > by + bh then
            close_selection_menu ()
        end
      end;
      if gen = !selection_menu_gen && !selection_menu_bounds <> None then
        selection_menu_poll :=
          Some (Bogue.Timeout.add 15 (fun () -> poll_selection_menu gen))

let on_selection_menu_copy () =
  let range = !menu_range_ref in
  close_selection_menu ();
  match range with
  | Some (ch, s, e) ->
      let text = h_selected_text ch s e in
      if text <> "" then
        (try ignore (Tsdl.Sdl.set_clipboard_text text) with _ -> ())
  | None -> ()

let on_selection_menu_highlight () =
  let range = !menu_range_ref in
  let existing = !menu_highlight_ref in
  close_selection_menu ();
  match range, existing with
  | Some _, Some h ->
      (* 已高亮：取消高亮 *)
      h_reset_selection ();
      h_delete_highlight_by_id h.Db.h_id
  | Some (ch, s, e), None ->
      (* 未高亮：使用上次设置的颜色正常创建高亮 *)
      h_reset_selection ();
      h_add_highlight_range ~color:(current_highlight_color ()) ch s e
  | _ -> ()

let on_selection_menu_note () =
  let range = !menu_range_ref in
  let existing_note = !menu_note_ref in
  let existing_highlight = !menu_highlight_ref in
  close_selection_menu ();
  match range with
  | Some (ch, s, e) ->
      (match existing_note with
       | Some n ->
           (* 已有笔记：删除笔记 *)
           h_reset_selection ();
           h_delete_note_by_id n.Db.n_id
       | None ->
           (* 没有笔记：新建空白笔记并打开 editor 编辑 *)
           h_create_blank_note_for_range ch s e existing_highlight)
  | None -> ()

(* 右键调色板/样式：已有高亮则修改颜色或样式，未高亮则按点击的颜色/样式新建 *)
let apply_highlight_color (ch : int) (s : int) (e : int)
    (existing : Db.highlight option) (color : string) =
  let color = remember_highlight_color color in
  h_reset_selection ();
  match existing with
  | Some h ->
      (match !db_ref with
       | Some db ->
           (try Db.update_highlight_color db h.Db.h_id color with _ -> ())
       | None -> ());
      h_refresh_page_highlights ();
      render_underlines_only ();
      !refresh_notes_ref ()
  | None ->
      h_add_highlight_range ~color ~style:"highlight" ch s e

let on_selection_menu_color (color : string) =
  let range = !menu_range_ref in
  let existing = !menu_highlight_ref in
  close_selection_menu ();
  match range with
  | Some (ch, s, e) -> apply_highlight_color ch s e existing color
  | None -> ()

(** 「...」按钮：单击把当前高亮/选区改为上次设置的颜色，双击打开色盘选择颜色 *)
let on_selection_menu_palette_click () =
  let now = Unix.gettimeofday () in
  match !menu_range_ref with
  | None -> ()
  | Some (ch, s, e) ->
      let existing = !menu_highlight_ref in
      if !palette_click_pending && now -. !palette_click_last <= 0.35 then begin
        cancel_palette_click ();
        close_selection_menu ();
        !show_highlight_palette_ref ch s e existing
      end else begin
        cancel_palette_click ();
        palette_click_last := now;
        palette_click_pending := true;
        let gen = !palette_click_gen in
        palette_click_timeout :=
          Some (Bogue.Timeout.add 360 (fun () ->
            if gen = !palette_click_gen && !palette_click_pending then begin
              palette_click_pending := false;
              palette_click_timeout := None;
              close_selection_menu ();
              apply_highlight_color ch s e existing (custom_highlight_color ())
            end))
      end

let on_selection_menu_style (style : string) =
  let range = !menu_range_ref in
  let existing = !menu_highlight_ref in
  close_selection_menu ();
  match range with
  | Some (ch, s, e) ->
      h_reset_selection ();
      (match existing with
       | Some h ->
           (match !db_ref with
            | Some db ->
                (try Db.update_highlight_style db h.Db.h_id style with _ -> ())
            | None -> ());
           h_refresh_page_highlights ();
           render_underlines_only ();
           !refresh_notes_ref ()
       | None ->
           h_add_highlight_range ~color:(current_highlight_color ()) ~style ch s e)
  | None -> ()

(** 色块行末「...」按钮的配色：背景为当前高亮颜色，文字按亮度自动取黑/白 *)
let palette_button_palette ((r, g, b) : int * int * int) =
  let dark = 0.299 *. float r +. 0.587 *. float g +. 0.114 *. float b < 150.0 in
  let hover = if dark then rgb_shift (r, g, b) 24 else rgb_shift (r, g, b) (-16) in
  let press = if dark then rgb_shift (r, g, b) 36 else rgb_shift (r, g, b) (-28) in
  let border = if dark then rgb_shift (r, g, b) 45 else rgb_shift (r, g, b) (-45) in
  let fg = if dark then (255, 255, 255) else (24, 24, 24) in
  (hover, press, border, fg)

let build_selection_menu (root : Bogue.Layout.t)
    (sel : Gui_plugin_intf.selection_menu_context) :
    Bogue.Layout.t * Bogue.Layout.t =
  let open Bogue in
  let theme_mode =
    match !kernel_ref with
    | Some k -> (Kernel.get_ctx k).Plugin_intf.theme
    | None -> `Light
  in
  let (r, g, b) = (Styles.get_theme theme_mode).Styles.sidebar_bg in
  let menu_w = 220 in
  let item text action =
    Layout.resident ~w:menu_w ~h:30
      (Widget.button ~kind:Button.Trigger text ~action) in
  let plugin_sections =
    try
      Gui_plugin_registry.resolved_selection_menu_sections
        Gui_plugin_registry.default sel
    with _ -> []
  in
  let plugin_items =
    try
      Gui_plugin_registry.resolved_selection_menu_items
        Gui_plugin_registry.default sel
    with _ -> []
  in
  let copy_section =
    (0, item (Locale.tr "menu.copy")
          (fun _ -> on_selection_menu_copy ()))
  in
  let seq = ref 0 in
  let tagged order layout =
    incr seq;
    (order, !seq, layout)
  in
  let section_parts =
    List.map (fun (order, layout) -> tagged order layout) plugin_sections
  in
  let item_parts =
    List.map (fun (it : Gui_plugin_registry.resolved_selection_menu_item) ->
      tagged it.Gui_plugin_registry.rsmi_order
        (item it.Gui_plugin_registry.rsmi_label
           (fun _ -> it.Gui_plugin_registry.rsmi_action ()))) plugin_items
  in
  let all_sections =
    tagged 0 (snd copy_section) :: section_parts @ item_parts
    |> List.sort (fun (o1, s1, _) (o2, s2, _) ->
         let c = compare o1 o2 in
         if c <> 0 then c else compare s1 s2)
    |> List.map (fun (_, _, layout) -> layout)
  in
  let popup = Layout.tower ~name:"selection_menu" ~sep:2 ~margins:6
      ~background:(Layout.opaque_bg (r, g, b)) all_sections in
  let screen = Popup.attach root popup in
  Layout.disable_resize popup;
  (* 点击菜单外任意区域（由全屏透明遮罩接收）自动关闭菜单；
     刚打开时短暂免疫，避免快速连点右键/点击穿透把菜单误关；
     点在菜单范围内的空白边距/分隔线上也不关闭 *)
  let screen_widget = Layout.widget screen in
  Widget.add_connection screen_widget
    (Widget.connect_main screen_widget screen_widget
       (fun _ _ ev ->
         let kind = Trigger.event_kind ev in
         let elapsed = Unix.gettimeofday () -. !selection_menu_opened_at in
         let button =
           if kind = `Mouse_button_down
           then Tsdl.Sdl.Event.get ev Tsdl.Sdl.Event.mouse_button_button
           else 0
         in
         let allowed =
           match kind with
           | `Mouse_button_down when button = 1 -> elapsed >= 0.12
           | `Mouse_button_down when button = 3 -> elapsed >= 0.5
           | `Finger_down -> elapsed >= 0.12
           | _ -> false
         in
         if allowed then begin
           let x, y =
             try Mouse.pointer_pos ev with _ -> Mouse.pos ()
           in
           let inside =
             match !selection_menu_bounds with
             | Some (bx, by, bw, bh) ->
                 x >= bx && x <= bx + bw && y >= by && y <= by + bh
             | None -> false
           in
           if not inside then close_selection_menu ()
         end)
       Trigger.buttons_down);
  (popup, screen)

(** 更新色块行末「...」按钮的背景为当前高亮颜色（无高亮时为默认黄色） *)
let set_palette_button_color (rgb : int * int * int) =
  match !selection_menu_palette_btn with
  | None -> ()
  | Some w ->
      (try
         let open Bogue in
         let (hover, press, border, fg) = palette_button_palette rgb in
         let mk bg border_col =
           Bogue__B_style.create
             ~background:(Bogue__B_style.opaque_bg bg)
             ~border:(Bogue__B_style.mk_border
                        (Bogue__B_style.mk_line
                           ~color:(Bogue__B_draw.opaque border_col)
                           ~width:1 ()))
             ()
         in
         let btn = Bogue__B_widget.get_button (Obj.magic w : Bogue__B_widget.t) in
         Bogue__B_box.set_style btn.Bogue__B_button.box_off (mk rgb border);
         Bogue__B_box.set_style btn.Bogue__B_button.box_on (mk press border);
         (match btn.Bogue__B_button.box_over with
          | Some b -> Bogue__B_box.set_style b (mk hover border)
          | None -> ());
         Bogue__B_label.set_fg_color btn.Bogue__B_button.label_on
           (Bogue__B_draw.opaque fg);
         Bogue__B_label.set_fg_color btn.Bogue__B_button.label_off
           (Bogue__B_draw.opaque fg);
         Widget.update w
       with _ -> ())

let show_selection_menu (x : int) (y : int) (range : int * int * int) =
  match !root_layout_ref with
  | None -> ()
  | Some root ->
      let ch, s, e = range in
      let existing_highlight = find_highlight_for_range ch s e in
      let existing_note =
        find_note_for_range
          ?highlight_id:(Option.map (fun (h : Db.highlight) -> h.Db.h_id)
                            existing_highlight)
          ch s e
      in
      let selected_text =
        try h_selected_text ch s e with _ -> ""
      in
      menu_range_ref := Some range;
      menu_highlight_ref := existing_highlight;
      menu_note_ref := existing_note;
      (* 每次右键按当前插件贡献/选区状态重建菜单，避免缓存过期 *)
      reset_selection_menu ();
      let sel : Gui_plugin_intf.selection_menu_context = {
        smc_range = range;
        smc_text = selected_text;
        smc_highlight = existing_highlight;
        smc_note = existing_note;
      } in
      let popup, screen = build_selection_menu root sel in
      selection_menu_ref := Some (popup, screen);
      let palette_rgb = custom_highlight_rgb () in
      set_palette_button_color palette_rgb;
      Bogue.Layout.show ~duration:0 popup;
      Bogue.Layout.show ~duration:0 screen;
      selection_menu_opened_at := Unix.gettimeofday ();
      let rw = Bogue.Layout.width root in
      let rh = Bogue.Layout.height root in
      let pw = Bogue.Layout.width popup in
      let ph = Bogue.Layout.height popup in
      let px = max 4 (min x (max 4 (rw - pw - 4))) in
      let py = max 4 (min y (max 4 (rh - ph - 4))) in
      Bogue.Layout.setx popup px;
      Bogue.Layout.sety popup py;
      stop_selection_menu_poll ();
      selection_menu_bounds := Some (px, py, pw, ph);
      let gen = !selection_menu_gen in
      selection_menu_poll :=
        Some (Bogue.Timeout.add 15 (fun () -> poll_selection_menu gen))

(** 状态栏最多显示两行且高度固定：避免窗口宽度因侧栏显示/隐藏变化时
    状态栏换行数变化，进而带动正文区高度变化触发全书重排。
    超出两行的内容在第二行末尾以省略号截断。 *)
