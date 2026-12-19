(** 让 Bogue 内置控件（菜单、标签、输入框、按钮）跟随应用的明暗主题。

    Bogue 在模块初始化时把 Theme 的颜色读成不可变的 rgb 元组，公开接口
    没有提供运行时切换方法。这里在启动时记录浅色原值，切换主题时原地
    改写这些元组；调用方随后重建菜单栏/工具栏/目录/笔记面板即可生效。 *)

let set_rgb (target : int * int * int) ((r, g, b) : int * int * int) =
  let o = Obj.repr target in
  Obj.set_field o 0 (Obj.repr r);
  Obj.set_field o 1 (Obj.repr g);
  Obj.set_field o 2 (Obj.repr b)

let copy (r, g, b) = (r, g, b)

let orig_menu_bg = copy Bogue__B_draw.menu_bg_color
let orig_menu_hl = copy Bogue__B_draw.menu_hl_color
let orig_label = copy Bogue__B_draw.label_color
let orig_faint = copy Bogue__B_draw.faint_color
let orig_sel_bg = copy Bogue__B_draw.sel_bg_color
let orig_sel_fg = copy Bogue__B_draw.sel_fg_color
let orig_cursor = copy Bogue__B_draw.cursor_color
let orig_text = copy !(Bogue__B_draw.text_color)
let orig_button_on = copy Bogue__B_button.color_on
let orig_button_off = copy Bogue__B_button.color_off

let restore_light () =
  set_rgb Bogue__B_draw.menu_bg_color orig_menu_bg;
  set_rgb Bogue__B_draw.menu_hl_color orig_menu_hl;
  set_rgb Bogue__B_draw.label_color orig_label;
  set_rgb Bogue__B_draw.faint_color orig_faint;
  set_rgb Bogue__B_draw.sel_bg_color orig_sel_bg;
  set_rgb Bogue__B_draw.sel_fg_color orig_sel_fg;
  set_rgb Bogue__B_draw.cursor_color orig_cursor;
  set_rgb Bogue__B_button.color_on orig_button_on;
  set_rgb Bogue__B_button.color_off orig_button_off;
  Bogue.Draw.set_text_color orig_text

let apply (mode : [ `Light | `Dark | `Paper ]) =
  match mode with
  | `Light -> restore_light ()
  | `Dark ->
      set_rgb Bogue__B_draw.menu_bg_color (20, 20, 20);
      set_rgb Bogue__B_draw.menu_hl_color (56, 56, 56);
      set_rgb Bogue__B_draw.label_color (232, 232, 232);
      set_rgb Bogue__B_draw.faint_color (120, 120, 120);
      set_rgb Bogue__B_draw.sel_bg_color (58, 96, 140);
      set_rgb Bogue__B_draw.sel_fg_color (255, 255, 255);
      set_rgb Bogue__B_draw.cursor_color (232, 232, 232);
      set_rgb Bogue__B_button.color_on (52, 52, 52);
      set_rgb Bogue__B_button.color_off (38, 38, 38);
      Bogue.Draw.set_text_color (232, 232, 232)
  | `Paper ->
      (* 纸色主题：泛黄纸张背景 + 深棕墨迹文字 *)
      set_rgb Bogue__B_draw.menu_bg_color (236, 225, 201);
      set_rgb Bogue__B_draw.menu_hl_color (221, 207, 176);
      set_rgb Bogue__B_draw.label_color (48, 42, 34);
      set_rgb Bogue__B_draw.faint_color (132, 116, 92);
      set_rgb Bogue__B_draw.sel_bg_color (190, 155, 108);
      set_rgb Bogue__B_draw.sel_fg_color (255, 250, 240);
      set_rgb Bogue__B_draw.cursor_color (48, 42, 34);
      set_rgb Bogue__B_button.color_on (210, 190, 155);
      set_rgb Bogue__B_button.color_off (228, 216, 192);
      Bogue.Draw.set_text_color (48, 42, 34)


(** 窗口清屏色（布局留白处/边距处的背景）。Bogue 的 canvas.fill 是
    不可变记录字段，这里直接改写其中的颜色元组，并立刻重绘背景。 *)
let orig_window_fill : (int * int * int) option ref = ref None

let set_window_bg (layout : Bogue.Layout.t) ~(theme : [ `Light | `Dark | `Paper ]) : unit =
  try
    let room : Bogue__B_layout.room = Obj.magic layout in
    let canvas = Bogue__B_layout.get_canvas room in
    match canvas.Bogue__B_draw.fill with
    | Bogue__B_draw.Solid c ->
        let o = Obj.repr c in
        (match !orig_window_fill with
         | None ->
             let r = (Obj.magic (Obj.field o 0) : int) in
             let g = (Obj.magic (Obj.field o 1) : int) in
             let b = (Obj.magic (Obj.field o 2) : int) in
             orig_window_fill := Some (r, g, b)
         | Some _ -> ());
        let (r, g, b) =
          match theme with
          | `Dark -> (20, 20, 20)
          | `Paper -> (238, 229, 207)
          | `Light ->
              (match !orig_window_fill with
               | Some rgb -> rgb
               | None -> (243, 243, 243))
        in
        Obj.set_field o 0 (Obj.repr r);
        Obj.set_field o 1 (Obj.repr g);
        Obj.set_field o 2 (Obj.repr b);
        Obj.set_field o 3 (Obj.repr 255);
        Bogue__B_draw.update_background canvas
    | _ -> ()
  with _ -> ()
