(** 通用模态弹窗与对话框：遮罩/外部点击关闭、对话框配色与按钮、换行标签、帮助/关于/课堂/信息弹窗。 *)

open Runtime_state
open Ui_theme
open Ui_colors
open Ui_fallback_text

(* 打开的模态弹窗需要先关闭右键菜单等浮动层；由主窗口在定义后绑定 *)
let close_popups_before_modal_ref : (unit -> unit) ref = ref (fun () -> ())

(* ── 弹窗（帮助 / 关于 / 字体选择）通用管理 ── *)

(* 与 packaging/store-identity.env 中的 STORE_VERSION 保持一致 *)
let app_version = "1.2.0.0"

let modal_popup_ref : Bogue.Layout.t option ref = ref None
let modal_screen_ref : Bogue.Layout.t option ref = ref None
let modal_bounds_ref : (int * int * int * int) option ref = ref None
let modal_poll_ref : Bogue.Timeout.t option ref = ref None
let modal_armed_ref = ref false
let modal_on_close_ref : (unit -> unit) ref = ref (fun () -> ())

let stop_modal_poll () =
  (match !modal_poll_ref with
   | Some t -> Bogue.Timeout.cancel t
   | None -> ());
  modal_poll_ref := None;
  modal_bounds_ref := None;
  modal_armed_ref := false

(** 关闭当前模态弹窗（字体/帮助/关于），并执行打开时注册的清理回调 *)
let close_modal () =
  stop_modal_poll ();
  (match !modal_popup_ref with
   | Some popup ->
       Bogue.Layout.hide ~duration:0 popup;
       modal_popup_ref := None
   | None -> ());
  (match !modal_screen_ref with
   | Some screen ->
       Bogue.Layout.hide ~duration:0 screen;
       modal_screen_ref := None
   | None -> ());
  Input_field.clear_active ();
  let on_close = !modal_on_close_ref in
  modal_on_close_ref := (fun () -> ());
  on_close ()

let rec poll_modal () =
  match !modal_bounds_ref with
  | None -> ()
  | Some (bx, by, bw, bh) ->
      let mask, _ = Tsdl.Sdl.get_mouse_state () in
      let pressed = Int32.logand mask 7l <> 0l in
      if not !modal_armed_ref then begin
        if not pressed then modal_armed_ref := true
      end else if pressed then begin
        let x, y = Bogue.Mouse.pos () in
        if x < bx || x > bx + bw || y < by || y > by + bh then
          close_modal ()
      end;
      if !modal_bounds_ref <> None then
        modal_poll_ref := Some (Bogue.Timeout.add 15 poll_modal)

(** 把弹窗挂到主窗口顶层并居中显示；点击弹窗外部或按 Esc 关闭 *)
let show_modal ?(on_close : unit -> unit = fun () -> ()) (popup : Bogue.Layout.t) : unit =
  match !root_layout_ref with
  | None -> ()
  | Some root ->
      !close_popups_before_modal_ref ();
      close_modal ();
      let dark = theme_uses_dark_colors () in
      let screen_bg =
        Bogue.Draw.set_alpha (if dark then 150 else 95) Bogue.Draw.black
      in
      let screen = Bogue.Popup.attach ~bg:screen_bg ~show:false root popup in
      Bogue.Layout.disable_resize popup;
      Bogue.Layout.show ~duration:0 screen;
      Bogue.Layout.show ~duration:0 popup;
      let rw = Bogue.Layout.width root in
      let rh = Bogue.Layout.height root in
      let pw = Bogue.Layout.width popup in
      let ph = Bogue.Layout.height popup in
      let px = max 8 ((rw - pw) / 2) in
      let py = max 8 ((rh - ph) / 2) in
      Bogue.Layout.setx popup px;
      Bogue.Layout.sety popup py;
      modal_popup_ref := Some popup;
      modal_screen_ref := Some screen;
      modal_on_close_ref := on_close;
      modal_bounds_ref := Some (px, py, pw, ph);
      modal_armed_ref := false;
      modal_poll_ref := Some (Bogue.Timeout.add 15 poll_modal)

type dialog_colors = {
  dc_dark : bool;
  dc_card : int * int * int;
  dc_text : int * int * int;
  dc_muted : int * int * int;
  dc_accent : int * int * int;
  dc_line : int * int * int;
  dc_hover : int * int * int;
  dc_press : int * int * int;
  dc_selected : int * int * int;
  dc_selected_hover : int * int * int;
  dc_btn : int * int * int;
  dc_btn_hover : int * int * int;
  dc_btn_press : int * int * int;
  dc_input_bg : int * int * int;
  dc_input_border : int * int * int;
}

let dialog_colors () : dialog_colors =
  let theme_mode = current_theme_mode () in
  let theme = Styles.get_theme theme_mode in
  let text_rgb = theme.Styles.text_color in
  let accent_rgb = theme.Styles.accent_color in
  match theme_mode with
  | `Dark ->
      { dc_dark = true;
        dc_card = (32, 32, 32); dc_text = text_rgb; dc_muted = (165, 165, 165);
        dc_accent = accent_rgb; dc_line = (68, 68, 68);
        dc_hover = (46, 46, 46); dc_press = (62, 62, 62);
        dc_selected = (38, 68, 98); dc_selected_hover = (48, 82, 116);
        dc_btn = (48, 48, 48); dc_btn_hover = (62, 62, 62);
        dc_btn_press = (76, 76, 76);
        dc_input_bg = (38, 38, 38); dc_input_border = (105, 105, 105) }
  | `Paper ->
      { dc_dark = false;
        dc_card = (250, 244, 230); dc_text = text_rgb; dc_muted = (125, 108, 86);
        dc_accent = accent_rgb; dc_line = (205, 190, 162);
        dc_hover = (242, 233, 214); dc_press = (231, 220, 197);
        dc_selected = (230, 213, 178); dc_selected_hover = (221, 201, 163);
        dc_btn = (238, 227, 205); dc_btn_hover = (229, 216, 190);
        dc_btn_press = (217, 202, 173);
        dc_input_bg = (255, 250, 240); dc_input_border = (175, 155, 125) }
  | `Custom | `Ocean | `Forest ->
      let (sr, sg, sb) = theme.Styles.sidebar_bg in
      let sidebar = (sr, sg, sb) in
      let page = theme.Styles.bg_color in
      let dark_ui = rgb_is_dark (sr, sg, sb) in
      let card = rgb_mix page sidebar 0.72 in
      let line = rgb_mix text_rgb sidebar 0.22 in
      let btn = rgb_shift sidebar (if dark_ui then 14 else -10) in
      let btn_hover = rgb_shift btn (if dark_ui then 12 else -10) in
      let btn_press = rgb_shift btn (if dark_ui then 24 else -22) in
      let hover = rgb_mix accent_rgb page 0.2 in
      let press = rgb_mix accent_rgb page 0.35 in
      let selected = rgb_mix accent_rgb page 0.3 in
      let selected_hover = rgb_mix accent_rgb page 0.42 in
      { dc_dark = dark_ui;
        dc_card = card; dc_text = text_rgb;
        dc_muted = rgb_mix text_rgb sidebar 0.5;
        dc_accent = accent_rgb; dc_line = line;
        dc_hover = hover; dc_press = press;
        dc_selected = selected; dc_selected_hover = selected_hover;
        dc_btn = btn; dc_btn_hover = btn_hover; dc_btn_press = btn_press;
        dc_input_bg = page; dc_input_border = line }
  | `Light ->
      { dc_dark = false;
        dc_card = (252, 252, 252); dc_text = text_rgb; dc_muted = (115, 115, 115);
        dc_accent = accent_rgb; dc_line = (214, 214, 214);
        dc_hover = (238, 238, 238); dc_press = (222, 222, 222);
        dc_selected = (219, 234, 254); dc_selected_hover = (205, 225, 250);
        dc_btn = (238, 238, 238); dc_btn_hover = (225, 225, 225);
        dc_btn_press = (210, 210, 210);
        dc_input_bg = (255, 255, 255); dc_input_border = (165, 165, 165) }

let dialog_card_background (c : dialog_colors) =
  let style =
    Bogue.Style.create
      ~background:(Bogue.Style.Solid (Bogue.Draw.opaque c.dc_card))
      ~border:(Bogue.Style.mk_border
                 (Bogue.Style.mk_line
                    ~color:(Bogue.Draw.opaque c.dc_line) ~width:1 ()))
      ()
  in
  Bogue.Layout.style_bg style

let dialog_separator ~(w : int) ~(color : int * int * int) : Bogue.Layout.t =
  let open Bogue in
  Layout.resident ~w ~h:1
    (Widget.box ~w ~h:1 ~style:(Style.of_bg (Style.opaque_bg color)) ())

(** 按按钮文字实际宽度计算按钮宽度（下限为 [min_w]），避免本地化长文案被截断 *)
let dialog_button_width ?(min_w = 0) (text : string) : int =
  let open Bogue in
  let lbl = Label.create ~size:14 text in
  let tw, _ = Label.size lbl in
  max min_w (tw + 24)

let make_dialog_button ~(w : int) ~(h : int) ~(text : string) ~(primary : bool)
    ~(action : unit -> unit) : Bogue.Layout.t =
  let open Bogue in
  let c = dialog_colors () in
  let (bg, hover, press, fg) =
    if primary then
      let (r, g, b) = c.dc_accent in
      let clamp v = max 0 (min 255 v) in
      ((r, g, b), (clamp (r - 18), clamp (g - 18), clamp (b - 18)),
       (clamp (r - 32), clamp (g - 32), clamp (b - 32)), (255, 255, 255))
    else
      (c.dc_btn, c.dc_btn_hover, c.dc_btn_press, c.dc_text)
  in
  let label =
    Label.create ~size:14 ~align:Draw.Center ~fg:(Draw.opaque fg) text
  in
  let tw, _ = Label.size label in
  let w = max w (tw + 24) in
  let btn =
    Widget.button ~kind:Button.Trigger
      ~label
      ~bg_off:(Style.opaque_bg bg)
      ~bg_on:(Style.opaque_bg press)
      ~bg_over:(Some (Style.opaque_bg hover))
      ~border_color:(Draw.opaque c.dc_line)
      ~action:(fun _ -> action ())
      text
  in
  Layout.resident ~w ~h btn

(** 把一段文字按像素宽度预折行，每行一个 Label（Bogue Label 只支持单行） *)
let wrapped_label_rooms ~(w : int) ~(size : int) ~(line_h : int)
    ~(fg : int * int * int) (text : string) : Bogue.Layout.t list =
  let open Bogue in
  let max_units = max 16 (w / 8) in
  let wrapped = wrap_cjk ~max_units text in
  let lines =
    String.split_on_char '\n' wrapped |> List.filter (fun l -> l <> "")
  in
  List.map (fun line ->
    Layout.resident ~w ~h:line_h
      (Widget.label ~size ~align:Draw.Min ~fg:(Draw.opaque fg) line)
  ) lines


(** 去掉帮助文本开头的项目符号 *)
let help_strip_bullet (s : string) : string =
  let s = String.trim s in
  let n = String.length s in
  if n >= 4 && String.sub s 0 4 = "\xe2\x80\xa2 " then
    String.trim (String.sub s 4 (n - 4))
  else s

(** 修正拆分后不配对的小括号/全角括号 *)
let help_balance_clause (s : string) : string =
  let opens = ref 0 and closes = ref 0 and full_opens = ref 0 in
  let n = String.length s in
  let i = ref 0 in
  while !i < n do
    let c = s.[!i] in
    if c = '(' then (incr opens; incr i)
    else if c = ')' then (incr closes; incr i)
    else if c = '\xef' && !i + 2 < n
            && s.[!i + 1] = '\xbc' && s.[!i + 2] = '\x88' then
      (incr opens; incr full_opens; i := !i + 3)
    else if c = '\xef' && !i + 2 < n
            && s.[!i + 1] = '\xbc' && s.[!i + 2] = '\x89' then
      (incr closes; i := !i + 3)
    else incr i
  done;
  let s = ref s in
  if !opens > !closes then begin
    let close_ch = if !full_opens > 0 then "\xef\xbc\x89" else ")" in
    for _ = 1 to !opens - !closes do
      s := !s ^ close_ch
    done
  end else if !closes > !opens then begin
    let remove_one () =
      let m = String.length !s in
      if m >= 3 && !s.[m - 3] = '\xef' && !s.[m - 2] = '\xbc' && !s.[m - 1] = '\x89' then
        s := String.trim (String.sub !s 0 (m - 3))
      else if m >= 1 && !s.[m - 1] = ')' then
        s := String.trim (String.sub !s 0 (m - 1))
    in
    for _ = 1 to !closes - !opens do
      let before = String.length !s in
      remove_one ();
      if String.length !s = before then ()
    done
  end;
  !s

(** 把帮助段落按分号/句号拆分为便于阅读的子项；过长分句再按逗号拆分 *)
let help_split_clauses (text : string) : string list =
  let text = help_strip_bullet text in
  let n = String.length text in
  let out = ref [] in
  let buf = Buffer.create n in
  let push () =
    let p = String.trim (Buffer.contents buf) in
    Buffer.clear buf;
    if p <> "" then out := p :: !out
  in
  let i = ref 0 in
  while !i < n do
    let c = text.[!i] in
    if c = ';' || c = '\n' then begin
      push ();
      incr i
    end else if c = '\xef' && !i + 2 < n
                && text.[!i + 1] = '\xbc' && text.[!i + 2] = '\x9b' then begin
      (* 全角分号 ； *)
      push ();
      i := !i + 3
    end else if c = '\xe3' && !i + 2 < n
                && text.[!i + 1] = '\x80' && text.[!i + 2] = '\x82' then begin
      (* 句号 。 *)
      push ();
      i := !i + 3
    end else begin
      Buffer.add_char buf c;
      incr i
    end
  done;
  push ();
  let raw = List.rev !out in
  let split_long s =
    if String.length s <= 140 then [ s ]
    else begin
      let buf = Buffer.create (String.length s) in
      let parts = ref [] in
      let push_part () =
        let p = String.trim (Buffer.contents buf) in
        Buffer.clear buf;
        if p <> "" then parts := p :: !parts
      in
      let m = String.length s in
      let i = ref 0 in
      while !i < m do
        let c = s.[!i] in
        if c = ',' then begin
          push_part ();
          incr i
        end else if c = '\xef' && !i + 2 < m
                    && s.[!i + 1] = '\xbc' && s.[!i + 2] = '\x8c' then begin
          (* 全角逗号 ， *)
          push_part ();
          i := !i + 3
        end else begin
          Buffer.add_char buf c;
          incr i
        end
      done;
      push_part ();
      List.rev !parts
    end
  in
  List.concat_map split_long raw
  |> List.map help_balance_clause
  |> List.filter (fun s -> String.trim s <> "")

(** 渲染一条带项目符号的帮助内容，子项带独立圆点与换行缩进 *)
let help_bullet_rooms ~(w : int) ~(size : int) ~(line_h : int)
    ~(fg : int * int * int) ~(bullet_fg : int * int * int)
    (text : string) : Bogue.Layout.t list =
  let open Bogue in
  let clauses = help_split_clauses text in
  let rows =
    List.map (fun clause ->
      let bullet =
        Layout.resident ~w:12 ~h:line_h
          (Widget.label ~size ~align:Draw.Min
             ~fg:(Draw.opaque bullet_fg) "•")
      in
      let body_lines =
        wrapped_label_rooms ~w:(w - 16) ~size ~line_h ~fg clause
      in
      let body =
        Layout.tower ~name:"help_clause_body" ~sep:0 ~margins:0 body_lines
      in
      let row =
        Layout.flat ~name:"help_clause_row" ~sep:2 ~margins:0
          ~align:Draw.Min [ bullet; body ]
      in
      Layout.disable_resize row;
      row) clauses
  in
  let rec intersperse = function
    | [] -> []
    | [ x ] -> [ x ]
    | x :: rest -> x :: Layout.empty ~w ~h:2 () :: intersperse rest
  in
  intersperse rows

let show_help_dialog () =
  let open Bogue in
  let c = dialog_colors () in
  let content_w = 500 in
  let label_w = content_w - 24 in
  let entries : [ `H of string | `L of string ] list = [
    `H "help.section_read";
    `L "help.line_open";
    `L "help.line_page";
    `L "help.line_sidebar";
    `L "help.line_window";
    `H "help.section_note";
    `L "help.line_select";
    `L "help.line_highlight";
    `L "help.line_note";
    `L "help.line_card";
    `H "help.section_settings";
    `L "help.line_toolbar";
    `L "help.line_font";
    `L "help.line_theme";
    `L "help.line_shortcut";
  ] in
  let items =
    List.concat_map (function
      | `H key ->
          [ Layout.empty ~w:label_w ~h:4 ();
            Layout.resident ~w:label_w ~h:26
              (Widget.label ~size:15 ~align:Draw.Min
                 ~fg:(Draw.opaque c.dc_accent) (Locale.tr key)) ]
      | `L key ->
          help_bullet_rooms ~w:label_w ~size:12 ~line_h:20
            ~fg:c.dc_text ~bullet_fg:c.dc_accent (Locale.tr key)
    ) entries
  in
  let content = Layout.tower ~name:"help_content" ~sep:2 ~margins:4 items in
  let list_h = 392 in
  let clip = Layout.make_clip ~w:content_w ~h:list_h ~scrollbar:true content in
  let title =
    Layout.resident ~w:content_w ~h:28
      (Widget.label ~size:18 ~align:Draw.Min
         ~fg:(Draw.opaque c.dc_text) (Locale.tr "help.title"))
  in
  let close_btn =
    make_dialog_button ~w:96 ~h:30 ~text:(Locale.tr "help.close")
      ~primary:true ~action:(fun () -> close_modal ())
  in
  let footer =
    Layout.flat ~name:"help_footer" ~sep:0 ~margins:0 [
      Layout.empty ~w:(content_w - 96) ~h:30 ();
      close_btn;
    ]
  in
  let popup =
    Layout.tower ~name:"help_popup" ~sep:10 ~hmargin:20 ~vmargin:16
      ~align:Draw.Min ~background:(dialog_card_background c) [
      title;
      dialog_separator ~w:content_w ~color:c.dc_line;
      clip;
      footer;
    ]
  in
  show_modal popup

let show_about_dialog () =
  let open Bogue in
  let c = dialog_colors () in
  let content_w = 480 in
  let label_w = content_w - 24 in
  let title =
    Layout.resident ~w:label_w ~h:34
      (Widget.label ~size:22 ~align:Draw.Min
         ~fg:(Draw.opaque c.dc_accent) "Learning A Book")
  in
  let version =
    Layout.resident ~w:label_w ~h:20
      (Widget.label ~size:13 ~align:Draw.Min
         ~fg:(Draw.opaque c.dc_muted)
         (Locale.tr "about.version_label" ^ "  " ^ app_version))
  in
  let tagline =
    wrapped_label_rooms ~w:label_w ~size:14 ~line_h:22
      ~fg:c.dc_text (Locale.tr "about.tagline")
  in
  let desc =
    wrapped_label_rooms ~w:label_w ~size:13 ~line_h:21
      ~fg:c.dc_text (Locale.tr "about.desc")
  in
  let tech =
    wrapped_label_rooms ~w:label_w ~size:12 ~line_h:19
      ~fg:c.dc_muted (Locale.tr "about.tech")
  in
  let font_note =
    wrapped_label_rooms ~w:label_w ~size:12 ~line_h:19
      ~fg:c.dc_muted (Locale.tr "about.font")
  in
  let close_btn =
    make_dialog_button ~w:96 ~h:30 ~text:(Locale.tr "about.close")
      ~primary:true ~action:(fun () -> close_modal ())
  in
  let footer =
    Layout.flat ~name:"about_footer" ~sep:0 ~margins:0 [
      Layout.empty ~w:(label_w - 96) ~h:30 ();
      close_btn;
    ]
  in
  let body =
    Layout.tower ~name:"about_body" ~sep:4 ~margins:0
      (tagline @ [ Layout.empty ~w:label_w ~h:4 () ] @ desc
       @ [ Layout.empty ~w:label_w ~h:4 () ] @ tech @ font_note)
  in
  let popup =
    Layout.tower ~name:"about_popup" ~sep:10 ~hmargin:24 ~vmargin:20
      ~align:Draw.Min ~background:(dialog_card_background c) [
      title;
      version;
      dialog_separator ~w:label_w ~color:c.dc_line;
      body;
      footer;
    ]
  in
  show_modal popup

(** 课堂模式尚未实现，点击模式菜单中的「课堂」时弹出提示 *)
let show_classroom_pending_dialog () =
  let open Bogue in
  let c = dialog_colors () in
  let w = 320 in
  let title =
    Layout.resident ~w ~h:28
      (Widget.label ~size:18 ~align:Draw.Center
         ~fg:(Draw.opaque c.dc_text) (Locale.tr "classroom.title"))
  in
  let msg =
    Layout.resident ~w ~h:28
      (Widget.label ~size:15 ~align:Draw.Center
         ~fg:(Draw.opaque c.dc_muted) (Locale.tr "classroom.pending"))
  in
  let close_btn =
    make_dialog_button ~w:96 ~h:30 ~text:(Locale.tr "classroom.close")
      ~primary:true ~action:(fun () -> close_modal ())
  in
  let side = (w - 96) / 2 in
  let footer =
    Layout.flat ~name:"classroom_footer" ~sep:0 ~margins:0 [
      Layout.empty ~w:side ~h:30 ();
      close_btn;
      Layout.empty ~w:(w - 96 - side) ~h:30 ();
    ]
  in
  let popup =
    Layout.tower ~name:"classroom_pending_popup" ~sep:10 ~hmargin:20 ~vmargin:18
      ~align:Draw.Center ~background:(dialog_card_background c) [
      title;
      dialog_separator ~w ~color:c.dc_line;
      msg;
      footer;
    ]
  in
  show_modal popup

(** 自定义主题弹窗：编辑页面背景、文字、侧栏/界面背景与强调色（#RRGGBB） *)
type custom_color_target = Custom_bg | Custom_text | Custom_sidebar | Custom_accent

let show_info_dialog (message : string) =
  let open Bogue in
  let c = dialog_colors () in
  let w = 380 in
  let lines =
    wrapped_label_rooms ~w:(w - 20) ~size:13 ~line_h:20
      ~fg:c.dc_text message
  in
  let msg =
    Layout.tower ~name:"info_msg" ~sep:2 ~margins:0
      ~align:Draw.Min
      (if lines = [] then
         [Layout.resident ~w:(w - 20) ~h:20
            (Widget.label ~size:13 ~fg:(Draw.opaque c.dc_text) " ")]
       else lines)
  in
  let close_btn =
    make_dialog_button ~w:96 ~h:30 ~text:(Locale.tr "font.close")
      ~primary:true ~action:(fun () -> close_modal ())
  in
  let footer =
    Layout.flat ~name:"info_footer" ~sep:0 ~margins:0 [
      Layout.empty ~w:(w - 96) ~h:30 ();
      close_btn;
    ]
  in
  let popup =
    Layout.tower ~name:"info_popup" ~sep:10 ~hmargin:20 ~vmargin:16
      ~align:Draw.Center ~background:(dialog_card_background c) [msg; footer]
  in
  show_modal popup
