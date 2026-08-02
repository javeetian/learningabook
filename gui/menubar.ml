(** 菜单栏 & 工具栏模块 *)

open Locale

(* ── 工具栏参数引用 ── *)

let margin_top_ref    : int ref = ref 10
let margin_bottom_ref : int ref = ref 10
let margin_left_ref   : int ref = ref 10
let margin_right_ref  : int ref = ref 10
let char_spacing_ref  : int ref = ref 0
let font_size_ref     : int ref = ref 18

(* ── 工具栏 ── *)

(** 构建右侧工具栏，使用 Bogue 内置 Slider *)
let build_top_toolbar () : Bogue.Layout.t =
  let open Bogue in
  let make_control label_text value_ref _min_v max_v =
    let lbl = Widget.label ~size:11 label_text in
    let val_lbl = Widget.label ~size:11 (string_of_int !value_ref) in
    let slider = Widget.slider_with_action ~step:1 ~kind:Slider.Horizontal
        ~value:!value_ref ~length:80 ~thickness:18 ~tick_size:10
        ~action:(fun v ->
          value_ref := v;
          Widget.set_text val_lbl (string_of_int v))
        max_v in
    Layout.flat ~sep:4 ~align:Draw.Center
      [Layout.resident ~w:18 ~h:24 lbl;
       Layout.resident slider;
       Layout.resident ~w:28 ~h:24 val_lbl]
  in
  let items = [
    make_control "上" margin_top_ref    0 100;
    make_control "下" margin_bottom_ref 0 100;
    make_control "左" margin_left_ref   0 100;
    make_control "右" margin_right_ref  0 100;
    make_control "间距" char_spacing_ref  0 20;
    make_control "字号" font_size_ref     8 72;
  ] in
  Layout.flat ~sep:6 items

(* ── 菜单栏回调记录 ── *)

type menu_callbacks = {
  on_open_book : string -> unit;
  on_close : unit -> unit;
  on_switch_lang : Locale.lang -> unit;
  on_toggle_theme : unit -> unit;
  on_show_font_chooser : unit -> unit;
  load_setting : string -> string option;
  get_last_dir : unit -> string;
  get_home : unit -> string;
}

(* ── 菜单栏 ── *)

(** 构建菜单栏 *)
let build_menubar (callbacks : menu_callbacks) : Bogue.Layout.t =
  let open Bogue in
  let file_menu : Menu.entry list = [
    { Menu.label = Menu.Text (Locale.tr "menu.open");
      Menu.content = Menu.Action (fun () ->
        let default_dir = callbacks.get_last_dir () in
        File.select_file default_dir (fun path ->
          callbacks.on_open_book path)) };
    { Menu.label = Menu.Text (Locale.tr "menu.close");
      Menu.content = Menu.Action (fun () -> callbacks.on_close ()) };
  ] in
  let entries : Menu.entry list = [
    { Menu.label = Menu.Text (Locale.tr "menu.file"); Menu.content = Menu.Flat file_menu };
    { Menu.label = Menu.Text (Locale.tr "menu.mode");
      Menu.content = Menu.Flat [
        { Menu.label = Menu.Text (Locale.tr "mode.reading");
          Menu.content = Menu.Action (fun () -> ()) };
        { Menu.label = Menu.Text (Locale.tr "mode.notetaking");
          Menu.content = Menu.Action (fun () -> ()) };
        { Menu.label = Menu.Text (Locale.tr "mode.classroom");
          Menu.content = Menu.Action (fun () -> ()) };
      ] };
    { Menu.label = Menu.Text (Locale.tr "menu.language");
      Menu.content = Menu.Flat [
        { Menu.label = Menu.Text "English";
          Menu.content = Menu.Action (fun () -> callbacks.on_switch_lang En) };
        { Menu.label = Menu.Text "中文";
          Menu.content = Menu.Action (fun () -> callbacks.on_switch_lang Zh) };
      ] };
    { Menu.label = Menu.Text (Locale.tr "menu.theme");
      Menu.content = Menu.Flat [
        { Menu.label = Menu.Text (Locale.tr "toolbar.light");
          Menu.content = Menu.Action (fun () -> callbacks.on_toggle_theme ()) };
        { Menu.label = Menu.Text (Locale.tr "toolbar.dark");
          Menu.content = Menu.Action (fun () -> callbacks.on_toggle_theme ()) };
      ] };
    { Menu.label = Menu.Text (Locale.tr "menu.settings");
      Menu.content = Menu.Flat [
        { Menu.label = Menu.Text (Locale.tr "menu.font");
          Menu.content = Menu.Action (fun () -> callbacks.on_show_font_chooser ()) };
      ] };
    { Menu.label = Menu.Text (Locale.tr "menu.help");
      Menu.content = Menu.Flat [
        { Menu.label = Menu.Text (Locale.tr "menu.about");
          Menu.content = Menu.Action (fun () -> ()) };
      ] };
  ] in
  Menu.bar entries
