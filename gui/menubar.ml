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

(** 构建右侧工具栏，数值参数用输入框（只接受数字） *)
let build_top_toolbar ?(dark = false) () : Bogue.Layout.t =
  let open Bogue in
  let sep_rgb = if dark then (92, 92, 92) else (150, 150, 150) in
  (* Windows 风格的组间竖线（用 Label 绘制，窗口缩放后仍会重绘） *)
  let vsep () =
    Layout.resident ~name:"toolbar_sep" ~w:6 ~h:20
      (Widget.label ~size:14 ~fg:(Draw.opaque sep_rgb) "|")
  in
  (* 粗略估算标签宽度，英文标签（Bottom / Font size）比中文宽，避免被裁剪 *)
  let label_width text =
    let w = ref 0 in
    String.iter (fun c ->
      w := !w + (if Char.code c < 128 then 7 else 12)) text;
    max 24 (!w + 6)
  in
  let make_control label_text value_ref min_v max_v =
    let lbl = Widget.label ~size:11 label_text in
    let input = Widget.text_input ~size:12
        ~filter:Text_input.uint_filter ~max_size:4
        ~text:(string_of_int !value_ref)
        ~prompt:(string_of_int !value_ref) () in
    (* 输入时实时写回引用；空值或超出范围的输入忽略 *)
    Widget.add_connection input
      (Widget.connect input input
         (fun _ _ _ ->
           match int_of_string_opt (String.trim (Widget.get_text input)) with
           | Some v when v >= min_v && v <= max_v -> value_ref := v
           | _ -> ())
         [Trigger.text_input; Trigger.key_down]);
    let group = Layout.flat ~sep:4 ~hmargin:2 ~vmargin:0 ~align:Draw.Center
        [Layout.resident ~w:(label_width label_text) ~h:22 lbl;
         Layout.resident ~w:44 ~h:22 input] in
    (* 控件组保持自然宽度，不随工具栏/窗口拉伸 *)
    Layout.disable_resize group;
    group
  in
  let controls = [
    make_control (Locale.tr "toolbar.margin_top") margin_top_ref    0 100;
    make_control (Locale.tr "toolbar.margin_bottom") margin_bottom_ref 0 100;
    make_control (Locale.tr "toolbar.margin_left") margin_left_ref   0 100;
    make_control (Locale.tr "toolbar.margin_right") margin_right_ref  0 100;
    make_control (Locale.tr "toolbar.char_spacing") char_spacing_ref  0 20;
    make_control (Locale.tr "toolbar.font_size") font_size_ref     8 72;
  ] in
  (* 控件组之间插入 1px 竖线 *)
  let rec with_seps = function
    | [] -> []
    | [c] -> [c]
    | c :: rest -> c :: vsep () :: with_seps rest
  in
  let bar = Layout.flat ~sep:8 ~hmargin:6 ~vmargin:2 ~align:Draw.Center
      (with_seps controls) in
  Layout.disable_resize bar;
  bar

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
    { Menu.label = Menu.Text (Locale.tr "menu.file"); Menu.content = Menu.Tower file_menu };
    { Menu.label = Menu.Text (Locale.tr "menu.mode");
      Menu.content = Menu.Tower [
        { Menu.label = Menu.Text (Locale.tr "mode.reading");
          Menu.content = Menu.Action (fun () -> ()) };
        { Menu.label = Menu.Text (Locale.tr "mode.notetaking");
          Menu.content = Menu.Action (fun () -> ()) };
        { Menu.label = Menu.Text (Locale.tr "mode.classroom");
          Menu.content = Menu.Action (fun () -> ()) };
      ] };
    { Menu.label = Menu.Text (Locale.tr "menu.language");
      Menu.content = Menu.Tower [
        { Menu.label = Menu.Text "English";
          Menu.content = Menu.Action (fun () -> callbacks.on_switch_lang En) };
        { Menu.label = Menu.Text "中文";
          Menu.content = Menu.Action (fun () -> callbacks.on_switch_lang Zh) };
      ] };
    { Menu.label = Menu.Text (Locale.tr "menu.theme");
      Menu.content = Menu.Tower [
        { Menu.label = Menu.Text (Locale.tr "toolbar.light");
          Menu.content = Menu.Action (fun () -> callbacks.on_toggle_theme ()) };
        { Menu.label = Menu.Text (Locale.tr "toolbar.dark");
          Menu.content = Menu.Action (fun () -> callbacks.on_toggle_theme ()) };
      ] };
    { Menu.label = Menu.Text (Locale.tr "menu.settings");
      Menu.content = Menu.Tower [
        { Menu.label = Menu.Text (Locale.tr "menu.font");
          Menu.content = Menu.Action (fun () -> callbacks.on_show_font_chooser ()) };
      ] };
    { Menu.label = Menu.Text (Locale.tr "menu.help");
      Menu.content = Menu.Tower [
        { Menu.label = Menu.Text (Locale.tr "menu.about");
          Menu.content = Menu.Action (fun () -> ()) };
      ] };
  ] in
  let bar = Menu.bar entries in
  (* 菜单项保持文字的自然宽度并左对齐，窗口变宽时右侧留白；
     否则 Bogue 会把各菜单项按比例拉伸到整个窗口宽度 *)
  List.iter Layout.disable_resize (Layout.get_rooms bar);
  bar
