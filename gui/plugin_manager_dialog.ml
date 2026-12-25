(** GUI 插件管理弹窗：列出 [Gui_plugin_registry.list_plugins] 中的全部插件，
    显示启用状态与版本/说明，点击条目切换启用/禁用并刷新菜单与工具栏。 *)

open Ui_dialogs

let rec show ~(on_change : unit -> unit) () : unit =
  let open Bogue in
  let c = dialog_colors () in
  let w = 560 in
  let content_w = w - 40 in
  let plugins = Gui_plugin_registry.list_plugins Gui_plugin_registry.default in
  let toggle name enabled =
    Gui_plugin_registry.set_enabled Gui_plugin_registry.default name (not enabled);
    (try on_change () with _ -> ());
    close_modal ();
    show ~on_change ()
  in
  let make_row (name, version, description, enabled) =
    let state = if enabled then "● " else "○ " in
    let title = state ^ name ^ (if version = "" then "" else "  v" ^ version) in
    let bg = if enabled then c.dc_selected else c.dc_card in
    let hover = if enabled then c.dc_selected else c.dc_input_bg in
    let lbl =
      Label.create ~size:13 ~align:Draw.Min
        ~fg:(Draw.opaque c.dc_text) title
    in
    let btn =
      Widget.button ~kind:Button.Trigger ~label:lbl
        ~bg_off:(Style.opaque_bg bg)
        ~bg_on:(Style.opaque_bg c.dc_selected)
        ~bg_over:(Some (Style.opaque_bg hover))
        ~border_color:(Draw.opaque c.dc_line)
        ~action:(fun _ -> toggle name enabled)
        title
    in
    let btn_room = Layout.resident ~w:content_w ~h:30 btn in
    let desc_rooms =
      if description = "" then []
      else
        wrapped_label_rooms ~w:content_w ~size:11 ~line_h:16
          ~fg:c.dc_muted description
    in
    let room =
      Layout.tower ~name:("plugin_row_" ^ name) ~sep:2 ~hmargin:0 ~vmargin:2
        ~align:Draw.Min (btn_room :: desc_rooms)
    in
    Layout.disable_resize room;
    room
  in
  let rows =
    match plugins with
    | [] ->
        [ Layout.resident ~w:content_w ~h:24
            (Widget.label ~size:12 ~align:Draw.Min
               ~fg:(Draw.opaque c.dc_muted) "—") ]
    | _ -> List.map make_row plugins
  in
  let list_room =
    Layout.tower ~name:"plugin_manager_list" ~sep:8 ~hmargin:0 ~vmargin:0
      ~align:Draw.Min rows
  in
  Layout.disable_resize list_room;
  let title_room =
    Layout.resident ~w:content_w ~h:26
      (Widget.label ~size:17 ~align:Draw.Min
         ~fg:(Draw.opaque c.dc_text) (Locale.tr "sidebar.plugins"))
  in
  let close_btn =
    make_dialog_button ~w:96 ~h:30 ~text:(Locale.tr "font.close")
      ~primary:false ~action:(fun () -> close_modal ())
  in
  let footer =
    Layout.flat ~name:"plugin_manager_footer" ~sep:8 ~margins:0 [
      Layout.empty ~w:(content_w - 96) ~h:30 ();
      close_btn;
    ]
  in
  let popup =
    Layout.tower ~name:"plugin_manager_popup" ~sep:8 ~hmargin:20 ~vmargin:14
      ~align:Draw.Min ~background:(dialog_card_background c)
      [ title_room;
        dialog_separator ~w:content_w ~color:c.dc_line;
        list_room;
        footer ]
  in
  show_modal popup
