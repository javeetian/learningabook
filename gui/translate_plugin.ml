(** 内置 GUI 插件：选中文本翻译（右键菜单「翻译」入口与设置菜单中的翻译设置/历史入口）。 *)

open Gui_plugin_intf

let name = "Translation"
let version = "1.0.0"
let description = "Translation tools plugin"

include Defaults

let name_key = Some "translate.title"
let description_key = Some "plugin.translate.desc"

let selection_menu_sections (_ctx : gui_context)
    : (int * Bogue.Layout.t) list =
  let open Bogue in
  let menu_w = 220 in
  let translate_item =
    Layout.resident ~w:menu_w ~h:30
      (Widget.button ~kind:Button.Trigger (Locale.tr "menu.translate")
         ~action:(fun _ ->
           let range = !Runtime_state.menu_range_ref in
           Selection_menu.close_selection_menu ();
           match range with
           | Some range -> !Translate_ui.start_translation_ref range
           | None -> ()))
  in
  [ (100, translate_item) ]

let menu_items (_ctx : gui_context) : menu_item list =
  [ { mi_id = "translate-settings";
      mi_label = Locale.tr "menu.translate_settings";
      mi_section = Menu_settings;
      mi_order = 20;
      mi_enabled = None;
      mi_action = (fun _ -> Translate_ui.show_translate_settings_dialog ()) };
    { mi_id = "translate-history";
      mi_label = Locale.tr "menu.translate_history";
      mi_section = Menu_settings;
      mi_order = 30;
      mi_enabled = None;
      mi_action = (fun _ -> Translate_ui.show_translate_history_dialog ()) } ]
