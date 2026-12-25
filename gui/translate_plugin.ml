(** 内置 GUI 插件：选中文本翻译（右键菜单「翻译」入口与设置菜单中的翻译设置/历史入口）。 *)

open Gui_plugin_intf

let name = "Translation"
let version = "1.0.0"
let description = "Translation tools plugin"

include Defaults

let name_key = Some "menu.translate"
let description_key = Some "plugin.translate.desc"

let selection_menu_items (_ctx : gui_context)
    (_sel : selection_menu_context) : selection_menu_item list =
  [ { smi_id = "translate";
      smi_order = 100;
      smi_label = (fun _ _ -> Locale.tr "menu.translate");
      smi_visible = None;
      smi_enabled = None;
      smi_action = (fun _ctx sel ->
        Selection_menu.close_selection_menu ();
        !Translate_ui.start_translation_ref sel.smc_range) } ]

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
