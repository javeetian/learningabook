(** GUI 功能插件接口。

    Kernel 底层插件（Reader / Search / Thumbnails 等）负责数据与能力；
    GUI 功能插件负责与用户界面相关的扩展：菜单项、工具栏按钮、生命周期联动、
    弹窗/设置入口以及插件间请求。

    约定：
    - 插件由 main.ml 在启动时通过 [Gui_plugin_registry.register] 注册；
    - 主窗口构建界面时创建 [gui_context]，调用 [Gui_plugin_registry.init]，
      之后通过 [Gui_plugin_registry.dispatch_*] 派发书籍/翻页/主题/语言/选区等事件；
    - 插件不得反向依赖 Main_window，所有界面交互通过 [gui_context] 回调完成；
    - 插件函数抛出的异常会被注册表捕获并记录日志，不影响主界面其它插件。 *)

type theme_mode = [ `Light | `Dark | `Paper | `Ocean | `Forest | `Custom ]

(** 主窗口提供给 GUI 插件的上下文：状态查询 + 受控 UI 操作 *)
type gui_context = {
  kernel : Kernel.t;
  db : Db.t option;
  current_book : unit -> Plugin_intf.book_handle option;
  current_page : unit -> int;              (* 1-based 当前页 *)
  total_pages : unit -> int;
  is_fixed_layout : unit -> bool;          (* 当前是否为 PDF/CBZ/CBR 固定版式 *)
  is_pdf : unit -> bool;
  theme : unit -> theme_mode;
  language : unit -> Locale.lang;
  current_selection : unit -> (string * (int * int) option);
  (* (选中文本, Some (起止字节偏移))；无选区时为 ("", None) *)
  show_info : string -> unit;              (* 通用信息弹窗 *)
  show_modal : ?on_close:(unit -> unit) -> Bogue.Layout.t -> unit;
  close_modal : unit -> unit;
  request_reader : string -> string;       (* Kernel.request "Reader" 并返回空串兜底 *)
  go_to_page : int -> unit;                (* 1-based 跳页 *)
  refresh_ui : unit -> unit;               (* 刷新菜单/工具栏/目录/笔记/状态栏 *)
  open_book_in_new_tab : string -> unit;
  load_setting : string -> string option;
  save_setting : string -> string -> unit;
}

(** 插件菜单项挂载到哪个内置菜单；[Menu_tools] 会在存在条目时创建“工具”菜单 *)
type menu_section =
  | Menu_file
  | Menu_view
  | Menu_settings
  | Menu_tools
  | Menu_help

type menu_item = {
  mi_id : string;                          (* 插件内唯一 id *)
  mi_label : string;                       (* 已本地化显示文本 *)
  mi_section : menu_section;
  mi_order : int;                          (* 同菜单内排序，越小越靠前 *)
  mi_enabled : (gui_context -> bool) option;
  mi_action : gui_context -> unit;
}

type toolbar_item = {
  ti_id : string;
  ti_label : string;                       (* 按钮显示文本 *)
  ti_order : int;
  ti_visible : (gui_context -> bool) option;
  ti_active : (gui_context -> bool) option;
  ti_action : gui_context -> unit;
}

(** 插件快捷键贡献项；插件被禁用时动作不会执行 *)
type shortcut_item = {
  si_id : string;
  si_key : Tsdl.Sdl.keycode;
  si_ctrl : bool;
  si_shift : bool;
  si_visible : (gui_context -> bool) option;
  si_enabled : (gui_context -> bool) option;
  si_action : gui_context -> unit;
}

(** GUI 插件模块签名。可使用 [Defaults] 提供生命周期/贡献点的默认空实现后覆写需要项。 *)
module type GUI_PLUGIN = sig
  include Plugin_intf.PLUGIN_INFO

  (* Optional i18n keys for display name / description; None falls back to raw values *)
  val name_key : string option
  val description_key : string option

  (* ── 生命周期钩子 ── *)
  val on_gui_load : gui_context -> unit
  val on_gui_unload : unit -> unit
  val on_book_open : gui_context -> Plugin_intf.book_handle -> unit
  val on_book_close : gui_context -> unit
  val on_page_change : gui_context -> int -> unit         (* 1-based 页码 *)
  val on_theme_change : gui_context -> theme_mode -> unit
  val on_language_change : gui_context -> Locale.lang -> unit
  val on_selection : gui_context -> string -> (int * int) option -> unit
  val on_app_close : gui_context -> unit

  (* ── UI 贡献点 ── *)
  val menu_items : gui_context -> menu_item list
  val toolbar_items : gui_context -> toolbar_item list
  val shortcuts : gui_context -> shortcut_item list
  (* 右键菜单片段：(排序槽位, 布局)，数值越小越靠前 *) 
  val selection_menu_sections : gui_context -> (int * Bogue.Layout.t) list
  val sidebar_widget : gui_context -> Bogue.Layout.t option
  val right_sidebar_widget : gui_context -> Bogue.Layout.t option

  (* ── 插件间请求（由 Gui_plugin_registry.request 转发） ── *)
  val handle_request : gui_context -> string -> string option
end

(** 默认实现：只需要覆写实际使用的钩子/贡献点。 *)
module Defaults = struct
  let name_key : string option = None
  let description_key : string option = None
  let on_gui_load (_ctx : gui_context) = ()
  let on_gui_unload () = ()
  let on_book_open (_ctx : gui_context) (_book : Plugin_intf.book_handle) = ()
  let on_book_close (_ctx : gui_context) = ()
  let on_page_change (_ctx : gui_context) (_page : int) = ()
  let on_theme_change (_ctx : gui_context) (_theme : theme_mode) = ()
  let on_language_change (_ctx : gui_context) (_lang : Locale.lang) = ()
  let on_selection (_ctx : gui_context) (_text : string)
      (_range : (int * int) option) = ()
  let on_app_close (_ctx : gui_context) = ()
  let menu_items (_ctx : gui_context) : menu_item list = []
  let toolbar_items (_ctx : gui_context) : toolbar_item list = []
  let shortcuts (_ctx : gui_context) : shortcut_item list = []
  let selection_menu_sections (_ctx : gui_context) : (int * Bogue.Layout.t) list = []
  let sidebar_widget (_ctx : gui_context) : Bogue.Layout.t option = None
  let right_sidebar_widget (_ctx : gui_context) : Bogue.Layout.t option = None
  let handle_request (_ctx : gui_context) (_req : string) : string option = None
end
