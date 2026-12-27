(** 全局运行时核心状态（引擎画布/页面与内核/数据库引用）。
    单独成模块后，各 GUI 子模块可共享同一组 ref，无需反向依赖 Main_window。 *)

let engine_font : Engine.font option ref = ref None
let engine_canvas : Engine.canvas option ref = ref None
let engine_pages : Engine.page list ref = ref []
let engine_cur_page : int ref = ref 0
let kernel_ref : Kernel.t option ref = ref None
let db_ref : Db.t option ref = ref None

(* 根布局，用于挂载右键菜单/提示弹窗 *)
let root_layout_ref : Bogue.Layout.t option ref = ref None

(* 笔记/高亮交互共享状态与刷新回调 *)
let collapsed_note_ids : (int, unit) Hashtbl.t = Hashtbl.create 32
let refresh_notes_ref : (unit -> unit) ref = ref (fun () -> ())
let ensure_notes_visible_ref : (unit -> unit) ref = ref (fun () -> ())
let focused_note_id : int option ref = ref None
let focused_highlight_id : int option ref = ref None
let scroll_to_focused_ref : bool ref = ref false

let status_font_ref : Engine.font option ref = ref None

(** 阅读区字体路径：优先用户在设置里选择的字体，否则用系统默认中文字体。
    状态栏也用同一字体（内置 UI 字体资源可能缺字/损坏，不能保证渲染出字形）。 *)
let reader_font_path () =
  match !db_ref with
  | Some db ->
      (match Db.load_setting db "font_path" with
       | Some p when Sys.file_exists p -> p
       | _ -> Engine.default_font_path)
  | None -> Engine.default_font_path

let ch_texts_cache : string array ref = ref [||]

(* 笔记/区域批注共享 UI 状态 *)
(* 区域框选拖拽草稿：(页索引, x0, y0, x1, y1, 颜色 RGB) 归一化未旋转页面坐标 *)
let region_draft_ref :
    (int * float * float * float * float * (int * int * int)) option ref =
  ref None
(* 区域拖拽模式：新建选区 / 移动已有区域 / 拖拽边角（hx,hy：-1 左/上，1 右/下，0 不调整） *)
type region_drag_mode =
  | Region_drag_new
  | Region_drag_move
  | Region_drag_resize of int * int
(* 正在拖动的已有区域笔记 id：绘制叠加层时暂时隐藏原位置，仅显示草稿 *)
let region_drag_note_id_ref : int option ref = ref None
(* ── 右侧笔记栏状态 ── *)
let notes_room : Bogue.Layout.t option ref = ref None
let notes_panel_height : int ref = ref 480
let notes_width_ref : int ref = ref Styles.default_rightbar_width
(* 笔记列表滚动偏移（Bogue clip 的 voffset，<=0）；重建笔记栏时恢复滚动位置 *)
let notes_scroll_ref : int ref = ref 0
(* 被折叠的笔记/高亮卡片 id；只显示标题行，折叠状态在本次运行内保留 *)
let collapsed_highlight_ids : (int, unit) Hashtbl.t = Hashtbl.create 32
(* 笔记栏筛选：全部 / 高亮 / 普通笔记 / 区域批注 *)
type notes_filter = Notes_filter_all | Notes_filter_highlights
                   | Notes_filter_notes | Notes_filter_regions
let notes_filter_ref : notes_filter ref = ref Notes_filter_all
(* 当前页的高亮/笔记缓存（渲染下划线与选区/右键查找用） *)
let page_highlights : Db.highlight list ref = ref []
let page_notes : Db.note list ref = ref []
(* 整本书的高亮/笔记（右侧笔记栏展示用；不随分页变化而增减） *)
let all_highlights_ref : Db.highlight list ref = ref []
let all_notes_ref : Db.note list ref = ref []
let editing_note_id : int option ref = ref None
let new_note_editing_id : int option ref = ref None
let note_edit_draft : (int * string * int * int) option ref = ref None
let last_note_click : (int * float) option ref = ref None

(* 高亮色盘弹窗在文件后部定义（依赖通用弹窗辅助函数），这里先留回调引用 *)
let show_highlight_palette_ref :
  (int -> int -> int -> Db.highlight option -> unit) ref =
  ref (fun _ _ _ _ -> ())

(* 左侧栏/布局/流式分页共享状态与回调 *)
let relayout_ref : (unit -> unit) ref = ref (fun () -> ())
let ensure_toc_visible_ref : (unit -> unit) ref = ref (fun () -> ())
let is_left_sidebar_visible_ref : (unit -> bool) ref = ref (fun () -> true)
let hide_toc_if_visible_ref : (unit -> unit) ref = ref (fun () -> ())
let go_page_abs_ref : (int -> unit) ref = ref (fun _ -> ())
let thumbnails_page_changed_ref : (unit -> unit) ref = ref (fun () -> ())
let bookmarks_page_changed_ref : (unit -> unit) ref = ref (fun () -> ())
let corrected_pages : int array ref = ref [||]
let ch_pages_cache : (Engine.page list) option array ref = ref [||]
let ch_page_offset : int array ref = ref [||]  (* 每章在 engine_pages 中的起始 0-based 索引 *)

(* 封面与闪烁高亮共享状态 *)
let cover_image_path_ref : string option ref = ref None
let cover_chapter_index_ref : int ref = ref (-1)
let flash_range : (int * int * int) option ref = ref None
let flash_timeout : Bogue.Timeout.t option ref = ref None

(* 右键选区菜单状态与「...」双击判定 *)
let selection_menu_ref : (Bogue.Layout.t * Bogue.Layout.t) option ref = ref None
let close_selection_menu_ref : (unit -> unit) ref = ref (fun () -> ())
(* 右键菜单当前作用的范围与已有高亮/笔记，以及用于更新文案的按钮 *)
let menu_range_ref : (int * int * int) option ref = ref None
let menu_highlight_ref : Db.highlight option ref = ref None
let menu_note_ref : Db.note option ref = ref None
let selection_menu_highlight_btn : Bogue.Widget.t option ref = ref None
let selection_menu_note_btn : Bogue.Widget.t option ref = ref None
let selection_menu_palette_btn : Bogue.Widget.t option ref = ref None
(* 右键菜单可见时的轮询：点击菜单外区域自动关闭菜单 *)
let selection_menu_bounds : (int * int * int * int) option ref = ref None
let selection_menu_armed = ref false
let selection_menu_poll : Bogue.Timeout.t option ref = ref None
let selection_menu_opened_at = ref 0.0
let selection_menu_gen = ref 0
(* 「...」按钮单击/双击判定与延迟执行 *)
let palette_click_pending = ref false
let palette_click_last = ref 0.0
let palette_click_timeout : Bogue.Timeout.t option ref = ref None
let palette_click_gen = ref 0

let secondary_window_ref : bool ref = ref false
let custom_titlebar_active_ref = ref false

(* 状态栏共享状态 *)
let status_canvas_ref : Engine.canvas option ref = ref None
let status_text_ref : string ref = ref ""
let status_width_ref : int ref = ref 1200
let status_height_ref : int ref = ref Styles.statusbar_height

(* 阅读区交互引用 *)
let reader_room : Bogue.Layout.t option ref = ref None
let sel_last_render = ref 0.0
let last_underline_click : (int * int * float) option ref = ref None
let last_reader_click : (int * int * float) option ref = ref None
let context_range_ref : (int * int * int) option ref = ref None

(* 阅读区事件共享状态 *)
let reader_widget_ref : Bogue.Widget.t option ref = ref None
let sel_anchor : (int * int) option ref = ref None   (* (章节, 字节偏移) *)
let sel_cursor : (int * int) option ref = ref None
let sel_dragging = ref false
let last_wheel_turn = ref 0.0
let cleanup_new_note_ref : (unit -> unit) ref = ref (fun () -> ())
let cover_front_page_ref : bool ref = ref false

(* 窗口布局模式与状态类型 *)
type layout_mode = Reading | NoteTaking | Classroom

type window_state = {
  mutable mode : layout_mode;
  mutable menu_visible : bool;
  mutable tabs_visible : bool;
  mutable left_visible : bool;
  mutable right_visible : bool;
  mutable toolbar_visible : bool;
  mutable statusbar_visible : bool;
  mutable fullscreen : bool;
  mutable left_width : int;
  mutable right_width : int;
}

(* 当前布局模式（阅读 / 课堂）与切换回调；课堂模式由 Classroom 插件激活 *)
let layout_mode_ref : layout_mode ref = ref Reading
let apply_layout_mode_ref : (layout_mode -> unit) ref = ref (fun _ -> ())
let select_right_tab_ref : (string -> unit) ref = ref (fun _ -> ())

(* 课堂模式：教师广播的远端高亮（仅内存，不写入数据库） *)
type classroom_highlight = {
  chl_chapter : int;
  chl_start : int;
  chl_end : int;
  chl_color : string;
  chl_style : string;
  chl_text : string;
}
let classroom_highlights_ref : classroom_highlight list ref = ref []
let redraw_highlights_ref : (unit -> unit) ref = ref (fun () -> ())


(* 窗口命令/视图开关共享回调 *)
let ensure_pdf_toolbar_ref : (unit -> unit) ref = ref (fun () -> ())
let open_book_from_path_ref : (string -> unit) option ref = ref None
let open_in_new_tab_ref : (string -> unit) option ref = ref None
let pdf_password_session : (string, string) Hashtbl.t = Hashtbl.create 4
let pdf_verified_session : (string, unit) Hashtbl.t = Hashtbl.create 8
let toggle_menubar_ref : (unit -> unit) ref = ref (fun () -> ())
let toggle_fullscreen_ref : (unit -> unit) ref = ref (fun () -> ())
let toggle_sidebar_ref : ([ `Left | `Right ] -> unit) ref = ref (fun _ -> ())
let toggle_toolbar_ref : (unit -> unit) ref = ref (fun () -> ())
let toggle_statusbar_ref : (unit -> unit) ref = ref (fun () -> ())
let toggle_tabs_ref : (unit -> unit) ref = ref (fun () -> ())
let toggle_zen_ref : (unit -> unit) ref = ref (fun () -> ())
let zen_mode_ref : bool ref = ref false
let save_ui_state_ref : (unit -> unit) ref = ref (fun () -> ())
let print_pages_ref : (unit -> unit) ref = ref (fun () -> ())

(* 界面刷新回调 *)
let document_mode_changed_ref : (unit -> unit) ref = ref (fun () -> ())
let bg_update_ref : (unit -> unit) ref = ref (fun () -> ())

(* 窗口/视图状态与设置读取共享引用 *)
let initial_window_pos_ref : (int * int) option ref = ref None
let zen_titlebar_hidden_ref : bool ref = ref false
let restore_window_state_ref : (unit -> unit) ref = ref (fun () -> ())
let ui_state_ready_ref : bool ref = ref false
let titlebar_obj_ref : Title_bar.t option ref = ref None
let titlebar_room_ref : Bogue.Layout.t option ref = ref None
let apply_chrome_theme_ref : (unit -> unit) ref = ref (fun () -> ())

let load_bool_setting (db : Db.t) (key : string) (default : bool) : bool =
  match Db.load_setting db key with
  | Some "1" -> true
  | Some "0" -> false
  | _ -> default

let load_int_setting (db : Db.t) (key : string) (default : int)
    (lo : int) (hi : int) : int =
  match Db.load_setting db key with
  | Some s ->
      (match int_of_string_opt s with
       | Some v when v >= lo && v <= hi -> v
       | _ -> default)
  | None -> default

(** 查询指定名称的内核插件是否启用（默认启用，便于无内核环境测试） *)
let plugin_enabled (name : string) : bool =
  match !kernel_ref with
  | Some k -> Kernel.is_enabled k name
  | None -> true

(** 笔记/高亮 UI 插件当前是否启用（由 GUI 插件注册表状态驱动） *)
let notes_ui_enabled () : bool =
  try
    Gui_plugin_registry.is_enabled Gui_plugin_registry.default
      Gui_plugin_intf.notes_ui_plugin_id
  with _ -> true
