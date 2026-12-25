include Window_commands

include Runtime_state
include Path_utils
include Fixed_layout
include Drawing_annotations
(* 本次会话内记住已验证的加密 PDF 密码（仅内存，不写入磁盘） *)
(* 本次会话内已确认无需密码即可打开的 PDF 路径；切换标签时无需重复探测 *)
(* build_layout 安装：供启动时加密 PDF 弹出密码框后复用正常打开流程 *)
(* build_layout 安装：用户主动打开文件/最近文件/拖放文件时在新标签页中打开 *)
(* 新建独立窗口（新进程，共享同一 SQLite/WAL 数据） *)
(* 当前进程是否为新开的次要窗口（启动时错开窗口位置、不恢复最大化/全屏） *)
(* 命令行指定新窗口初始位置（逻辑屏幕坐标；用于拖出标签时新窗口跟随鼠标落点） *)
include Tabs_model
include Tabs_controller

(** 前向声明：状态栏/目录行数变化后按当前窗口尺寸重新套用布局 *)

(* 前向声明：页码变化/笔记增删后重建右侧笔记栏 *)
(* 前向声明：高亮/笔记操作时展开右侧笔记栏（若之前被收起） *)
(* 前向声明：搜索时展开左侧栏（若之前被收起） *)
(* 前向声明：跳转到指定页（笔记条目点击跳转用） *)
(* 前向声明：当前页变化后更新左栏缩略图高亮并保持当前页可见 *)
(* 禅模式：临时隐藏标题栏以外的所有视图（标签栏/工具栏/状态栏/目录栏/笔记栏/菜单栏），
   等效于把 F5–F10 的视图逐个隐藏；退出时恢复原视图开关与窗口位置尺寸 *)
(* 禅模式是否同时隐藏标题栏（窗口收拢到只剩正文内容） *)
(* 窗口/视图状态持久化：build_layout 安装实现，run_app 在窗口就绪后恢复 *)
include Translate_ui

include App_chrome
include Ui_colors

include Annotation_model
include Ui_theme

include Ui_theme_files

(* ── 阅读区划词状态 ── *)
(* 鼠标滚轮翻页的节流时间戳，避免触控板一次滑动翻很多页 *)
(* 当前书籍的封面图片临时文件与封面章节索引 *)
(* 封面作为第一章前的一页插入（书籍没有独立封面章节时） *)
(* 点击点状下划线后，右侧笔记栏需要定位/高亮的条目 *)
(* 下次重建笔记栏时滚动到 focused 卡片（保持列表顺序，不置顶） *)
(* 正在编辑的笔记 id；单击笔记后短暂高亮原文的范围 (章节, start, end) *)
(* 通过右键“新建笔记”刚创建的空白笔记 id；取消/离开时若仍为空则删除 *)
(* 编辑中的草稿（note_id, text, cursor, scroll），editor 高度变化重建时恢复状态 *)
(* 阅读区双击下划线：记录上次点击的卡片类型/ID/时间，用于识别双击 *)
(* 阅读区最近一次左键按下的窗口坐标与时间，用于识别双击文字下划线区域 *)
(* 阅读区当前上下文范围：点击/双击下划线后，右键菜单作用于该高亮范围 *)
(* 清理正在编辑的空白新笔记（reset_selection 早于 DB/刷新函数定义，用回调延后绑定） *)
(* 根布局，用于挂载右键菜单/提示弹窗 *)
include Recent_files
(* 后台 UI 刷新函数引用 *)

include Page_anchor
(* 全书排版：加载文本缓存，排版第一章，启动后台排版 *)
include Selection_model
(* 刷新当前页高亮缓存：新数据按锚点筛，旧数据回退到 page 字段 *)
include Document_session
(* 渲染 PDF 连续垂直滚动模式：只渲染视口内的页面及其叠加层 *)
include Fixed_page_render
let () = set_host {
  h_chapter_of_page = chapter_of_page;
  h_is_front_cover_page = is_front_cover_page;
  h_page_in_chapter = page_in_chapter;
  h_selection_flash_marks = selection_flash_marks;
  h_selection_range = selection_range;
}
let () = Translate_ui.set_host {
  current_book_id;
  current_page_1;
  selected_text;
  find_note_for_range = (fun ~highlight_id ch s e ->
    find_note_for_range ?highlight_id ch s e);
  find_highlight_for_range;
  refresh_page_notes;
  render_underlines_only;
}


include Document_actions
include Selection_menu
let () = set_host {
  h_add_highlight_range = (fun ~color ~style ch s e ->
    add_highlight_range ~color ~style ch s e);
  h_create_blank_note_for_range = create_blank_note_for_range;
  h_delete_highlight_by_id = delete_highlight_by_id;
  h_delete_note_by_id = delete_note_by_id;
  h_refresh_page_highlights = refresh_page_highlights;
  h_reset_selection = reset_selection;
  h_selected_text = selected_text;
}
include Status_navigation
let () = set_host {
  h_anchor_of_page = anchor_of_page;
  h_bookmark_display_page = bookmark_display_page;
  h_chapter_of_page = chapter_of_page;
  h_current_book_id = current_book_id;
  h_current_page_1 = current_page_1;
  h_fixed_lazy_page_text = fixed_lazy_page_text;
  h_is_front_cover_page = is_front_cover_page;
  h_layout_chapter = (fun ~log i -> layout_chapter ~log i);
  h_load_book_bookmarks = load_book_bookmarks;
  h_page_of_anchor = page_of_anchor;
  h_refresh_page_highlights = refresh_page_highlights;
  h_refresh_page_notes = refresh_page_notes;
  h_reset_selection = reset_selection;
  h_save_current_anchor = save_current_anchor;
  h_update_reader_cursor = update_reader_cursor;
}
include Left_panel
let () = set_host {
  h_anchor_of_page = anchor_of_page;
  h_bookmark_display_page = bookmark_display_page;
  h_current_book_id = current_book_id;
  h_current_page_1 = current_page_1;
  h_fixed_lazy_page_text = fixed_lazy_page_text;
  h_flash_text_range = flash_text_range;
  h_go_page_abs = go_page_abs;
  h_layout_chapter = (fun ~log i -> layout_chapter ~log i);
  h_load_book_bookmarks = load_book_bookmarks;
  h_page_of_anchor = page_of_anchor;
  h_prev_utf8_boundary = prev_utf8_boundary;
  h_plugin_sidebar_widgets = (fun () ->
    let gui =
      try Gui_plugin_registry.resolved_sidebar_widgets
            Gui_plugin_registry.default
      with _ -> []
    in
    let kernel =
      match !kernel_ref with
      | Some k -> (try Kernel.collect_sidebar_widgets k with _ -> [])
      | None -> []
    in
    gui @ kernel);
}
(* ── PDF 视图操作：工具切换、缩放、旋转、适合页面/宽度、滚动 ── *)
include Pdf_view_ops
let () = set_host {
  h_do_refresh_toolbar = (fun () -> !do_refresh_toolbar ());
  h_refresh_page_highlights = refresh_page_highlights;
  h_refresh_page_notes = refresh_page_notes;
  h_refresh_statusbar = refresh_statusbar;
  h_render_cur = render_cur;
  h_reset_selection = reset_selection;
  h_save_current_anchor = save_current_anchor;
  h_thumbnails_page_changed = (fun () -> !thumbnails_page_changed_ref ());
  h_update_reader_cursor = update_reader_cursor;
  h_clear_region_draft = (fun () -> region_draft_ref := None);
}
include Notes_panel
let () = set_host {
  h_cleanup_new_note = cleanup_new_note;
  h_close_selection_menu = close_selection_menu;
  h_current_book_id = current_book_id;
  h_current_page_1 = current_page_1;
  h_current_highlight_rgb = current_highlight_rgb;
  h_delete_highlight_by_id = delete_highlight_by_id;
  h_delete_note_by_id = delete_note_by_id;
  h_do_full_layout = do_full_layout;
  h_flash_text_range = flash_text_range;
  h_highlight_display_page = highlight_display_page;
  h_highlight_rgb = highlight_rgb;
  h_note_is_region = note_is_region;
  h_note_region_rgb = note_region_rgb;
  h_page_of_anchor = page_of_anchor;
  h_prev_utf8_boundary = prev_utf8_boundary;
  h_refresh_page_notes = refresh_page_notes;
  h_refresh_statusbar = refresh_statusbar;
  h_refresh_toc = refresh_toc;
  h_render_cur = render_cur;
  h_render_marks_only = render_marks_only;
  h_render_underlines_only = render_underlines_only;
  h_reset_selection = reset_selection;
  h_selected_text = selected_text;
  h_selection_range = selection_range;
  h_go_page_abs = (fun p -> !go_page_abs_ref p);
  h_relayout = (fun () -> !relayout_ref ());
}
include Ui_dialogs
let () = close_popups_before_modal_ref := close_selection_menu

include Font_dialog
let () = set_host {
  h_do_full_layout = (fun () -> do_full_layout ());
  h_render_cur = render_cur;
  h_refresh_statusbar = refresh_statusbar;
  h_refresh_toc = refresh_toc;
}
include Region_drawing_ui
let () = set_host {
  h_apply_highlight_color = apply_highlight_color;
  h_current_book_id = current_book_id;
  h_current_highlight_color = current_highlight_color;
  h_custom_highlight_color = custom_highlight_color;
  h_custom_highlight_rgb = custom_highlight_rgb;
  h_delete_note_by_id = delete_note_by_id;
  h_palette_button_palette = palette_button_palette;
  h_refresh_annotations = refresh_annotations;
  h_refresh_page_notes = refresh_page_notes;
  h_remember_custom_highlight_color = remember_custom_highlight_color;
  h_render_cur = render_cur;
  h_render_underlines_only = render_underlines_only;
  h_reset_selection = reset_selection;
}
include Export_ui
let () = set_host {
  h_anchor_of_page = anchor_of_page;
  h_chapter_of_page = chapter_of_page;
  h_page_of_anchor = page_of_anchor;
  h_ensure_fixed_texts_loaded = ensure_fixed_texts_loaded;
  h_highlight_display_page = highlight_display_page;
  h_highlight_rgb = highlight_rgb;
  h_highlight_style_code = highlight_style_code;
  h_normalize_highlight_color = normalize_highlight_color;
  h_note_display_page = note_display_page;
  h_note_is_region = note_is_region;
  h_note_page_label = note_page_label;
  h_note_quote_source_text = note_quote_source_text;
  h_note_region_rgb = note_region_rgb;
  h_refresh_page_highlights = refresh_page_highlights;
  h_refresh_page_notes = refresh_page_notes;
  h_render_underlines_only = render_underlines_only;
}
include Pdf_password_dialog
include Theme_dialog
let () = set_host {
  h_do_refresh_menubar = (fun () -> !do_refresh_menubar ());
  h_set_theme_now = set_theme_now;
}
(* ── 主体内容区 ── *)

(* 整体窗口布局：
    tower [
      menu                              (* 第一行，Bogue Menu.bar 自身管理 *)
      toolbar_bar                       (* 第二行 *)
      flat [ left_toc | reader | right_notes ]  (* 第三行 *)
      statusbar                         (* 第四行 *)
    ] *)
include Reader_geometry
let () = set_host {
  h_chapter_of_page = chapter_of_page;
  h_open_external_url = open_external_url;
  h_reset_selection = reset_selection;
}

include Reader_interaction
let () = Reader_interaction.set_host {
  h_reset_selection = reset_selection;
}
let () = Reader_events.set_host {
  h_mouse_left_pressed = mouse_left_pressed;
  h_reset_selection = reset_selection;
  h_selected_text = selected_text;
  h_selection_range = selection_range;
  h_update_reader_cursor = update_reader_cursor;
}

include Window_geometry

let build_layout (kernel : Kernel.t) (state : window_state) : Bogue.Layout.t =
  Layout_builder.build ~kernel ~state

(** 语言切换后刷新菜单栏 *)
include App_layout_runtime
let () = set_host {
  h_left_align_menu_labels = left_align_menu_labels;
  h_find_app_icon_path = find_app_icon_path;
  h_do_full_layout = (fun () -> do_full_layout ());
  h_render_cur = render_cur;
  h_refresh_statusbar = refresh_statusbar;
  h_refresh_toc = refresh_toc;
}
let run_app ?(initial_file : string option = None) ?(new_window = false)
    ?(initial_window_pos : (int * int) option = None)
    (kernel : Kernel.t) (db : Db.t) (ui_font : string option) : unit =
  App_startup.run ~initial_file ~new_window ~initial_window_pos kernel db ui_font
