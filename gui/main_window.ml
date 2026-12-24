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
let statusbar_room : Bogue.Layout.t option ref = ref None

(** 前向声明：状态栏/目录行数变化后按当前窗口尺寸重新套用布局 *)
let toc_room : Bogue.Layout.t option ref = ref None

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

(* Windows 标题栏深色模式与自绘标题栏（win_dark_title.c） *)
external set_dark_titlebar : bool -> bool = "caml_set_dark_titlebar"
external enable_custom_titlebar : int -> int -> bool = "caml_enable_custom_titlebar"
external titlebar_window_ready : unit -> bool = "caml_titlebar_window_ready"
(* 全屏进入/退出：返回打包的客户端逻辑尺寸 (w lsl 16 lor h)，失败返回 -1 *)
(* 用系统默认浏览器/邮件客户端打开外部链接（Windows 使用 ShellExecuteW） *)
external open_url_system : string -> bool = "caml_open_url"
(* SDL2 拖放文件监听（sdl_drop_stub.c） *)
external init_drop_watch : unit -> bool = "caml_init_drop_watch"
external poll_drop_file : unit -> string = "caml_poll_drop_file"
(* 系统打印（win_print_stub.c）：1 成功，-1 取消，0 失败 *)
external print_bitmap_pages : int -> int -> (int -> string) -> string -> int = "caml_print_pages_with"

let open_external_url (raw : string) : bool =
  let url = String.trim raw in
  let lower = String.lowercase_ascii url in
  let starts p =
    String.length lower >= String.length p
    && String.sub lower 0 (String.length p) = p
  in
  let allowed =
    starts "http://" || starts "https://" || starts "mailto:"
    || starts "ftp://" || starts "ftps://"
  in
  let bad = ref false in
  String.iter (fun c ->
    let code = Char.code c in
    if code < 32 || code = 127 then bad := true
  ) url;
  if url = "" || !bad || not allowed then false
  else if Sys.win32 then open_url_system url
  else
    let opener =
      if Sys.file_exists "/usr/bin/xdg-open" then "/usr/bin/xdg-open"
      else if Sys.file_exists "/usr/bin/open" then "/usr/bin/open"
      else "xdg-open"
    in
    (try
       ignore (Unix.create_process opener [|opener; url|]
                 Unix.stdin Unix.stdout Unix.stderr);
       true
     with _ -> false)

(* Windows 统一使用应用内自绘标题栏（Win10/Win11 行为一致，跟随主题颜色） *)
let use_custom_titlebar () = Sys.win32

(** 查找 assets/icons/<name>：优先 exe 同目录，其次向上查找仓库根/当前目录 *)
let find_icon_path (name : string) : string option =
  let rec find_up (dir : string) =
    let candidate = Filename.concat dir (Filename.concat "assets/icons" name) in
    if Sys.file_exists candidate then Some candidate
    else
      let parent = Filename.dirname dir in
      if parent = dir || parent = "" then None else find_up parent
  in
  let exe_dir =
    try Filename.dirname Sys.executable_name with _ -> "." in
  let candidates =
    [Filename.concat exe_dir (Filename.concat "assets/icons" name);
     Filename.concat "assets/icons" name]
  in
  match find_up exe_dir with
  | Some p -> Some p
  | None -> List.find_opt Sys.file_exists candidates

let find_app_icon_path () : string option = find_icon_path "app.png"

(** 标题栏使用预缩放的小尺寸图标，缩小时“书”字仍然清晰可辨 *)
let find_titlebar_icon_path () : string option =
  match find_icon_path "app-titlebar.png" with
  | Some p -> Some p
  | None -> find_app_icon_path ()


include Ui_colors

include Annotation_model
include Ui_theme

(** 同步窗口标题栏颜色：设置 DWM 深色属性（窗口边框/阴影），
    并更新自绘标题栏的主题配色 *)
let apply_titlebar_theme () =
  ignore (set_dark_titlebar (theme_uses_dark_colors ()));
  match !titlebar_obj_ref with
  | Some tb ->
      let (bg, fg) = titlebar_colors_for_theme () in
      Title_bar.set_theme tb ~bg ~fg
  | None -> ()
(* 刷新分隔线等不随房间替换重建的界面框颜色 *)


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
(* 软件亮度遮罩：全屏半透明黑色层（不修改系统亮度，仅调暗本应用显示） *)
let brightness_screen_ref : Bogue.Layout.t option ref = ref None
let brightness_screen_widget_ref : Bogue.Widget.t option ref = ref None

let apply_brightness () =
  let v = max 0 (min 100 !Menubar.brightness_ref) in
  (* 100% -> 完全透明；0% -> alpha 210，仍保留少量可视度避免全黑无法操作 *)
  let alpha = int_of_float (float (100 - v) *. 2.1 +. 0.5) in
  match !brightness_screen_widget_ref with
  | None -> ()
  | Some w ->
      (try
         let box = Bogue.Widget.get_box w in
         Bogue.Box.set_style box
           (Bogue.Style.of_bg
              (Bogue.Style.Solid
                 (Bogue.Draw.set_alpha alpha Bogue.Draw.black)));
         Bogue.Widget.update w
       with _ -> ())

(** 把亮度遮罩所在图层移到所有图层（包括菜单栏/下拉菜单/弹窗图层）之上。
    每帧显示前调用；若已在最上层则不做任何改动。 *)
let ensure_brightness_on_top () =
  match !brightness_screen_ref with
  | None -> ()
  | Some screen ->
      if !Menubar.brightness_ref < 100 then
        (try
           let room : Bogue__B_layout.room = Obj.magic screen in
           let layer = room.Bogue__B_layout.layer in
           let is_top =
             match layer, Bogue__B_chain.last layer with
             | Some a, Some b -> a == b
             | _ -> false
           in
           if not is_top then begin
             let top = Bogue__B_chain.last layer in
             ignore (Bogue__B_chain.remove layer);
             let new_layer =
               Bogue__B_chain.insert_after top (Bogue__B_draw.new_layer ())
             in
             Bogue__B_layout.set_layer ~debug:false room new_layer
           end
         with _ -> ())

(** 把 Bogue 下拉菜单项文字改为左对齐（Bogue 默认在整行宽度内居中）。
    菜单项布局名称为 "menu entry label"，文字是其中的 Label 控件；
    这里直接将其 align 字段改为 Draw.Min。 *)
let left_align_menu_labels () =
  match !root_layout_ref with
  | None -> ()
  | Some root ->
      let rec visit (room : Bogue__B_layout.room) =
        (match room.Bogue__B_layout.name with
         | Some "menu entry label" ->
             Bogue__B_layout.iter_widgets (fun (w : Bogue__B_widget.t) ->
               match w.Bogue__B_widget.kind with
               | Bogue__B_widget.Label l ->
                   Obj.set_field (Obj.repr l) 1 (Obj.repr Bogue.Draw.Min)
               | _ -> ()) room
         | _ -> ());
        match room.Bogue__B_layout.content with
        | Bogue__B_layout.Rooms rooms -> List.iter visit rooms
        | Bogue__B_layout.Resident _ -> ()
      in
      (try visit (Obj.magic root : Bogue__B_layout.room) with _ -> ())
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


let delete_highlight_by_id (highlight_id : int) =
  (match !db_ref with
   | Some db -> (try Db.remove_highlight db highlight_id with _ -> ())
   | None -> ());
  Hashtbl.remove collapsed_highlight_ids highlight_id;
  (match !focused_highlight_id with
   | Some id when id = highlight_id -> focused_highlight_id := None
   | _ -> ());
  !ensure_notes_visible_ref ();
  refresh_page_highlights ();
  render_underlines_only ();
  !refresh_notes_ref ()

(** 删除一条笔记并刷新笔记栏和阅读区下划线 *)
let delete_note_by_id (note_id : int) =
  (match !db_ref with
   | Some db -> (try Db.delete_note db note_id with _ -> ())
   | None -> ());
  Hashtbl.remove collapsed_note_ids note_id;
  if !editing_note_id = Some note_id then begin
    (try Tsdl.Sdl.stop_text_input () with _ -> ());
    editing_note_id := None;
    Note_editor.clear_active_editor ()
  end;
  if !new_note_editing_id = Some note_id then new_note_editing_id := None;
  (match !note_edit_draft with
   | Some (id, _, _, _) when id = note_id -> note_edit_draft := None
   | _ -> ());
  (match !focused_note_id with
   | Some id when id = note_id -> focused_note_id := None
   | _ -> ());
  !ensure_notes_visible_ref ();
  refresh_page_notes ();
  render_underlines_only ();
  !refresh_notes_ref ()

(** 把选中范围保存为高亮；保存后高亮仍留在页面上 *)
let add_highlight_range ?(color = default_highlight_color)
    ?(style = "highlight") (ch : int) (s : int) (e : int) =
  match !db_ref with
  | Some db when current_book_id () <> "" ->
      let text = selected_text ch s e in
      if text <> "" then begin
        (try
           ignore (Db.add_highlight ~chapter_index:ch ~style db
                     (current_book_id ()) (current_page_1 ())
                     s e text color)
         with exn ->
           Printf.eprintf "[Highlight] add failed: %s\n%!"
             (Printexc.to_string exn));
        !ensure_notes_visible_ref ();
        refresh_page_highlights ();
        render_underlines_only ();
        !refresh_notes_ref ()
      end
  | _ -> ()

(** 为选区新建空白笔记并立即进入编辑；已有高亮时关联到该高亮，
    未高亮时不自动创建高亮。 *)
let create_blank_note_for_range (ch : int) (s : int) (e : int)
    (highlight_opt : Db.highlight option) =
  match !db_ref with
  | Some db when current_book_id () <> "" ->
      let book_id = current_book_id () in
      reset_selection ();
      let highlight_id =
        match highlight_opt with
        | Some h -> Some h.Db.h_id
        | None -> None
      in
      let nid =
        try
          Db.add_note ~chapter_index:ch ~char_offset:s ~char_end_offset:e
            db book_id (current_page_1 ()) highlight_id ""
        with exn ->
          Printf.eprintf "[Notes] add failed: %s\n%!"
            (Printexc.to_string exn);
          -1
      in
      if nid >= 0 then begin
        Hashtbl.remove collapsed_note_ids nid;
        refresh_page_notes ();
        render_underlines_only ();
        editing_note_id := Some nid;
        new_note_editing_id := Some nid;
        note_edit_draft := None;
        focused_note_id := Some nid;
        focused_highlight_id := None;
        scroll_to_focused_ref := true;
        !ensure_notes_visible_ref ();
        !refresh_notes_ref ()
      end
  | _ -> ()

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
let set_theme_now (theme : [ `Light | `Dark | `Paper | `Ocean | `Forest | `Custom ]) =
  match !kernel_ref with
  | None -> ()
  | Some kernel ->
      let open Bogue in
      Kernel.set_theme kernel theme;
      let theme = current_theme_mode () in
      Palette.apply theme;
      reset_selection_menu ();
      (match !root_layout_ref with
       | Some root ->
           Layout.set_background root (Some (Layout.opaque_bg (chrome_bg_rgb ())));
           Palette.set_window_bg root ~theme
       | None -> ());
      (match !db_ref with
       | Some db ->
           Db.save_setting db "theme"
             (match theme with
              | `Light -> "light"
              | `Dark -> "dark"
              | `Paper -> "paper"
              | `Ocean -> "ocean"
              | `Forest -> "forest"
              | `Custom -> "custom");
           if theme = `Custom then
             Db.save_setting db "custom_selected"
               (match Styles.get_active_custom_id () with
                | Some id -> string_of_int id
                | None -> "")
       | None -> ());
      !do_refresh_menubar ();
      !do_refresh_toolbar ();
      (try !refresh_tabs_bar_ref () with _ -> ());
      !apply_chrome_theme_ref ();
      refresh_toc ();
      render_cur ();
      refresh_statusbar ();
      !refresh_notes_ref ();
      apply_titlebar_theme ();
      !relayout_ref ();
      Gui_plugin_registry.dispatch_theme_change Gui_plugin_registry.default theme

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
(** 把 SDL surface 转为 24 位 RGB 并保存为 BMP，供系统打印使用 *)
let save_surface_bmp (surface : Tsdl.Sdl.surface) (path : string) : bool =
  match Tsdl.Sdl.convert_surface_format surface Tsdl.Sdl.Pixel.format_rgb24 with
  | Ok conv ->
      let ok =
        match Tsdl.Sdl.save_bmp conv path with
        | Ok () -> true
        | Error _ -> false
      in
      Tsdl.Sdl.free_surface conv;
      ok
  | Error _ -> false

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
  let open Bogue in
  (* 默认书本内容区按 A4 纸高宽比（297:210）设置：560×792 精确满足 297/210 *)
  let default_reader_w = 560 in
  let default_reader_h =
    int_of_float (float default_reader_w *. 297. /. 210. +. 0.5)
  in
  (* 视图菜单切换目录栏/笔记栏显示：具体实现在 apply_window_layout 之后绑定 *)
  (* ── 菜单回调 ── *)
  let commands =
    Window_commands.make ~kernel ~state
      ~h_current_book_id:current_book_id
      ~h_do_full_layout:(fun () -> do_full_layout ~book_changed:true ())
      ~h_make_book_handle:make_book_handle
      ~h_refresh_page_highlights:refresh_page_highlights
      ~h_refresh_page_notes:refresh_page_notes
      ~h_save_surface_bmp:save_surface_bmp
      ~h_set_theme_now:set_theme_now
  in
  let menu = Menubar.build_menubar commands.menu_cbs in
  menubar_ref := Some menu;
  topbar_ref := Some menu;

  (* ── 第二行：工具栏（Windows 风格，控件紧凑左对齐；宽度足够单行，否则两行） ── *)
  let toolbar =
    Menubar.build_top_toolbar ~theme:(current_theme_mode ())
      ~available_width:!toolbar_width_ref
      ~plugin_buttons:(commands.plugin_toolbar_items ()) () in
  toolbar_room_ref := Some toolbar;
  let toolbar_bar = Layout.flat ~name:"toolbar_row" ~margins:2 ~align:Draw.Min
      ~background:(Layout.opaque_bg (chrome_bg_rgb ()))
      [toolbar] in
  (* 先禁用拉伸再设宽度，否则 flat 会按比例把工具栏控件拉宽；
     外层 toolbar_bar 也是 flat，创建时会重置子房间的 resize，故再禁用一次 *)
  Layout.disable_resize toolbar;
  Layout.disable_resize toolbar_bar;
  Layout.set_width toolbar_bar 1200;
  let toolbar_bar_extra_h =
    max 0 (Layout.height toolbar_bar - Layout.height toolbar)
  in
  let toolbar_height_ref = ref (Layout.height toolbar_bar) in
  let rebuild_toolbar_for_width available_width =
    match !toolbar_room_ref with
    | Some old_toolbar ->
        let new_toolbar =
          Menubar.build_top_toolbar ~theme:(current_theme_mode ())
            ~available_width ~plugin_buttons:(commands.plugin_toolbar_items ()) ()
        in
        let _ = Layout.replace_room ~by:new_toolbar old_toolbar in
        toolbar_room_ref := Some new_toolbar;
        toolbar_height_ref := Layout.height new_toolbar + toolbar_bar_extra_h
    | None -> ()
  in
  toolbar_refresh_for_width_ref := rebuild_toolbar_for_width;

  (* ── 菜单栏与工具栏之间的 1px 分隔线 ── *)
  let menu_line_widget =
    Widget.box ~w:1200 ~h:1
      ~style:(Style.of_bg (Style.opaque_bg (chrome_line_rgb ()))) () in
  let menu_toolbar_line =
    Layout.resident ~name:"menu_toolbar_line" ~w:1200 ~h:1 menu_line_widget
  in

  (* ── 标签拖动重排 / 拖出新窗口（标签栏控制器初始化） ── *)
  Tabs_controller.set_host {
    h_close_tab = commands.close_tab;
    h_open_book_from_path = (fun ~tab_id path -> commands.open_book_from_path ~tab_id path);
    h_open_path_in_new_tab = commands.open_path_in_new_tab;
    h_spawn_new_window = (fun ~path ~window_pos () -> commands.spawn_new_window ~path ~window_pos ());
    h_switch_tab_to = commands.switch_tab_to;
    h_save_current_anchor = save_current_anchor;
    h_save_pdf_view_state = save_pdf_view_state;
  };
  Tabs_controller.init_tabs_bar ~width:1200;
  (* ── 第三行：左栏目录 | 阅读区 | 右栏笔记 ──
     两侧栏始终创建并放入正文行，运行中可通过「视图」菜单显示/隐藏；
     隐藏时由 apply_window_layout 设置 show=false 并把宽度计为 0。 *)
  let left_toc =
    left_panel_width_ref := state.left_width + 10;
    let toc = build_left_panel () in
    Layout.set_width toc (state.left_width + 10);
    Layout.disable_resize toc;
    toc_room := Some toc;
    toc_layout_ref := Some toc;
    toc
  in
  let right_notes =
    notes_width_ref := state.right_width;
    let panel = build_notes_panel () in
    notes_room := Some panel;
    panel
  in
  (* 左侧分隔线加宽为可拖动的手柄，用来调整目录栏宽度 *)
  let splitter_w = 5 in
  let splitter_widget =
    Widget.box ~w:splitter_w ~h:560
      ~style:(Style.of_bg (Style.opaque_bg (220, 220, 220))) () in
  let canvas =
    Engine.create_canvas ~width:default_reader_w ~height:default_reader_h ()
  in
  engine_canvas := Some canvas;
  let reader_area = Layout.resident ~name:"reader" (Engine.widget canvas) in
  reader_room := Some reader_area;

  (* ── 阅读区划词：按下/拖动/松开 ── *)
  Reader_events.install canvas;
  let sep1 = Layout.resident ~name:"left_splitter" splitter_widget in
  let rsplitter_widget =
    Widget.box ~w:splitter_w ~h:560
      ~style:(Style.of_bg (Style.opaque_bg (splitter_base_rgb ()))) () in
  let sep2 = Layout.resident ~name:"right_splitter" rsplitter_widget in
  (* 记录正文行的横向部件及顺序，窗口缩放时按标签重新计算宽度和位置 *)
  let body_parts : (string * Layout.t) list =
    [("left", left_toc); ("handle", sep1); ("reader", reader_area);
     ("rhandle", sep2); ("right", right_notes)]
  in
  let body_row = Layout.flat ~name:"body_row" ~sep:0
      (List.map snd body_parts) in
  let body_tags = List.map fst body_parts in
  Layout.set_width body_row 1200;
  (* 正文区部件由 apply_window_layout 手动定位，关闭 Bogue 的比例缩放，
     避免每次窗口事件先按失效比例缩放一遍再被覆盖。 *)
  List.iter (fun (_, room) -> Layout.disable_resize room) body_parts;

  (* ── 第四行：状态栏，铺满宽度 ──
     不再用单行 Label（长书名会被右边缘裁掉），改用阅读引擎排版：
     按状态栏宽度逐字换行，行数变化时状态栏高度跟着变。 *)
  let status_font =
    try Engine.open_font ~size:14 (reader_font_path ())
    with _ -> Engine.open_font ~size:14 Engine.default_font_path in
  status_font_ref := Some status_font;
  let status_canvas =
    Engine.create_canvas ~width:1200 ~height:!status_height_ref () in
  status_canvas_ref := Some status_canvas;
  let status_widget = Engine.widget status_canvas in
  let status_label_room =
    Layout.resident ~w:1200 ~h:!status_height_ref status_widget in
  Layout.disable_resize status_label_room;
  let statusbar = Layout.flat ~name:"statusbar" ~sep:0 [status_label_room] in
  statusbar_room := Some statusbar;

  (* ── 自绘标题栏（Windows 统一使用，跟随主题颜色）── *)
  let custom_titlebar = use_custom_titlebar () in
  let titlebar_h = if custom_titlebar then Title_bar.height else 0 in
  custom_titlebar_active_ref := custom_titlebar;
  titlebar_obj_ref := None;
  titlebar_room_ref := None;
  let titlebar_room_opt =
    if custom_titlebar then begin
      let (bg, fg) = titlebar_colors_for_theme () in
      let on_minimize () =
        match !titlebar_room_ref with
        | Some r ->
            (match Layout.window_opt r with
             | Some win -> Tsdl.Sdl.minimize_window win
             | None -> ())
        | None -> ()
      in
      let on_toggle_max () =
        match !titlebar_room_ref with
        | Some r ->
            (match Layout.window_opt r with
             | Some win ->
                 let flags = Tsdl.Sdl.get_window_flags win in
                 if Tsdl.Sdl.Window.test flags Tsdl.Sdl.Window.maximized then
                   Tsdl.Sdl.restore_window win
                 else
                   Tsdl.Sdl.maximize_window win
             | None -> ())
        | None -> ()
      in
      let on_close () =
        !save_ui_state_ref ();
        (try save_current_anchor () with _ -> ());
        match !root_layout_ref with
        | Some l -> Layout.push_close l
        | None -> ()
      in
      let tb =
        Title_bar.create ~icon_path:(find_titlebar_icon_path ())
          ~font_path:Engine.default_font_path
          ~title:"Learning A Book" ~bg ~fg
          ~on_minimize ~on_toggle_max ~on_close
      in
      let room =
        Layout.resident ~name:"titlebar" ~w:580 ~h:Title_bar.height
          (Title_bar.widget tb)
      in
      Layout.disable_resize room;
      titlebar_obj_ref := Some tb;
      titlebar_room_ref := Some room;
      Title_bar.attach_room tb room;
      Some room
    end else None
  in

  (* ── 根布局 ── *)
  let layout = Layout.tower ~name:"Learning A Book" ~sep:0 ~margins:0
      ((match titlebar_room_opt with Some r -> [r] | None -> [])
       @ [menu;
          get_tabs_bar ();
          menu_toolbar_line;
          toolbar_bar;
          body_row;
          statusbar]) in
  (* 根布局背景决定工具栏/正文之间留白和窗口边缘的颜色，跟随主题 *)
  Layout.set_background layout (Some (Layout.opaque_bg (chrome_bg_rgb ())));
  (* 全屏软件亮度遮罩放在独立的最上层；禁用焦点，不拦截任何鼠标事件 *)
  (try
     let screen =
       Popup.add_screen ~color:(Draw.set_alpha 0 Draw.black) layout
     in
     Layout.set_enabled screen false;
     brightness_screen_ref := Some screen;
     brightness_screen_widget_ref := Some (Layout.widget screen);
     apply_brightness ();
     Sync.push (fun () -> ensure_brightness_on_top ())
   with _ -> ());

  (* ── 窗口缩放 ──
     Bogue 的 tower/flat 按初始比例缩放子房间，多级嵌套时比例会失效
     （菜单栏、工具栏、正文行都会停在初始尺寸）。这里不再依赖它：
     记录各固定行的高度，窗口尺寸变化时按实际像素重新计算每一行、
     正文区内每个部件的尺寸和位置。 *)
  let menu_h = Layout.height menu in
  let menu_toolbar_line_h = Layout.height menu_toolbar_line in
  let margin = Theme.room_margin in
  (* 默认窗口尺寸：使阅读区（书本内容区）精确为 default_reader_w × default_reader_h *)
  let status_h_default =
    max Styles.statusbar_height
      (status_max_lines * status_font.Engine.line_skip + 4)
  in
  let fixed_side_w =
    (if state.left_visible then state.left_width + 10 + splitter_w else 0)
    + (if state.right_visible then state.right_width + splitter_w else 0)
  in
  let default_w = default_reader_w + fixed_side_w + 2 * margin in
  let toolbar_extra_h =
    if state.toolbar_visible then menu_toolbar_line_h + !toolbar_height_ref else 0
  in
  let status_extra_h =
    if state.statusbar_visible then status_h_default else 0
  in
  let tabs_h_default = if state.tabs_visible then !tabs_bar_h_ref else 0 in
  let default_h =
    let menu_default_h = if state.menu_visible then menu_h else 0 in
    titlebar_h + default_reader_h + menu_default_h + tabs_h_default
    + toolbar_extra_h + status_extra_h + 2 * margin
  in
  Layout.set_size ~keep_resize:true layout ~w:default_w ~h:default_h;
  Window_view_controller.init ~state ~layout ~reader_area ~body_row ~body_parts ~body_tags
    ~menu ~menu_toolbar_line ~toolbar_bar ~statusbar ~status_label_room
    ~menu_line_widget ~splitter_widget ~rsplitter_widget
    ~rebuild_toolbar_for_width ~splitter_w ~margin ~titlebar_h ~menu_h
    ~menu_toolbar_line_h ~toolbar_height_ref;
  root_layout_ref := Some layout;
  layout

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
    (kernel : Kernel.t) (db : Db.t) (_ui_font : string option) : unit =
  let open Bogue in
  (* 确保 Windows 中文输入法弹出候选词窗口 *)
  ignore (Tsdl.Sdl.set_hint "SDL_IME_SHOW_UI" "1");
  ignore (Tsdl.Sdl.set_hint "SDL_IME_INTERNAL_EDITING" "1");
  kernel_ref := Some kernel;
  db_ref := Some db;
  initial_window_pos_ref := initial_window_pos;
  reader_tabs_ref := [];
  active_tab_id_ref := -1;
  next_tab_id_ref := 1;
  zen_mode_ref := false;
  zen_titlebar_hidden_ref := false;
  (* 读取上次保存的工具栏排版参数（字号/边距/字间距），再设置回调 *)
  load_layout_params db;
  load_custom_theme_colors db;
  (* 若当前主题为自定义但已没有可用的自定义主题，则回退到亮色 *)
  if current_theme_mode () = `Custom && Styles.get_active_custom_id () = None then begin
    Kernel.set_theme kernel `Light;
    Db.save_setting db "theme" "light"
  end;
  Menubar.params_changed_cb := schedule_params_apply;
  Menubar.params_commit_cb := flush_params_apply;
  Menubar.brightness_changed_cb := (fun v ->
    apply_brightness ();
    match !db_ref with
    | Some db ->
        (try Db.save_setting db "brightness" (string_of_int v) with _ -> ())
    | None -> ());
  (* 让 Bogue 内置控件（菜单/标签/输入框/按钮）先使用当前主题的颜色，
     再构建界面；之后切换主题时会重新应用并重建相关控件。 *)
  Palette.apply (current_theme_mode ());
  (* Bogue UI 字体使用系统字体（跨平台可靠），assets/fonts/ 内置字体仅供阅读区使用 *)
  Theme.set_label_font Engine.default_font_path;
  Theme.set_text_font Engine.default_font_path;
  (* 阅读区字体使用持久化的选择（或回退到默认字体） *)
  let font_path = reader_font_path () in
  (try engine_font := Some (Engine.open_font ~size:!Menubar.font_size_ref font_path)
   with _ ->
     engine_font := Some (Engine.open_font ~size:!Menubar.font_size_ref Engine.default_font_path));
  (* 自动打开上次文件 —— 在 build_layout 之前，确保目录栏能获取到章节数据。
     加密 PDF 延后到主界面就绪后弹出密码框（不破坏启动布局）。
     新窗口（--new-window）不自动打开上次文件；命令行/“在新窗口中打开”
     传入的路径作为该窗口的初始书籍。 *)
  let secondary_window = new_window || initial_file <> None in
  secondary_window_ref := secondary_window;
  let startup_path =
    match initial_file with
    | Some raw ->
        let path = normalize_path raw in
        if Sys.file_exists path && not (Sys.is_directory path)
           && Book_format.looks_like_supported path
        then Some path
        else None
    | None ->
        if new_window then None
        else
          (match Db.load_setting db "last_file" with
           | Some raw_path ->
               let path = normalize_path raw_path in
               if Sys.file_exists path then Some path else None
           | None -> None)
  in
  let startup_tabs =
    if secondary_window then
      match startup_path with Some p -> ([p], 0) | None -> ([], 0)
    else
      match load_saved_open_tabs db with
      | Some (paths, active) -> (paths, active)
      | None ->
          (match startup_path with Some p -> ([p], 0) | None -> ([], 0))
  in
  let startup_password_path = ref None in
  let has_book =
    match startup_tabs with
    | [], _ -> false
    | paths, startup_active ->
        let active_idx =
          max 0 (min startup_active (List.length paths - 1))
        in
        let active_path = normalize_path (List.nth paths active_idx) in
        List.iteri (fun i path ->
            let p = normalize_path path in
            ignore (create_tab_record ~activate:(i = active_idx)
                      ~title:(Filename.basename p) p)
          ) paths;
        let is_pdf =
          String.lowercase_ascii (Filename.extension active_path) = ".pdf"
        in
        let needs_password =
          is_pdf &&
          match Kernel.request kernel "Reader"
                  ("probe_open::" ^ hex_encode_string (normalize_path active_path)) with
          | Some "password" -> true
          | _ -> false
        in
        if needs_password then begin
          startup_password_path := Some active_path;
          false
        end else begin
          if is_pdf then Hashtbl.replace pdf_verified_session active_path ();
          let book = make_book_handle active_path in
          Kernel.open_book kernel book;
          reset_selection ();
          notes_scroll_ref := 0;
          (try remember_recent_file db active_path with _ -> ());
          (try
             Db.save_setting db "last_file" active_path;
             Db.save_setting db "last_dir" (Filename.dirname active_path)
           with _ -> ());
          let title =
            match (Kernel.get_ctx kernel).Plugin_intf.current_book with
            | Some b when String.trim b.Plugin_intf.title <> "" ->
                b.Plugin_intf.title
            | _ -> Filename.basename active_path
          in
          (match tab_by_id !active_tab_id_ref with
           | Some t -> t.tab_title <- title
           | None -> ());
          true
        end
  in
  (* 提前创建 canvas 并排版，确保 build_toc 拿到正确的章节页码 *)
  let tmp_canvas = Engine.create_canvas ~width:800 ~height:560 () in
  engine_canvas := Some tmp_canvas;
  (* 临时画布只用于提前构建目录/章节缓存，不能改写已保存的精确阅读位置 *)
  if has_book then do_full_layout ~save_anchor:false ();
  let state = {
    mode = Reading;
    menu_visible = load_bool_setting db "view_menu_visible" true;
    tabs_visible = load_bool_setting db "view_tabs_visible" true;
    left_visible = load_bool_setting db "view_toc_visible" false;
    right_visible = load_bool_setting db "view_notes_visible" false;
    toolbar_visible =
      load_bool_setting db "view_toolbar_visible" false || !fixed_mode_ref;
    statusbar_visible = load_bool_setting db "view_statusbar_visible" false;
    fullscreen = false;
    left_width =
      load_int_setting db "sidebar_left_width" 200
        Styles.min_sidebar_width Styles.max_sidebar_width;
    right_width =
      load_int_setting db "sidebar_right_width" Styles.default_rightbar_width
        Styles.min_sidebar_width Styles.max_sidebar_width;
  } in
  ui_state_ready_ref := false;
  let layout = build_layout kernel state in
  (try save_open_tabs_state () with _ -> ());
  let text_editing_active () =
    !editing_note_id <> None || !new_note_editing_id <> None
    || Input_field.any_active () || Note_editor.any_active ()
  in
  let shortcuts = Main.shortcuts_empty () in
  let shortcuts = Main.shortcuts_add shortcuts Tsdl.Sdl.K.left (fun _ ->
      if not (text_editing_active ()) then go_page (-1)) in
  let shortcuts = Main.shortcuts_add shortcuts Tsdl.Sdl.K.right (fun _ ->
      if not (text_editing_active ()) then go_page 1) in
  let shortcuts = Main.shortcuts_add shortcuts Tsdl.Sdl.K.pageup (fun _ ->
      if not (text_editing_active ()) then go_chapter (-1)) in
  let shortcuts = Main.shortcuts_add shortcuts Tsdl.Sdl.K.pagedown (fun _ ->
      if not (text_editing_active ()) then go_chapter 1) in
  let shortcuts = Main.shortcuts_add shortcuts Tsdl.Sdl.K.h (fun _ ->
      if not (text_editing_active ()) && !fixed_mode_ref then
        pdf_view_action "hand") in
  let shortcuts = Main.shortcuts_add shortcuts Tsdl.Sdl.K.v (fun _ ->
      if not (text_editing_active ()) && !fixed_mode_ref then
        pdf_view_action "select") in
  let shortcuts = Main.shortcuts_add shortcuts Tsdl.Sdl.K.b (fun _ ->
      if not (text_editing_active ()) && !fixed_mode_ref then
        pdf_view_action "toggle_region") in
  let shortcuts = Main.shortcuts_add shortcuts Tsdl.Sdl.K.p (fun _ ->
      if not (text_editing_active ()) && !fixed_mode_ref then
        pdf_view_action "toggle_ink") in
  let shortcuts = Main.shortcuts_add shortcuts Tsdl.Sdl.K.a (fun _ ->
      if not (text_editing_active ()) && !fixed_mode_ref then
        pdf_view_action "toggle_arrow") in
  let shortcuts = Main.shortcuts_add shortcuts Tsdl.Sdl.K.u (fun _ ->
      if not (text_editing_active ()) && !fixed_mode_ref then
        pdf_view_action "toggle_rect") in
  let shortcuts = Main.shortcuts_add shortcuts Tsdl.Sdl.K.s (fun _ ->
      if not (text_editing_active ()) && !fixed_mode_ref then
        pdf_view_action "toggle_stamp") in
  let shortcuts = Main.shortcuts_add shortcuts Tsdl.Sdl.K.delete (fun _ ->
      if not (text_editing_active ()) && !fixed_mode_ref then
        match !selected_drawing_id_ref with
        | Some id -> delete_drawing_annotation id
        | None -> ()) in
  let shortcuts = Main.shortcuts_add shortcuts Tsdl.Sdl.K.r (fun _ ->
      if not (text_editing_active ()) && !fixed_mode_ref then
        pdf_view_action "rotate") in
  let shortcuts = Main.shortcuts_add shortcuts Tsdl.Sdl.K.c (fun _ ->
      if not (text_editing_active ()) && !fixed_mode_ref && !pdf_mode_ref then
        pdf_view_action "toggle_continuous") in
  let shortcuts = Main.shortcuts_add_ctrl shortcuts Tsdl.Sdl.K.f (fun _ ->
      if not (text_editing_active ()) then open_search ()) in
  let shortcuts = Main.shortcuts_add_ctrl shortcuts Tsdl.Sdl.K.p (fun _ ->
      if not (text_editing_active ()) then !print_pages_ref ()) in
  let shortcuts = Main.shortcuts_add_ctrl shortcuts Tsdl.Sdl.K.t (fun _ ->
      if not (text_editing_active ()) then !new_tab_dialog_ref ()) in
  let shortcuts = Main.shortcuts_add_ctrl shortcuts Tsdl.Sdl.K.d (fun _ ->
      if not (text_editing_active ()) then toggle_bookmark_current_page ()) in
  let shortcuts = Main.shortcuts_add shortcuts Tsdl.Sdl.K.f3 (fun _ ->
      if not (Note_editor.any_active ()) then search_next ()) in
  let shortcuts = Main.shortcuts_add shortcuts ~keymod:Tsdl.Sdl.Kmod.shift
      Tsdl.Sdl.K.f3 (fun _ ->
      if not (Note_editor.any_active ()) then search_prev ()) in
  let shortcuts = Main.shortcuts_add shortcuts Tsdl.Sdl.K.home (fun _ ->
      if not (text_editing_active ()) && !fixed_mode_ref then go_page_abs 1) in
  let shortcuts = Main.shortcuts_add shortcuts Tsdl.Sdl.K.kend (fun _ ->
      if not (text_editing_active ()) && !fixed_mode_ref then
        go_page_abs (List.length !engine_pages)) in
  let shortcuts = Main.shortcuts_add_ctrl shortcuts Tsdl.Sdl.K.equals (fun _ ->
      if not (text_editing_active ()) && !fixed_mode_ref then
        pdf_view_action "zoom_in") in
  let shortcuts = Main.shortcuts_add_ctrl shortcuts Tsdl.Sdl.K.plus (fun _ ->
      if not (text_editing_active ()) && !fixed_mode_ref then
        pdf_view_action "zoom_in") in
  let shortcuts = Main.shortcuts_add_ctrl shortcuts Tsdl.Sdl.K.kp_plus (fun _ ->
      if not (text_editing_active ()) && !fixed_mode_ref then
        pdf_view_action "zoom_in") in
  let shortcuts = Main.shortcuts_add_ctrl shortcuts Tsdl.Sdl.K.minus (fun _ ->
      if not (text_editing_active ()) && !fixed_mode_ref then
        pdf_view_action "zoom_out") in
  let shortcuts = Main.shortcuts_add_ctrl shortcuts Tsdl.Sdl.K.kp_minus (fun _ ->
      if not (text_editing_active ()) && !fixed_mode_ref then
        pdf_view_action "zoom_out") in
  let shortcuts = Main.shortcuts_add_ctrl shortcuts Tsdl.Sdl.K.k0 (fun _ ->
      if not (text_editing_active ()) && !fixed_mode_ref then
        pdf_view_action "fit_page") in
  let shortcuts = Main.shortcuts_add shortcuts Tsdl.Sdl.K.f5 (fun _ ->
      !toggle_tabs_ref ()) in
  let shortcuts = Main.shortcuts_add shortcuts Tsdl.Sdl.K.f6 (fun _ ->
      !toggle_toolbar_ref ()) in
  let shortcuts = Main.shortcuts_add shortcuts Tsdl.Sdl.K.f7 (fun _ ->
      !toggle_statusbar_ref ()) in
  let shortcuts = Main.shortcuts_add shortcuts Tsdl.Sdl.K.f8 (fun _ ->
      !toggle_sidebar_ref `Left) in
  let shortcuts = Main.shortcuts_add shortcuts Tsdl.Sdl.K.f9 (fun _ ->
      !toggle_sidebar_ref `Right) in
  let shortcuts = Main.shortcuts_add shortcuts Tsdl.Sdl.K.f10 (fun _ ->
      !toggle_menubar_ref ()) in
  let shortcuts = Main.shortcuts_add shortcuts Tsdl.Sdl.K.f11 (fun _ ->
      !toggle_fullscreen_ref ()) in
  let shortcuts = Main.shortcuts_add shortcuts Tsdl.Sdl.K.f12 (fun _ ->
      !toggle_zen_ref ()) in
  let snapshot_path () =
    match Sys.getenv_opt "EBOOK_SNAPSHOT_FILE" with
    | Some p -> p
    | None -> Filename.concat (Engine.get_data_dir ()) "snapshot.png" in
  let shortcuts = Main.shortcuts_add_ctrl shortcuts Tsdl.Sdl.K.f12 (fun _ ->
      save_window_snapshot layout (snapshot_path ())) in
  let shortcuts = Main.shortcuts_add shortcuts Tsdl.Sdl.K.escape (fun _ ->
      close_selection_menu ();
      close_modal ();
      if !search_active_ref && not (Note_editor.any_active ()) then
        close_search ()) in
  let board = Main.of_layout ~shortcuts layout in
  if has_book then begin
    render_cur ();
    refresh_statusbar ();
    refresh_toc ()
  end;
  (* 笔记栏按实际正文高度重建一次；此时窗口布局已经套用 *)
  (match !db_ref, (Kernel.get_ctx kernel).Plugin_intf.current_book with
   | Some d, Some b -> (try Db.upsert_book d b with _ -> ())
   | _ -> ());
  !refresh_notes_ref ();
  (* 无人值守/锁屏时按固定间隔把整个布局渲染到文件（EBOOK_SNAPSHOT_MS），
     或随时按 F12 手动截一张（EBOOK_SNAPSHOT_FILE 指定路径）。 *)
  let snapshot_file = Sys.getenv_opt "EBOOK_SNAPSHOT_FILE" in
  let snapshot_ms =
    match Sys.getenv_opt "EBOOK_SNAPSHOT_MS" with
    | Some s -> (match int_of_string_opt s with Some n -> n | None -> 0)
    | None -> 0 in
  (match snapshot_file, snapshot_ms with
   | Some path, ms when ms > 0 ->
       let rec loop () =
         ignore (Timeout.add ms (fun () ->
           save_window_snapshot layout path;
           loop ()))
       in
       loop ()
   | _ -> ());
  (* 窗口创建后设置任务栏/标题栏图标，并启用自绘标题栏/主题色 *)
  let titlebar_init_done = ref false in
  let ensure_titlebar_init () =
    if (not !titlebar_init_done)
       && ((not !custom_titlebar_active_ref) || titlebar_window_ready ())
    then begin
      let custom_ok =
        if !custom_titlebar_active_ref then
          enable_custom_titlebar Title_bar.height Title_bar.button_width
        else true
      in
      if custom_ok then begin
        titlebar_init_done := true;
        apply_titlebar_theme ();
        !restore_window_state_ref ();
        if !custom_titlebar_active_ref then begin
          !relayout_ref ();
          (match !engine_canvas with
           | Some c -> Widget.update (Engine.widget c)
           | None -> ())
        end
      end
    end
  in
  Sync.push (fun () ->
    set_window_icon layout;
    Palette.set_window_bg layout ~theme:(current_theme_mode ());
    left_align_menu_labels ();
    ensure_titlebar_init ());
  (* 拖放文件打开：轮询 SDL_DROPFILE 事件中记录的路径 *)
  Sync.push (fun () ->
    ignore (init_drop_watch ());
    let rec drop_loop () =
      ignore (Timeout.add 150 (fun () ->
        let dropped = poll_drop_file () in
        if dropped <> "" then begin
          let path = normalize_path dropped in
          (try
             if Sys.file_exists path && not (Sys.is_directory path)
                && Book_format.looks_like_supported path then
               match !open_in_new_tab_ref with
               | Some open_path -> open_path path
               | None -> ()
           with _ -> ())
        end;
        drop_loop ()))
    in
    drop_loop ());
  (* 跨窗口标签合并：发布本窗口标签栏区域并轮询发往本窗口的合并请求 *)
  Sync.push (fun () ->
    let rec presence_loop () =
      ignore (Timeout.add 150 (fun () ->
        (try !window_presence_poll_ref () with _ -> ());
        presence_loop ()))
    in
    presence_loop ());
  (* 加密 PDF 的启动密码框放在窗口恢复之后再弹出，保证弹窗居中且尺寸正确 *)
  (match !startup_password_path with
   | Some path ->
       Sync.push (fun () ->
         match !open_book_from_path_ref with
         | Some open_path -> open_path path
         | None -> ())
   | None -> ());
  Main.run ~before_display:(fun () -> ensure_brightness_on_top ())
    ~after_display:(fun () ->
      ensure_titlebar_init ();
      Note_editor.refresh_active_text_input_rect ();
      Input_field.refresh_active_text_input_rect ()) board;
  (try save_open_tabs_state () with _ -> ());
  (try Sys.remove (window_presence_file_for (Unix.getpid ())) with _ -> ());
  (try Sys.remove (window_merge_request_file_for (Unix.getpid ())) with _ -> ());
  !save_ui_state_ref ();
  (try save_current_anchor () with _ -> ());
  Gui_plugin_registry.shutdown Gui_plugin_registry.default;
  Kernel.shutdown kernel
