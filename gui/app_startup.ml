(** 应用启动与主循环：主题/字体初始化、启动标签与加密 PDF 处理、界面构建、快捷键、标题栏/拖放/跨窗口轮询、主循环与退出清理。 *)

open Runtime_state
open Path_utils
open Fixed_layout
open Ui_theme
open Ui_theme_files
open App_chrome
open App_layout_runtime
open Document_session
open Selection_model
open Fixed_page_render
open Status_navigation
open Left_panel
open Tabs_model
open Recent_files
open Page_anchor

let run ?(initial_file : string option = None) ?(new_window = false)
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
  let layout = Layout_builder.build ~kernel ~state in
  (try save_open_tabs_state () with _ -> ());
  let shortcuts = App_shortcuts.build ~layout in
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
