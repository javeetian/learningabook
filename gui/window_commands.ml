(** 窗口命令：打开书籍/标签切换/关闭标签/保存打印/新建窗口/菜单回调与 GUI 插件上下文初始化。 *)

open Runtime_state
open Path_utils
open Fixed_layout
open Status_navigation
open Ui_theme
open Annotation_model
open Fixed_page_render
open Selection_model
open Selection_menu
open Page_anchor
open Recent_files
open Left_panel
open Tabs_model
open Pdf_view_ops
open Pdf_password_dialog
open Ui_dialogs
open Font_dialog
open Theme_dialog
open Translate_ui
open Proxy_settings_dialog
open Export_ui
open Bogue

external print_bitmap_pages : int -> int -> (int -> string) -> string -> int = "caml_print_pages_with"

type toolbar_sig_item = string * string * bool

type api = {
  menu_cbs : Menubar.menu_callbacks;
  plugin_toolbar_items : unit -> (string * bool * (unit -> unit)) list;
  open_book_from_path : tab_id:int option -> string -> unit;
  open_path_in_new_tab : string -> unit;
  switch_tab_to : int -> unit;
  close_tab : int -> unit;
  spawn_new_window : path:string option -> window_pos:(int * int) option -> unit -> bool;
}

let make ~(kernel : Kernel.t) ~(state : window_state)
    ~(h_current_book_id : unit -> string)
    ~(h_do_full_layout : unit -> unit)
    ~(h_make_book_handle : string -> Plugin_intf.book_handle)
    ~(h_refresh_page_highlights : unit -> unit)
    ~(h_refresh_page_notes : unit -> unit)
    ~(h_save_surface_bmp : Tsdl.Sdl.surface -> string -> bool)
    ~(h_set_theme_now : [ `Light | `Dark | `Paper | `Ocean | `Forest | `Custom ] -> unit) =
  let get_last_dir () =
    match !db_ref with
    | Some db -> (match Db.load_setting db "last_dir" with
        | Some d ->
            let d = normalize_path d in
            if Sys.file_exists d && Sys.is_directory d then d
            else (try Sys.getenv "HOME" with Not_found -> "/")
        | _ -> (try Sys.getenv "HOME" with Not_found -> "/"))
    | None -> (try Sys.getenv "HOME" with Not_found -> "/")
  in
  let refresh_tab_after_open
      ?(tab_id : int option = None) (path : string) =
    let path = normalize_path path in
    let title =
      match (Kernel.get_ctx kernel).Plugin_intf.current_book with
      | Some b when String.trim b.Plugin_intf.title <> "" -> b.Plugin_intf.title
      | _ -> Filename.basename path
    in
    (match tab_id with
     | Some id ->
         (match tab_by_id id with
          | Some t ->
              t.tab_path <- path;
              t.tab_title <- title;
              active_tab_id_ref := id
          | None ->
              ignore (create_tab_record ~activate:true ~title path))
     | None ->
         (match tab_by_id !active_tab_id_ref with
          | Some t ->
              t.tab_path <- path;
              t.tab_title <- title
          | None ->
              ignore (create_tab_record ~activate:true ~title path)));
    !refresh_tabs_bar_ref ();
    save_open_tabs_state ()
  in
  let open_book_with_password ?(tab_id : int option = None) path password =
    let path = normalize_path path in
    let book = h_make_book_handle path in
    (match (Kernel.get_ctx kernel).Plugin_intf.current_book with
     | Some _ -> Gui_plugin_registry.dispatch_book_close Gui_plugin_registry.default
     | None -> ());
    reset_search_state ();
    left_tab_ref := Left_tab_toc;
    clear_thumbnail_state ();
    clear_fixed_links_cache ();
    if password <> "" then
      ignore (Kernel.request kernel "Reader"
                ("set_open_password:" ^ hex_encode_string password))
    else
      ignore (Kernel.request kernel "Reader" "clear_open_password");
    Kernel.open_book kernel book;
    reset_selection ();
    notes_scroll_ref := 0;
    (match !db_ref with
     | Some d ->
         Db.save_setting d "last_file" path;
         Db.save_setting d "last_dir" (Filename.dirname path)
     | None -> ());
    h_do_full_layout ();
    !ensure_pdf_toolbar_ref ();
    render_cur ();
    refresh_statusbar ();
    refresh_toc ();
    !refresh_notes_ref ();
    (match !db_ref, (Kernel.get_ctx kernel).Plugin_intf.current_book with
     | Some d, Some b ->
         (try Db.upsert_book d b with _ -> ());
         (try remember_recent_file d path with _ -> ());
         Sync.push (fun () -> try !do_refresh_menubar () with _ -> ())
     | _ -> ());
    refresh_tab_after_open ~tab_id path;
    let opened_book =
      match (Kernel.get_ctx kernel).Plugin_intf.current_book with
      | Some b -> b
      | None -> book
    in
    Gui_plugin_registry.dispatch_book_open Gui_plugin_registry.default opened_book;
    Gui_plugin_registry.dispatch_page_change Gui_plugin_registry.default
      (!engine_cur_page + 1)
  in
  let open_path_checked
      ~(on_open : string -> string -> unit) (path : string) =
    let path = normalize_path path in
    let is_pdf =
      String.lowercase_ascii (Filename.extension path) = ".pdf"
    in
    let probe pw =
      match Kernel.request kernel "Reader"
              ("probe_open:" ^ hex_encode_string pw ^ ":"
               ^ hex_encode_string path) with
      | Some s -> s
      | None -> "ok"
    in
    let prompt_password () =
      show_pdf_password_dialog ~kernel ~path ~retry:false
        ~on_ok:(fun pw ->
          Hashtbl.replace pdf_password_session path pw;
          Hashtbl.replace pdf_verified_session path ();
          on_open path pw)
    in
    if not is_pdf then on_open path ""
    else if Hashtbl.mem pdf_verified_session path then
      let pw =
        match Hashtbl.find_opt pdf_password_session path with
        | Some pw -> pw
        | None -> ""
      in
      on_open path pw
    else
      match Hashtbl.find_opt pdf_password_session path with
      | Some pw ->
          if probe pw = "ok" then begin
            Hashtbl.replace pdf_verified_session path ();
            on_open path pw
          end else begin
            Hashtbl.remove pdf_password_session path;
            prompt_password ()
          end
      | None ->
          if probe "" = "password" then prompt_password ()
          else begin
            Hashtbl.replace pdf_verified_session path ();
            on_open path ""
          end
  in
  let open_book_from_path ?(tab_id : int option = None) path =
    open_path_checked
      ~on_open:(fun path pw -> open_book_with_password ~tab_id path pw)
      path
  in
  let switch_tab_to (id : int) =
    if id <> !active_tab_id_ref then
      match tab_by_id id with
      | None -> ()
      | Some tab ->
          (try save_current_anchor () with _ -> ());
          (try save_pdf_view_state () with _ -> ());
          open_book_from_path ~tab_id:(Some id) tab.tab_path
  in
  let open_new_tab_with_password path password =
    let path = normalize_path path in
    (try save_current_anchor () with _ -> ());
    (try save_pdf_view_state () with _ -> ());
    let tab = create_tab_record ~activate:true path in
    open_book_with_password ~tab_id:(Some tab.tab_id) path password
  in
  let open_path_in_new_tab path =
    let path = normalize_path path in
    match tab_by_path path with
    | Some existing -> switch_tab_to existing.tab_id
    | None ->
        open_path_checked
          ~on_open:(fun path pw -> open_new_tab_with_password path pw)
          path
  in
  let close_tab (id : int) =
    let tabs = !reader_tabs_ref in
    if List.length tabs > 1 then begin
      let idx =
        let rec find i = function
          | [] -> -1
          | (t : reader_tab) :: rest ->
              if t.tab_id = id then i else find (i + 1) rest
        in
        find 0 tabs
      in
      if idx >= 0 then begin
        let was_active = id = !active_tab_id_ref in
        if was_active then begin
          (try save_current_anchor () with _ -> ());
          (try save_pdf_view_state () with _ -> ())
        end;
        reader_tabs_ref :=
          List.filter (fun (t : reader_tab) -> t.tab_id <> id)
            !reader_tabs_ref;
        if was_active then begin
          let remaining = !reader_tabs_ref in
          if remaining <> [] then begin
            let next_tab =
              List.nth remaining (min idx (List.length remaining - 1))
            in
            active_tab_id_ref := next_tab.tab_id;
            save_open_tabs_state ();
            !refresh_tabs_bar_ref ();
            open_book_from_path ~tab_id:(Some next_tab.tab_id)
              next_tab.tab_path
          end
        end else begin
          save_open_tabs_state ();
          !refresh_tabs_bar_ref ()
        end
      end
    end
  in
  let open_new_tab_dialog () =
    File_dialog.open_book_dialog
      ~theme:(current_theme_mode ())
      ~initial_dir:(get_last_dir ())
      ~on_open:open_path_in_new_tab ()
  in
  new_tab_dialog_ref := open_new_tab_dialog;
  open_book_from_path_ref := Some open_book_from_path;
  open_in_new_tab_ref := Some open_path_in_new_tab;
  let save_fixed_page_bmp ?page k path =
    let page = match page with Some p -> p | None -> !engine_cur_page + 1 in
    match Kernel.request k "Reader"
            (Printf.sprintf "get_fixed_page_render:%d:2000:2800" page) with
    | Some src when src <> "" && Sys.file_exists src ->
        (try Engine.ensure_image_init () with _ -> ());
        (match Tsdl_image.Image.load src with
         | Ok surf ->
             let ok = h_save_surface_bmp surf path in
             Tsdl.Sdl.free_surface surf;
             ok
         | Error _ -> false)
    | _ -> false
  in
  let save_reader_bmp path =
    match !reader_room with
    | None -> false
    | Some room_layout ->
        let room : Bogue__B_layout.room = Obj.magic room_layout in
        (* 画布元素（正文 + 高亮叠加层）分多个绘制步骤执行；Bogue Sdl_area
           默认 50ms 可能在一帧内只画完正文就把叠加层推迟到下一次重绘。
           离屏快照不会等待下一次重绘，因此先触发一次让剩余步骤继续执行，
           再取第二次快照，确保高亮/下划线等叠加层也在画面中。 *)
        (match Bogue__B_snapshot.surface room with
         | Some s -> Tsdl.Sdl.free_surface s
         | None -> ());
        (match Bogue__B_snapshot.surface room with
         | Some surf ->
             let ok = h_save_surface_bmp surf path in
             Tsdl.Sdl.free_surface surf;
             ok
         | None -> false)
  in
  (* 打印多页正文：原生打印对话框支持全部、当前页或页码范围，逐页渲染为临时 BMP；
     文本页按当前排版/主题/高亮笔记渲染，固定版式输出高清页 *)
  let print_pages () =
    match !kernel_ref, !db_ref with
    | Some k, Some _ ->
        (match (Kernel.get_ctx k).Plugin_intf.current_book with
         | None -> show_info_dialog (Locale.tr "export.no_book")
         | Some book ->
             let total =
               if !fixed_mode_ref then !fixed_page_count_ref
               else List.length !engine_pages
             in
             if total <= 0 then
               show_info_dialog (Locale.tr "print.no_pages")
             else begin
               let title =
                 if String.trim book.Plugin_intf.title = "" then
                   Locale.tr "print.pages_title"
                 else book.Plugin_intf.title
               in
               let temp_files = ref [] in
               let fresh_temp () =
                 let p =
                   Filename.temp_file "learningabook_print_page_" ".bmp"
                 in
                 temp_files := p :: !temp_files;
                 p
               in
               let render_page (page : int) : string =
                 try
                   let tmp = fresh_temp () in
                   let ok =
                     if !fixed_mode_ref then
                       save_fixed_page_bmp ~page k tmp
                     else begin
                       let idx = page - 1 in
                       if idx < 0 || idx >= List.length !engine_pages then
                         false
                       else begin
                         engine_cur_page := idx;
                         h_refresh_page_highlights ();
                         h_refresh_page_notes ();
                         render_cur ();
                         save_reader_bmp tmp
                       end
                     end
                   in
                   if ok then tmp else ""
                 with _ -> ""
               in
               let orig_page = !engine_cur_page in
               let orig_anchor = !sel_anchor in
               let orig_cursor = !sel_cursor in
               let orig_flash = !flash_range in
               let orig_context = !context_range_ref in
               sel_anchor := None;
               sel_cursor := None;
               flash_range := None;
               context_range_ref := None;
               let current_page = !engine_cur_page + 1 in
               let code =
                 try print_bitmap_pages total current_page render_page title
                 with _ -> 0
               in
               if not !fixed_mode_ref then begin
                 (try
                    engine_cur_page := orig_page;
                    h_refresh_page_highlights ();
                    h_refresh_page_notes ();
                    sel_anchor := orig_anchor;
                    sel_cursor := orig_cursor;
                    flash_range := orig_flash;
                    context_range_ref := orig_context;
                    render_cur ()
                  with _ -> ())
               end;
               List.iter (fun p -> (try Sys.remove p with _ -> ())) !temp_files;
               if code = 0 then show_info_dialog (Locale.tr "print.failed")
             end)
    | _ -> show_info_dialog (Locale.tr "export.no_book")
  in
  print_pages_ref := print_pages;
  (* 启动一个新的独立窗口进程；可传入要在新窗口中打开的书本路径，
     以及新窗口的逻辑屏幕坐标（拖出标签时让新窗口跟随鼠标落点） *)
  let spawn_new_window ?(path : string option) ?(window_pos : (int * int) option) () =
    let exe = Sys.executable_name in
    let base_args =
      match path with
      | Some p -> [normalize_path p]
      | None -> ["--new-window"]
    in
    let pos_args =
      match window_pos with
      | Some (x, y) -> ["--window-x"; string_of_int x; "--window-y"; string_of_int y]
      | None -> []
    in
    let args = Array.of_list (exe :: (base_args @ pos_args)) in
    try
      let devnull =
        Unix.openfile (if Sys.win32 then "NUL" else "/dev/null")
          [Unix.O_RDWR] 0
      in
      Fun.protect
        ~finally:(fun () -> (try Unix.close devnull with _ -> ()))
        (fun () ->
           ignore (Unix.create_process_env exe args (Unix.environment ())
                     devnull devnull devnull));
      true
    with e ->
      Printf.eprintf "[Window] failed to open new window: %s\n%!"
        (Printexc.to_string e);
      false
  in
  (* ── GUI 功能插件上下文：初始化插件并构建菜单/工具栏贡献入口 ── *)
  let gui_plugin_ctx : Gui_plugin_intf.gui_context = {
    kernel;
    db = !db_ref;
    current_book = (fun () -> (Kernel.get_ctx kernel).Plugin_intf.current_book);
    current_page = (fun () -> !engine_cur_page + 1);
    total_pages = (fun () ->
      if !fixed_mode_ref then !fixed_page_count_ref
      else List.length !engine_pages);
    is_fixed_layout = (fun () -> !fixed_mode_ref);
    is_pdf = (fun () -> !pdf_mode_ref);
    theme = (fun () -> current_theme_mode ());
    language = (fun () -> Locale.get_lang ());
    current_selection = (fun () ->
      match selection_range () with
      | Some (ch, s, e) -> (selected_text ch s e, Some (s, e))
      | None -> ("", None));
    show_info = (fun msg -> show_info_dialog msg);
    show_modal = (fun ?on_close popup -> show_modal ?on_close popup);
    close_modal = (fun () -> close_modal ());
    request_reader = (fun req ->
      match Kernel.request kernel "Reader" req with
      | Some s -> s
      | None -> "");
    go_to_page = (fun page -> go_page_abs page);
    refresh_ui = (fun () ->
      (if not (notes_ui_enabled ()) && state.right_visible then
         (try !toggle_sidebar_ref `Right with _ -> ()));
      (try reset_selection_menu () with _ -> ());
      (try h_refresh_page_highlights () with _ -> ());
      (try h_refresh_page_notes () with _ -> ());
      (try render_cur () with _ -> ());
      (try !do_refresh_menubar () with _ -> ());
      (try !do_refresh_toolbar () with _ -> ());
      (try refresh_toc () with _ -> ());
      (try refresh_statusbar () with _ -> ());
      (try !refresh_notes_ref () with _ -> ()));
    open_book_in_new_tab = open_path_in_new_tab;
    load_setting = (fun key ->
      match !db_ref with Some d -> Db.load_setting d key | None -> None);
    save_setting = (fun key value ->
      match !db_ref with
      | Some d -> (try Db.save_setting d key value with _ -> ())
      | None -> ());
  } in
  Gui_plugin_registry.init Gui_plugin_registry.default gui_plugin_ctx;
  (match gui_plugin_ctx.current_book () with
   | Some book ->
       Gui_plugin_registry.dispatch_book_open Gui_plugin_registry.default book;
       Gui_plugin_registry.dispatch_page_change Gui_plugin_registry.default
         (gui_plugin_ctx.current_page ())
   | None -> ());
  (* 供 Kernel 插件调用的 GUI 动作钩子（导出/信息弹窗） *)
  Plugin_ui_hooks.export_notes_markdown_ref :=
    (fun () -> export_notes_markdown ());
  Plugin_ui_hooks.export_notes_pdf_ref :=
    (fun () -> export_notes_pdf ());
  Plugin_ui_hooks.show_info_ref := (fun msg -> show_info_dialog msg);
  Plugin_ui_hooks.translate_ref := Locale.tr;
  let refresh_after_plugin_action () =
    try gui_plugin_ctx.refresh_ui () with _ -> ()
  in
  let kernel_menu_items () =
    match !kernel_ref with
    | None -> []
    | Some k ->
        (try Kernel.collect_menu_items k with _ -> [])
        |> List.map (fun (label, action) ->
             (label, fun () ->
                (try action () with exn ->
                   Printf.eprintf "[PluginUI] menu action failed: %s\n%!"
                     (Printexc.to_string exn));
                refresh_after_plugin_action ()))
  in
  let kernel_toolbar_items () =
    match !kernel_ref with
    | None -> []
    | Some k ->
        (try Kernel.collect_toolbar_buttons k with _ -> [])
        |> List.map (fun (label, action) ->
             (label, false, fun () ->
                (try action () with exn ->
                   Printf.eprintf "[PluginUI] toolbar action failed: %s\n%!"
                     (Printexc.to_string exn));
                refresh_after_plugin_action ()))
  in
  let plugin_menu_items section =
    let gui_items =
      Gui_plugin_registry.resolved_menu_items Gui_plugin_registry.default
      |> List.filter (fun r -> r.Gui_plugin_registry.rmi_section = section)
      |> List.map (fun r ->
           (r.Gui_plugin_registry.rmi_order,
            r.Gui_plugin_registry.rmi_label,
            r.Gui_plugin_registry.rmi_action))
    in
    if section = Gui_plugin_intf.Menu_tools then
      let kernel_items =
        kernel_menu_items ()
        |> List.mapi (fun i (label, action) -> (1000 + i, label, action))
      in
      gui_items @ kernel_items
    else gui_items
  in
  let last_toolbar_sig : toolbar_sig_item list option ref = ref None in
  let plugin_toolbar_items () =
    let resolved =
      Gui_plugin_registry.resolved_toolbar_items Gui_plugin_registry.default
    in
    last_toolbar_sig :=
      Some (List.map (fun r ->
        (r.Gui_plugin_registry.rti_id,
         r.Gui_plugin_registry.rti_label,
         r.Gui_plugin_registry.rti_active)) resolved);
    let gui_items =
      List.map (fun r ->
        (r.Gui_plugin_registry.rti_label, r.Gui_plugin_registry.rti_active,
         r.Gui_plugin_registry.rti_action)) resolved
    in
    gui_items @ kernel_toolbar_items ()
  in
  (* 翻页/选书/选区/主题变化后，如果插件工具栏按钮的激活/可见状态变了则重建工具栏 *)
  let refresh_plugin_toolbar_if_changed () =
    let resolved =
      try Gui_plugin_registry.resolved_toolbar_items Gui_plugin_registry.default
      with _ -> []
    in
    let sig_now =
      List.map (fun r ->
        (r.Gui_plugin_registry.rti_id,
         r.Gui_plugin_registry.rti_label,
         r.Gui_plugin_registry.rti_active)) resolved
    in
    match !last_toolbar_sig with
    | Some prev when prev = sig_now -> ()
    | _ ->
        last_toolbar_sig := Some sig_now;
        (try !do_refresh_toolbar () with _ -> ())
  in
  Gui_plugin_registry.on_event := refresh_plugin_toolbar_if_changed;
  let switch_lang (lang : Locale.lang) =
    Locale.set_lang lang;
    App_chrome.apply_ui_font_for_language ();
    reset_selection_menu ();
    (match !db_ref with Some d ->
       Db.save_setting d "language" (Locale.lang_to_string lang)
     | None -> ());
    !do_refresh_menubar ();
    !do_refresh_toolbar ();
    (try !refresh_tabs_bar_ref () with _ -> ());
    refresh_statusbar ();
    refresh_toc ();
    !refresh_notes_ref ();
    Gui_plugin_registry.dispatch_language_change
      Gui_plugin_registry.default lang
  in
  let menu_cbs : Menubar.menu_callbacks = {
    on_open_book_dialog = (fun () ->
      File_dialog.open_book_dialog
        ~theme:(current_theme_mode ())
        ~initial_dir:(get_last_dir ())
        ~on_open:open_path_in_new_tab ());
    on_open_book_new_tab = (fun () -> open_new_tab_dialog ());
    on_open_book_new_window = (fun () ->
      File_dialog.open_book_dialog
        ~theme:(current_theme_mode ())
        ~initial_dir:(get_last_dir ())
        ~on_open:(fun path -> ignore (spawn_new_window ~path ())) ());
    recent_files = (fun () ->
      match !db_ref with
      | Some db ->
          recent_files_for_display db
          |> List.map (fun p -> (p, recent_file_label p))
      | None -> []);
    on_open_recent_file = (fun path ->
      (try open_path_in_new_tab path with _ -> ()));
    on_close = (fun () ->
        !save_ui_state_ref ();
        (try save_current_anchor () with _ -> ());
        Gui_plugin_registry.shutdown Gui_plugin_registry.default;
        Kernel.shutdown kernel; exit 0);
    on_show_language_chooser = (fun () ->
        Language_dialog.show_language_chooser
          ~current:(Locale.get_lang ()) ~on_select:switch_lang ());
    on_show_plugin_manager = (fun () ->
        let save_setting key value =
          match !db_ref with
          | Some d -> (try Db.save_setting d key value with _ -> ())
          | None -> ()
        in
        Plugin_manager_dialog.show
          ~kernel:(match !kernel_ref with Some k -> Some k | None -> None)
          ~save_setting
          ~on_change:gui_plugin_ctx.refresh_ui ());
    on_show_plugin_market = (fun () ->
        let save_setting key value =
          match !db_ref with
          | Some d -> (try Db.save_setting d key value with _ -> ())
          | None -> ()
        in
        Plugin_market_dialog.show
          ~save_setting
          ~on_change:gui_plugin_ctx.refresh_ui ());
    on_set_theme = (fun theme -> h_set_theme_now theme);
    current_theme = (fun () -> current_theme_mode ());
    on_edit_custom_theme = (fun () -> show_custom_theme_dialog ());
    on_select_custom_theme = (fun id -> select_custom_theme id);
    on_manage_custom_themes = (fun () -> show_manage_custom_themes_dialog ());
    custom_theme_list = (fun () ->
      List.map (fun (e : Styles.custom_theme_entry) ->
        (e.Styles.ct_id, e.Styles.ct_name)) (Styles.get_custom_themes ()));
    active_custom_theme_id = (fun () -> Styles.get_active_custom_id ());
    on_show_font_chooser = (fun () -> show_font_chooser ());
    on_show_translate_settings = (fun () -> show_translate_settings_dialog ());
    on_show_translate_history = (fun () -> show_translate_history_dialog ());
    on_show_proxy_settings = (fun () -> show_proxy_settings_dialog ());
    on_show_help = (fun () -> show_help_dialog ());
    on_show_about = (fun () -> show_about_dialog ());
    on_mode_reading = (fun () -> Classroom_plugin.on_mode_reading_clicked ());
    on_mode_classroom = (fun () -> Classroom_plugin.on_mode_classroom_clicked ());
    on_toggle_menubar = (fun () -> !toggle_menubar_ref ());
    on_toggle_fullscreen = (fun () -> !toggle_fullscreen_ref ());
    on_toggle_toc = (fun () -> !toggle_sidebar_ref `Left);
    on_toggle_notes = (fun () ->
        if notes_ui_enabled () then !toggle_sidebar_ref `Right);
    on_toggle_toolbar = (fun () -> !toggle_toolbar_ref ());
    on_toggle_statusbar = (fun () -> !toggle_statusbar_ref ());
    on_toggle_tabs = (fun () -> !toggle_tabs_ref ());
    is_tabs_visible = (fun () -> state.tabs_visible);
    on_toggle_zen = (fun () -> !toggle_zen_ref ());
    is_zen = (fun () -> !zen_mode_ref);
    on_show_search = (fun () -> open_search ());
    is_search_enabled = (fun () -> plugin_enabled "Search");
    is_notes_enabled = (fun () -> notes_ui_enabled ());
    on_search_next = (fun () -> search_next ());
    on_search_prev = (fun () -> search_prev ());
    on_close_search = (fun () -> close_search ());
    on_toggle_bookmark = (fun () -> toggle_bookmark_current_page ());
    on_show_bookmarks = (fun () ->
      if h_current_book_id () = "" then
        show_info_dialog (Locale.tr "export.no_book")
      else begin
        if !search_active_ref then reset_search_state ();
        left_tab_ref := Left_tab_bookmarks;
        !ensure_toc_visible_ref ();
        refresh_toc ();
        (try !do_refresh_menubar () with _ -> ())
      end);
    is_bookmarked = (fun () -> is_current_page_bookmarked ());
    is_menubar_visible = (fun () -> state.menu_visible);
    is_fullscreen = (fun () -> state.fullscreen);
    is_toc_visible = (fun () -> state.left_visible);
    is_notes_visible = (fun () -> state.right_visible);
    is_toolbar_visible = (fun () -> state.toolbar_visible);
    is_statusbar_visible = (fun () -> state.statusbar_visible);
    load_setting = (fun key -> match !db_ref with Some d -> Db.load_setting d key | None -> None);
    plugin_menu_items;
    plugin_toolbar_items;
    get_last_dir;
    get_home = (fun () -> try Sys.getenv "HOME" with Not_found -> "/");
  } in
  menu_cbs_ref := Some menu_cbs;
  {
    menu_cbs;
    plugin_toolbar_items;
    open_book_from_path = (fun ~tab_id path -> open_book_from_path ~tab_id path);
    open_path_in_new_tab;
    switch_tab_to;
    close_tab;
    spawn_new_window = (fun ~path ~window_pos () -> spawn_new_window ?path ?window_pos ());
  }
