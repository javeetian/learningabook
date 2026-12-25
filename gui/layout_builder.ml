(** 主窗口界面构建：菜单/工具栏/标签栏/左右侧栏/阅读区/状态栏/标题栏的创建与初始布局。 *)

open Runtime_state
open Ui_theme
open App_chrome
open Document_session
open Document_actions
open Page_anchor
open Pdf_view_ops
open Left_panel
open Status_navigation
open Tabs_controller

let statusbar_room : Bogue.Layout.t option ref = ref None
let toc_room : Bogue.Layout.t option ref = ref None

let build ~(kernel : Kernel.t) ~(state : window_state) : Bogue.Layout.t =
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
    let panel =
      match
        (try Gui_plugin_registry.resolved_right_sidebar_widget
               Gui_plugin_registry.default
         with _ -> None)
      with
      | Some p -> p
      | None ->
          Layout.empty ~w:(max 120 state.right_width) ~h:480 ()
    in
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
