(** 窗口视图控制器：窗口尺寸变化后的布局应用、视图开关（侧栏/标签栏/工具栏/状态栏/菜单栏/全屏/禅模式）、
    窗口状态持久化与恢复、分隔线拖拽调整侧栏宽度。 *)

open Runtime_state
open Ui_theme
open Fixed_layout
open Fixed_page_render
open Status_navigation
open Left_panel
open Selection_menu
open Tabs_controller
open Document_session
open Page_anchor
open Window_geometry
open Bogue

external enter_fullscreen : unit -> int = "caml_enter_fullscreen"
external exit_fullscreen : unit -> int = "caml_exit_fullscreen"

let init
    ~(state : window_state)
    ~(layout : Layout.t)
    ~(reader_area : Layout.t)
    ~(body_row : Layout.t)
    ~(body_parts : (string * Layout.t) list)
    ~(body_tags : string list)
    ~(menu : Layout.t)
    ~(menu_toolbar_line : Layout.t)
    ~(toolbar_bar : Layout.t)
    ~(statusbar : Layout.t)
    ~(status_label_room : Layout.t)
    ~(menu_line_widget : Widget.t)
    ~(splitter_widget : Widget.t)
    ~(rsplitter_widget : Widget.t)
    ~(rebuild_toolbar_for_width : int -> unit)
    ~(splitter_w : int)
    ~(margin : int)
    ~(titlebar_h : int)
    ~(menu_h : int)
    ~(menu_toolbar_line_h : int)
    ~(toolbar_height_ref : int ref) =
  let resize_timeout : Timeout.t option ref = ref None in
  (* 拖动分隔线期间置位：保持现有排版，只改变各栏尺寸，
     不做任何重排；松开后再防抖执行一次全书重排。 *)
  let splitter_dragging = ref false in
  let schedule_reflow () =
    (match !resize_timeout with Some t -> Timeout.cancel t | None -> ());
    resize_timeout := Some (Timeout.add 250 (fun () ->
      resize_timeout := None;
      if !fixed_mode_ref then render_cur ()
      else begin
        do_full_layout ();
        render_cur ()
      end;
      refresh_statusbar ();
      refresh_toc ();
      !refresh_notes_ref ()))
  in
  let rec unload_backgrounds room =
    Layout.unload_background room;
    match Layout.get_content room with
    | Layout.Rooms rooms -> List.iter unload_backgrounds rooms
    | Layout.Resident _ -> ()
  in
  (* 窗口尺寸变化后 Bogue 缓存的纯色背景纹理可能失效（透明/变黑），
     卸载后由下一帧按新尺寸重新生成（含根布局与目录/笔记等子房间）。 *)
  let last_layout_size = ref (Layout.width layout, Layout.height layout) in
  let apply_window_layout root_w root_h =
    let root_w = max 320 root_w in
    let root_h = max 160 root_h in
    (* 工具栏随窗口宽度在单行/两行之间切换 *)
    let toolbar_avail = max 0 (root_w - 8) in
    toolbar_width_ref := toolbar_avail;
    let want_single =
      toolbar_avail >= !Menubar.toolbar_single_row_min_width_ref
    in
    if want_single <> !Menubar.toolbar_single_row_ref then
      rebuild_toolbar_for_width toolbar_avail;
    if root_w <> !tabs_bar_width_ref then
      rebuild_tabs_bar_for_width root_w;
    let tabs_bar_room = get_tabs_bar () in
    let tabs_visible = state.tabs_visible in
    let tabs_h = if tabs_visible then !tabs_bar_h_ref else 0 in
    let size_changed = (root_w, root_h) <> !last_layout_size in
    if size_changed then last_layout_size := (root_w, root_h);
    (* 状态栏先按窗口宽度重新分行；行数决定状态栏高度，再决定正文行高度 *)
    status_width_ref := root_w;
    let status_content_h = update_status_canvas () in
    status_height_ref := status_content_h;
    let toolbar_visible = state.toolbar_visible in
    let statusbar_visible = state.statusbar_visible in
    let menu_visible = state.menu_visible && not state.fullscreen in
    let titlebar_shown =
      (not state.fullscreen) && (not !zen_titlebar_hidden_ref)
    in
    let titlebar_eff_h = if titlebar_shown then titlebar_h else 0 in
    let menu_eff_h = if menu_visible then menu_h else 0 in
    let chrome_line_h = if toolbar_visible then menu_toolbar_line_h else 0 in
    let toolbar_eff_h = if toolbar_visible then !toolbar_height_ref else 0 in
    let status_eff_h = if statusbar_visible then status_content_h else 0 in
    let body_h =
      max 80 (root_h - titlebar_eff_h - menu_eff_h - tabs_h
              - chrome_line_h - toolbar_eff_h - status_eff_h)
    in
    (match !titlebar_room_ref with
     | Some tb_room ->
         Layout.set_show tb_room titlebar_shown;
         Layout.set_size ~keep_resize:true ~check_window:false
           tb_room ~w:root_w ~h:titlebar_h;
         Layout.setx ~keep_resize:true tb_room 0;
         Layout.sety ~keep_resize:true tb_room 0
     | None -> ());
    (match !titlebar_obj_ref with
     | Some tb -> Title_bar.set_width tb root_w
     | None -> ());
    (* 固定行：菜单 / 分隔线（工具栏可见时）/ 工具栏 / 状态栏 *)
    (* 菜单栏/工具栏可能被 refresh_menubar/refresh_toolbar 用 replace_room
       换成新房间，必须取当前引用，否则主题/语言切换后新菜单会停在旧坐标 *)
    let menu_room =
      match !menubar_ref with Some m -> m | None -> menu
    in
    Layout.set_show menu_room menu_visible;
    Layout.set_size ~keep_resize:true ~check_window:false
      menu_room ~w:root_w ~h:menu_h;
    Layout.setx ~keep_resize:true menu_room 0;
    Layout.sety ~keep_resize:true menu_room titlebar_eff_h;
    Layout.set_show tabs_bar_room tabs_visible;
    if tabs_visible then begin
      Layout.set_size ~keep_resize:true ~check_window:false
        tabs_bar_room ~w:root_w ~h:tabs_h;
      Layout.setx ~keep_resize:true tabs_bar_room 0;
      Layout.sety ~keep_resize:true tabs_bar_room (titlebar_eff_h + menu_eff_h)
    end;
    tabs_bar_top_ref := titlebar_eff_h + menu_eff_h;
    Layout.set_background tabs_bar_room (Some (Layout.opaque_bg (chrome_bg_rgb ())));
    Layout.set_show menu_toolbar_line toolbar_visible;
    Layout.set_show toolbar_bar toolbar_visible;
    if toolbar_visible then begin
      Layout.set_size ~keep_resize:true ~check_window:false
        menu_toolbar_line ~w:root_w ~h:menu_toolbar_line_h;
      Layout.setx ~keep_resize:true menu_toolbar_line 0;
      Layout.sety ~keep_resize:true menu_toolbar_line
        (titlebar_eff_h + menu_eff_h + tabs_h);
      Layout.set_size ~keep_resize:true ~check_window:false
        toolbar_bar ~w:root_w ~h:!toolbar_height_ref;
      (* Bogue 的布局背景纹理在窗口缩放后可能失效，重新设置以强制重绘 *)
      Layout.set_background toolbar_bar (Some (Layout.opaque_bg (chrome_bg_rgb ())));
      Layout.setx ~keep_resize:true toolbar_bar 0;
      Layout.sety ~keep_resize:true toolbar_bar
        (titlebar_eff_h + menu_eff_h + tabs_h + menu_toolbar_line_h)
    end;
    (match !menubar_ref with
     | Some m -> Layout.unload_background m
     | None -> ());
    Layout.set_show statusbar statusbar_visible;
    Layout.set_size ~keep_resize:true ~check_window:false
      statusbar ~w:root_w ~h:status_content_h;
    Layout.setx ~keep_resize:true statusbar 0;
    Layout.sety ~keep_resize:true statusbar (root_h - status_content_h);
    Layout.set_size ~keep_resize:true ~check_window:false
      status_label_room ~w:root_w ~h:status_content_h;
    Layout.setx ~keep_resize:true status_label_room 0;
    Layout.sety ~keep_resize:true status_label_room 0;
    (* 正文行 *)
    Layout.set_size ~keep_resize:true ~check_window:false
      body_row ~w:root_w ~h:body_h;
    Layout.setx ~keep_resize:true body_row 0;
    Layout.sety ~keep_resize:true body_row
      (titlebar_eff_h + menu_eff_h + tabs_h + chrome_line_h + toolbar_eff_h);
    (* 正文区横向布局：目录 | 分隔线 | 阅读区 | 分隔线 | 笔记 *)
    let content_h = max 20 (body_h - 2 * margin) in
    notes_width_ref := state.right_width;
    notes_panel_height := content_h;
    left_panel_width_ref := state.left_width + 10;
    toc_clip_height := content_h;
    let part_width = function
      | "left"  ->
          if state.left_visible then state.left_width + 10 else 0
      | "right" ->
          if state.right_visible then state.right_width else 0
      | "handle" -> if state.left_visible then splitter_w else 0
      | "rhandle" -> if state.right_visible then splitter_w else 0
      | _       -> 0
    in
    (* 目录栏会被 refresh_toc 用 replace_room 换成新房间，
       body_parts 里保存的旧引用会失效；每次布局都从 body_row
       当前子房间按顺序重新取，保证操作的是正在显示的房间。 *)
    let parts =
      try
        let rooms = Layout.get_rooms body_row in
        if List.length rooms = List.length body_tags
        then List.combine body_tags rooms
        else body_parts
      with _ -> body_parts
    in
    let fixed_w =
      List.fold_left (fun acc (tag, _) -> acc + part_width tag) 0 parts in
    let reader_w = max 120 (root_w - 2 * margin - fixed_w) in
    let x = ref margin in
    List.iter (fun (tag, room) ->
      let visible =
        match tag with
        | "left" | "handle" -> state.left_visible
        | "right" | "rhandle" -> state.right_visible
        | _ -> true
      in
      if not visible then
        Layout.set_show room false
      else begin
        let w = if tag = "reader" then reader_w else part_width tag in
        Layout.set_show room true;
        if w > 0 then begin
          (* 阅读区尺寸未变时不重复 set_size，避免 Bogue 反复 unload/resize
             画布纹理导致笔记栏刷新时书本区闪一下 *)
          if tag <> "reader"
             || Layout.width room <> w || Layout.height room <> content_h then
            Layout.set_size ~keep_resize:true ~check_window:false
              room ~w ~h:content_h;
          Layout.setx ~keep_resize:true room !x;
          Layout.sety ~keep_resize:true room margin
        end;
        x := !x + w
      end
    ) parts;
    (* 同步阅读引擎的逻辑尺寸，尺寸变化后防抖重排当前书 *)
    let rw = Layout.width reader_area in
    let rh = Layout.height reader_area in
    if size_changed then
      (try unload_backgrounds layout with _ -> ());
    (* 窗口尺寸变化会重建渲染纹理：重新绘制工具栏输入框，避免输入框消失 *)
    (match Layout.window_opt layout with
     | Some _ -> Menubar.refresh_toolbar_inputs ()
     | None -> ());
    (* 窗口缩放后 Bogue 缓存的布局背景/按钮纹理可能失效（右键菜单会变成
       透明只显示文字），卸载缓存让下次显示按当前尺寸重新生成 *)
    (match !selection_menu_ref with
     | Some (popup, _) ->
         (try Bogue__B_layout.unload_widget_textures (Obj.magic popup)
          with _ -> ())
     | None -> ());
    match !engine_canvas with
    | Some c when c.Engine.width = rw && c.Engine.height = rh -> ()
    | Some c ->
        c.Engine.width <- rw;
        c.Engine.height <- rh;
        toc_clip_height := content_h;
        (* 窗口缩放/拖动分隔线时保持现有分页显示，只更新尺寸；
           防抖结束后统一做一次全书重排与整页渲染，避免“实时重排 + 防抖重排”
           造成两次渲染闪烁。启动恢复期间由 restore_window_state 统一做一次
           最终排版，避免临时画布排版把精确页码锚点改写。 *)
        if !ui_state_ready_ref && !engine_pages <> [] && not !splitter_dragging then
          schedule_reflow ()
    | None -> ()
  in
  (* 按 Bogue 的 DPI/缩放换算规则，把 SDL 窗口像素宽度换算回逻辑宽度 *)
  (* 持久化窗口大小/位置、最大化/全屏和视图菜单开关、侧栏宽度 *)
  (* 禅模式原视图快照：进入禅模式时隐藏视图，退出/退出应用保存时恢复原视图开关与窗口位置尺寸 *)
  let zen_saved_views_ref :
      (bool * bool * bool * bool * bool * bool) option ref = ref None in
  let zen_saved_geometry_ref : (int * int * int * int) option ref = ref None in
  (* 课堂模式进入前的阅读布局快照（左栏/右栏可见性、右侧页签），退出课堂时恢复 *)
  let classroom_saved_layout_ref :
      (bool * bool * string option) option ref = ref None in
  let ui_signature () =
    match Layout.window_opt layout with
    | None -> None
    | Some win ->
        let sdl_w, sdl_h = Tsdl.Sdl.get_window_size win in
        let flags = Tsdl.Sdl.get_window_flags win in
        let maximized = Tsdl.Sdl.Window.test flags Tsdl.Sdl.Window.maximized in
        let x, y = get_window_pos_exact win in
        Some (state.menu_visible, state.tabs_visible, state.left_visible,
              state.right_visible, state.toolbar_visible,
              state.statusbar_visible, state.fullscreen,
              state.left_width, state.right_width, sdl_w, sdl_h, x, y, maximized)
  in
  let last_ui_sig = ref None in
  let save_ui_state () =
    if !ui_state_ready_ref then
      match !db_ref with
      | None -> ()
      | Some db ->
          (try
             let b v = if v then "1" else "0" in
             let (saved_tabs, saved_toolbar, saved_statusbar,
                  saved_left, saved_right, saved_menu) =
               match !zen_saved_views_ref with
               | Some (t, tb, sb, l, r, m) -> (t, tb, sb, l, r, m)
               | None ->
                   (state.tabs_visible, state.toolbar_visible,
                    state.statusbar_visible, state.left_visible,
                    state.right_visible, state.menu_visible)
             in
             let (saved_left, saved_right) =
               if !layout_mode_ref = Classroom then
                 match !classroom_saved_layout_ref with
                 | Some (l, r, _) -> (l, r)
                 | None -> (saved_left, saved_right)
               else (saved_left, saved_right)
             in
             Db.save_setting db "view_menu_visible" (b saved_menu);
             Db.save_setting db "view_tabs_visible" (b saved_tabs);
             Db.save_setting db "view_toc_visible" (b saved_left);
             Db.save_setting db "view_notes_visible" (b saved_right);
             Db.save_setting db "view_toolbar_visible" (b saved_toolbar);
             Db.save_setting db "view_statusbar_visible" (b saved_statusbar);
             Db.save_setting db "sidebar_left_width" (string_of_int state.left_width);
             Db.save_setting db "sidebar_right_width" (string_of_int state.right_width);
             Db.save_setting db "window_fullscreen" (b state.fullscreen);
             (match Layout.window_opt layout with
              | Some win ->
                  let flags = Tsdl.Sdl.get_window_flags win in
                  let maximized =
                    Tsdl.Sdl.Window.test flags Tsdl.Sdl.Window.maximized
                  in
                  let minimized =
                    Tsdl.Sdl.Window.test flags Tsdl.Sdl.Window.minimized
                  in
                  if not minimized then begin
                    Db.save_setting db "window_maximized" (b maximized);
                    if not state.fullscreen && not maximized then begin
                      let sdl_w, sdl_h = Tsdl.Sdl.get_window_size win in
                      let lw = max 320 (logical_width_of_sdl sdl_w) in
                      let lh = max 160 (logical_height_of_sdl sdl_h) in
                      let x, y = get_window_pos_exact win in
                      let (sx, sy, sw, sh) =
                        match !zen_saved_geometry_ref with
                        | Some g -> g
                        | None -> (x, y, lw, lh)
                      in
                      if window_pos_on_screen ~x:sx ~y:sy ~w:sw ~h:sh then begin
                        Db.save_setting db "window_w" (string_of_int sw);
                        Db.save_setting db "window_h" (string_of_int sh);
                        Db.save_setting db "window_x" (string_of_int sx);
                        Db.save_setting db "window_y" (string_of_int sy)
                      end
                    end
                  end
              | None -> ());
             last_ui_sig := ui_signature ()
           with _ -> ())
  in
  save_ui_state_ref := save_ui_state;
  let autosave_ui_state () =
    if !ui_state_ready_ref then begin
      let sig_now = ui_signature () in
      if sig_now <> !last_ui_sig then save_ui_state ()
    end
  in
  (* 视图菜单切换目录栏/笔记栏显示：
     阅读区宽度保持不变，通过增减窗口宽度在书内容两侧显示/隐藏两栏
     （隐藏左侧目录栏时移动窗口左边缘，让书内容在屏幕上位置不变），
     因此不触发全书重排。 *)
  let toggle_sidebar (side : [ `Left | `Right ]) =
    let slot_w, was_visible =
      match side with
      | `Left -> (state.left_width + 10 + splitter_w, state.left_visible)
      | `Right -> (state.right_width + splitter_w, state.right_visible)
    in
    (match side with
     | `Left -> state.left_visible <- not state.left_visible
     | `Right -> state.right_visible <- not state.right_visible);
    let delta = if was_visible then -slot_w else slot_w in
    (match Layout.window_opt layout with
     | Some win ->
         let flags = Tsdl.Sdl.get_window_flags win in
         if Tsdl.Sdl.Window.test flags Tsdl.Sdl.Window.maximized then
           Tsdl.Sdl.restore_window win;
         let old_sdl_w, old_sdl_h = Tsdl.Sdl.get_window_size win in
         let old_logical_w = max 1 (logical_width_of_sdl old_sdl_w) in
         let old_logical_h = max 1 (logical_width_of_sdl old_sdl_h) in
         let target_w = max 320 (old_logical_w + delta) in
         let old_x, old_y = get_window_pos_exact win in
         let new_sdl_w =
           sdl_width_for_logical target_w old_sdl_w old_logical_w
         in
         let new_x =
           match side with
           | `Left -> max 0 (old_x - (new_sdl_w - old_sdl_w))
           | `Right -> old_x
         in
         if new_x <> old_x then
           set_window_pos_exact_named win ~x:new_x ~y:old_y;
         set_window_size_exact win ~w:new_sdl_w ~h:old_sdl_h;
         (* 按新窗口尺寸更新 Bogue 布局；若 SDL 尚未立即反映尺寸则手动兜底 *)
         Bogue__B_layout.resize_from_window ~flip:false (Obj.magic layout);
         let actual_w = Layout.width layout in
         if actual_w <> target_w then begin
           Layout.set_size ~keep_resize:true ~check_window:false layout
             ~w:target_w ~h:old_logical_h;
           apply_window_layout target_w old_logical_h
         end else
           apply_window_layout actual_w (Layout.height layout);
         (match !engine_canvas with
          | Some c -> Widget.update (Engine.widget c)
          | None -> ())
     | None ->
         apply_window_layout (Layout.width layout) (Layout.height layout));
    (* 重建菜单栏以刷新“视图”菜单里的勾选状态 *)
    !do_refresh_menubar ();
    (match side with
     | `Left when (not was_visible) && !toc_dirty_ref -> refresh_toc ()
     | _ -> ());
    !relayout_ref ();
    (* 窗口尺寸变化后 Bogue 会重建渲染纹理；用现有分页重新绘制当前页即可
       恢复内容显示（不重新排版、不改变页码） *)
    render_cur ();
    save_ui_state ()
  in
  toggle_sidebar_ref :=
    (fun side ->
       if (not state.fullscreen) && not !zen_mode_ref then toggle_sidebar side);
  (* F5：显示/隐藏标签栏（保持正文区域大小与屏幕位置不变，窗口从顶部收拢/展开） *)
  let toggle_tabs () =
    if not state.fullscreen then begin
      let slot_h = !tabs_bar_h_ref in
      let was_visible = state.tabs_visible in
      state.tabs_visible <- not was_visible;
      let delta = if was_visible then -slot_h else slot_h in
      (match Layout.window_opt layout with
       | Some win ->
           let flags = Tsdl.Sdl.get_window_flags win in
           if Tsdl.Sdl.Window.test flags Tsdl.Sdl.Window.maximized then
             Tsdl.Sdl.restore_window win;
           let old_sdl_w, old_sdl_h = Tsdl.Sdl.get_window_size win in
           let old_logical_h = max 1 (logical_height_of_sdl old_sdl_h) in
           let target_h = max 160 (old_logical_h + delta) in
           let old_x, old_y = get_window_pos_exact win in
           let new_sdl_h =
             sdl_height_for_logical target_h old_sdl_h old_logical_h
           in
           let new_y = max 0 (old_y + old_sdl_h - new_sdl_h) in
           if new_y <> old_y then
             set_window_pos_exact_named win ~x:old_x ~y:new_y;
           set_window_size_exact win ~w:old_sdl_w ~h:new_sdl_h;
           Bogue__B_layout.resize_from_window ~flip:false (Obj.magic layout);
           let actual_w = Layout.width layout in
           let actual_h = Layout.height layout in
           if actual_h <> target_h then begin
             Layout.set_size ~keep_resize:true ~check_window:false layout
               ~w:actual_w ~h:target_h;
             apply_window_layout actual_w target_h
           end else
             apply_window_layout actual_w actual_h;
           (match !engine_canvas with
            | Some c -> Widget.update (Engine.widget c)
            | None -> ())
       | None ->
           apply_window_layout (Layout.width layout) (Layout.height layout));
      !do_refresh_menubar ();
      !relayout_ref ();
      render_cur ();
      save_ui_state ()
    end
  in
  toggle_tabs_ref :=
    (fun () -> if not !zen_mode_ref then toggle_tabs ());
  (* 视图菜单切换工具栏显示：书内容高度与排版保持不变，通过上下调整窗口
     高度（并同步移动窗口顶边）显示/隐藏工具栏，不触发重排 *)
  let toggle_toolbar () =
    let slot_h = menu_toolbar_line_h + !toolbar_height_ref in
    let was_visible = state.toolbar_visible in
    state.toolbar_visible <- not was_visible;
    let delta = if was_visible then -slot_h else slot_h in
    (match Layout.window_opt layout with
     | Some win ->
         let flags = Tsdl.Sdl.get_window_flags win in
         if Tsdl.Sdl.Window.test flags Tsdl.Sdl.Window.maximized then
           Tsdl.Sdl.restore_window win;
         let old_sdl_w, old_sdl_h = Tsdl.Sdl.get_window_size win in
         let old_logical_h = max 1 (logical_height_of_sdl old_sdl_h) in
         let target_h = max 160 (old_logical_h + delta) in
         let old_x, old_y = get_window_pos_exact win in
         let new_sdl_h =
           sdl_height_for_logical target_h old_sdl_h old_logical_h
         in
         (* 保持窗口底边（正文/状态栏）在屏幕上的位置不变 *)
         let new_y = max 0 (old_y + old_sdl_h - new_sdl_h) in
         if new_y <> old_y then
           set_window_pos_exact_named win ~x:old_x ~y:new_y;
         set_window_size_exact win ~w:old_sdl_w ~h:new_sdl_h;
         Bogue__B_layout.resize_from_window ~flip:false (Obj.magic layout);
         let actual_w = Layout.width layout in
         let actual_h = Layout.height layout in
         if actual_h <> target_h then begin
           Layout.set_size ~keep_resize:true ~check_window:false layout
             ~w:actual_w ~h:target_h;
           apply_window_layout actual_w target_h
         end else
           apply_window_layout actual_w actual_h;
         (match !engine_canvas with
          | Some c -> Widget.update (Engine.widget c)
          | None -> ())
     | None ->
         apply_window_layout (Layout.width layout) (Layout.height layout));
    !do_refresh_menubar ();
    !relayout_ref ();
    render_cur ();
    save_ui_state ()
  in
  toggle_toolbar_ref :=
    (fun () ->
       if (not state.fullscreen) && not !zen_mode_ref then toggle_toolbar ());
  ensure_pdf_toolbar_ref := (fun () ->
    if !fixed_mode_ref && not state.toolbar_visible && not state.fullscreen then
      toggle_toolbar ());
  (* 视图菜单切换状态栏显示：书内容高度与排版保持不变，窗口顶部位置不变，
     仅从底部收拢/展开状态栏高度，不触发重排 *)
  let toggle_statusbar () =
    let slot_h = max 20 !status_height_ref in
    let was_visible = state.statusbar_visible in
    state.statusbar_visible <- not was_visible;
    let delta = if was_visible then -slot_h else slot_h in
    (match Layout.window_opt layout with
     | Some win ->
         let flags = Tsdl.Sdl.get_window_flags win in
         if Tsdl.Sdl.Window.test flags Tsdl.Sdl.Window.maximized then
           Tsdl.Sdl.restore_window win;
         let old_sdl_w, old_sdl_h = Tsdl.Sdl.get_window_size win in
         let old_logical_h = max 1 (logical_height_of_sdl old_sdl_h) in
         let target_h = max 160 (old_logical_h + delta) in
         let new_sdl_h =
           sdl_height_for_logical target_h old_sdl_h old_logical_h
         in
         set_window_size_exact win ~w:old_sdl_w ~h:new_sdl_h;
         Bogue__B_layout.resize_from_window ~flip:false (Obj.magic layout);
         let actual_w = Layout.width layout in
         let actual_h = Layout.height layout in
         if actual_h <> target_h then begin
           Layout.set_size ~keep_resize:true ~check_window:false layout
             ~w:actual_w ~h:target_h;
           apply_window_layout actual_w target_h
         end else
           apply_window_layout actual_w actual_h;
         (match !engine_canvas with
          | Some c -> Widget.update (Engine.widget c)
          | None -> ())
     | None ->
         apply_window_layout (Layout.width layout) (Layout.height layout));
    !do_refresh_menubar ();
    !relayout_ref ();
    render_cur ();
    save_ui_state ()
  in
  toggle_statusbar_ref :=
    (fun () ->
       if (not state.fullscreen) && not !zen_mode_ref then toggle_statusbar ());
  (* F10：显示/隐藏菜单栏（内容区大小与屏幕位置保持不变，窗口从顶部收拢/展开） *)
  let toggle_menubar () =
    if not state.fullscreen then begin
      let slot_h = menu_h in
      let was_visible = state.menu_visible in
      state.menu_visible <- not was_visible;
      let delta = if was_visible then -slot_h else slot_h in
      (match Layout.window_opt layout with
       | Some win ->
           let flags = Tsdl.Sdl.get_window_flags win in
           if Tsdl.Sdl.Window.test flags Tsdl.Sdl.Window.maximized then
             Tsdl.Sdl.restore_window win;
           let old_sdl_w, old_sdl_h = Tsdl.Sdl.get_window_size win in
           let old_logical_h = max 1 (logical_height_of_sdl old_sdl_h) in
           let target_h = max 160 (old_logical_h + delta) in
           let old_x, old_y = get_window_pos_exact win in
           let new_sdl_h =
             sdl_height_for_logical target_h old_sdl_h old_logical_h
           in
           let new_y = max 0 (old_y + old_sdl_h - new_sdl_h) in
           if new_y <> old_y then
             set_window_pos_exact_named win ~x:old_x ~y:new_y;
           set_window_size_exact win ~w:old_sdl_w ~h:new_sdl_h;
           Bogue__B_layout.resize_from_window ~flip:false (Obj.magic layout);
           let actual_w = Layout.width layout in
           let actual_h = Layout.height layout in
           if actual_h <> target_h then begin
             Layout.set_size ~keep_resize:true ~check_window:false layout
               ~w:actual_w ~h:target_h;
             apply_window_layout actual_w target_h
           end else
             apply_window_layout actual_w actual_h;
           (match !engine_canvas with
            | Some c -> Widget.update (Engine.widget c)
            | None -> ())
       | None ->
           apply_window_layout (Layout.width layout) (Layout.height layout));
      !relayout_ref ();
      render_cur ();
      save_ui_state ()
    end
  in
  toggle_menubar_ref := (fun () -> if not !zen_mode_ref then toggle_menubar ());
  (* F11：全屏切换（隐藏标题栏与菜单栏，铺满整个屏幕；退出时恢复原窗口位置与大小） *)
  let toggle_fullscreen ?(reflow = true) () =
    match Layout.window_opt layout with
    | None -> ()
    | Some _win ->
        close_selection_menu ();
        let entering = not state.fullscreen in
        state.fullscreen <- entering;
        let packed = if entering then enter_fullscreen () else exit_fullscreen () in
        if packed < 0 then
          state.fullscreen <- not entering
        else begin
          let w = (packed lsr 16) land 0xFFFF in
          let h = packed land 0xFFFF in
          Layout.set_size ~keep_resize:true ~check_window:false layout ~w ~h;
          apply_window_layout w h;
          (match !engine_canvas with
           | Some c -> Widget.update (Engine.widget c)
           | None -> ());
          !do_refresh_menubar ();
          !relayout_ref ();
          if reflow then begin
            if Array.length !ch_texts_cache > 0 then begin
              do_full_layout ();
              render_cur ();
              refresh_statusbar ();
              refresh_toc ();
              !refresh_notes_ref ()
            end else
              render_cur ()
          end;
          save_ui_state ()
        end
  in
  toggle_fullscreen_ref := (fun () -> toggle_fullscreen ());
  (* F12：禅模式，临时关闭标题栏以外的所有视图（菜单/标签栏/工具栏/状态栏/侧栏），只保留标题与正文内容 *)
  let snapshot_zen_geometry () =
    match Layout.window_opt layout with
    | None -> None
    | Some win ->
        let sdl_w, sdl_h = Tsdl.Sdl.get_window_size win in
        let lw = max 320 (logical_width_of_sdl sdl_w) in
        let lh = max 160 (logical_height_of_sdl sdl_h) in
        let x, y = get_window_pos_exact win in
        Some (x, y, lw, lh)
  in
  let restore_window_geometry (sx, sy, sw, sh) =
    match Layout.window_opt layout with
    | None -> ()
    | Some win ->
        let old_sdl_w, old_sdl_h = Tsdl.Sdl.get_window_size win in
        let old_lw = max 1 (logical_width_of_sdl old_sdl_w) in
        let old_lh = max 1 (logical_height_of_sdl old_sdl_h) in
        let target_sdl_w = sdl_width_for_logical sw old_sdl_w old_lw in
        let target_sdl_h = sdl_height_for_logical sh old_sdl_h old_lh in
        set_window_pos_exact_named win ~x:sx ~y:sy;
        set_window_size_exact win ~w:target_sdl_w ~h:target_sdl_h;
        Bogue__B_layout.resize_from_window ~flip:false (Obj.magic layout);
        let actual_w = Layout.width layout in
        let actual_h = Layout.height layout in
        if actual_w <> sw || actual_h <> sh then begin
          Layout.set_size ~keep_resize:true ~check_window:false layout
            ~w:sw ~h:sh;
          apply_window_layout sw sh
        end else
          apply_window_layout actual_w actual_h;
        (match !engine_canvas with
         | Some c -> Widget.update (Engine.widget c)
         | None -> ());
        !relayout_ref ();
        render_cur ()
  in
  let reset_shortcut_pressed () =
    try
      match Bogue__B_main.get_running_board () with
      | Some board -> board.Bogue__B_main.shortcut_pressed <- false
      | None -> ()
    with _ -> ()
  in
  let hide_zen_titlebar () =
    zen_titlebar_hidden_ref := true;
    let slot_h = if !custom_titlebar_active_ref then titlebar_h else 0 in
    if slot_h <= 0 then begin
      apply_window_layout (Layout.width layout) (Layout.height layout);
      render_cur ()
    end else
      match Layout.window_opt layout with
      | None -> ()
      | Some win ->
          let flags = Tsdl.Sdl.get_window_flags win in
          if Tsdl.Sdl.Window.test flags Tsdl.Sdl.Window.maximized then
            Tsdl.Sdl.restore_window win;
          let old_sdl_w, old_sdl_h = Tsdl.Sdl.get_window_size win in
          let old_logical_h = max 1 (logical_height_of_sdl old_sdl_h) in
          let target_h = max 160 (old_logical_h - slot_h) in
          let old_x, old_y = get_window_pos_exact win in
          let new_sdl_h =
            sdl_height_for_logical target_h old_sdl_h old_logical_h
          in
          let new_y = max 0 (old_y + old_sdl_h - new_sdl_h) in
          if new_y <> old_y then
            set_window_pos_exact_named win ~x:old_x ~y:new_y;
          set_window_size_exact win ~w:old_sdl_w ~h:new_sdl_h;
          Bogue__B_layout.resize_from_window ~flip:false (Obj.magic layout);
          let actual_w = Layout.width layout in
          let actual_h = Layout.height layout in
          if actual_h <> target_h then begin
            Layout.set_size ~keep_resize:true ~check_window:false layout
              ~w:actual_w ~h:target_h;
            apply_window_layout actual_w target_h
          end else
            apply_window_layout actual_w actual_h;
          (match !engine_canvas with
           | Some c -> Widget.update (Engine.widget c)
           | None -> ());
          !relayout_ref ();
          render_cur ()
  in
  let toggle_zen () =
    match Layout.window_opt layout with
    | None -> ()
    | Some _ ->
        close_selection_menu ();
        if not !zen_mode_ref then begin
          if state.fullscreen then toggle_fullscreen ~reflow:false ();
          zen_saved_views_ref :=
            Some (state.tabs_visible, state.toolbar_visible,
                  state.statusbar_visible, state.left_visible,
                  state.right_visible, state.menu_visible);
          zen_saved_geometry_ref := snapshot_zen_geometry ();
          zen_mode_ref := true;
          (* 等效于把 F5–F10 各视图逐个隐藏：窗口收拢到只剩标题栏与正文 *)
          if state.left_visible then toggle_sidebar `Left;
          if state.right_visible then toggle_sidebar `Right;
          if state.toolbar_visible then toggle_toolbar ();
          if state.tabs_visible then toggle_tabs ();
          if state.menu_visible then toggle_menubar ();
          if state.statusbar_visible then toggle_statusbar ();
          (* 再把标题栏也从窗口顶部收起，最终只保留正文内容 *)
          hide_zen_titlebar ();
          save_ui_state ()
        end else begin
          if state.fullscreen then toggle_fullscreen ~reflow:false ();
          (match !zen_saved_views_ref with
           | Some (saved_tabs, saved_toolbar, saved_statusbar,
                   saved_left, saved_right, saved_menu) ->
               if state.left_visible <> saved_left then toggle_sidebar `Left;
               if state.right_visible <> saved_right then toggle_sidebar `Right;
               if state.toolbar_visible <> saved_toolbar then toggle_toolbar ();
               if state.tabs_visible <> saved_tabs then toggle_tabs ();
               if state.menu_visible <> saved_menu then toggle_menubar ();
               if state.statusbar_visible <> saved_statusbar then
                 toggle_statusbar ()
           | None -> ());
          zen_titlebar_hidden_ref := false;
          (match !zen_saved_geometry_ref with
           | Some geom -> restore_window_geometry geom
           | None -> ());
          zen_mode_ref := false;
          zen_saved_views_ref := None;
          zen_saved_geometry_ref := None;
          save_ui_state ()
        end;
        (* F12 切换涉及多次窗口缩放；若按键抬起事件在缩放期间未被事件循环收到，
           这里主动清除 Bogue 的快捷键按住标志，避免之后快捷键失效 *)
        reset_shortcut_pressed ()
  in
  toggle_zen_ref := toggle_zen;
  ensure_notes_visible_ref := (fun () ->
    if (not state.fullscreen) && not state.right_visible then toggle_sidebar `Right);
  ensure_toc_visible_ref := (fun () ->
    if (not state.fullscreen) && not state.left_visible then toggle_sidebar `Left);
  is_left_sidebar_visible_ref := (fun () -> state.left_visible);
  apply_layout_mode_ref := (fun mode ->
    if mode = Classroom then begin
      if !layout_mode_ref <> Classroom then begin
        let cur_tab =
          try Right_sidebar.current_tab_id () with _ -> None
        in
        classroom_saved_layout_ref :=
          Some (state.left_visible, state.right_visible, cur_tab)
      end;
      layout_mode_ref := Classroom;
      if not state.fullscreen && not !zen_mode_ref then begin
        if not state.left_visible then toggle_sidebar `Left;
        if not state.right_visible then toggle_sidebar `Right;
        (try !select_right_tab_ref "Classroom:classroom" with _ -> ())
      end;
      (try !do_refresh_menubar () with _ -> ())
    end else begin
      let was_classroom = !layout_mode_ref = Classroom in
      layout_mode_ref := mode;
      if was_classroom then begin
        (match !classroom_saved_layout_ref with
         | Some (saved_left, saved_right, saved_tab) ->
             if not state.fullscreen && not !zen_mode_ref then begin
               if state.left_visible <> saved_left then toggle_sidebar `Left;
               if state.right_visible <> saved_right then toggle_sidebar `Right;
               (match saved_tab with
                | Some id -> (try !select_right_tab_ref id with _ -> ())
                | None -> ())
             end
         | None -> ());
        classroom_saved_layout_ref := None;
        (try !do_refresh_menubar () with _ -> ())
      end
    end);
  hide_toc_if_visible_ref := (fun () ->
    if (not state.fullscreen) && state.left_visible then toggle_sidebar `Left);
  (* 启动时恢复上次的窗口大小/位置、最大化/全屏、视图开关和侧栏宽度 *)
  let restore_window_state () =
    ui_state_ready_ref := false;
    (match !resize_timeout with
     | Some t -> Timeout.cancel t; resize_timeout := None
     | None -> ());
    let finish_restore () =
      (match !resize_timeout with
       | Some t -> Timeout.cancel t; resize_timeout := None
       | None -> ());
      let book_open =
        (Array.length !ch_texts_cache > 0 || !fixed_mode_ref) &&
        (match !kernel_ref with
         | Some k -> (Kernel.get_ctx k).Plugin_intf.current_book <> None
         | None -> false)
      in
      if book_open then begin
        (* 在最终窗口/内容区尺寸下重排，恢复阅读位置 *)
        do_full_layout ~book_changed:true ~save_anchor:false ();
        (* 若排版参数签名与上次保存时一致（内容区尺寸、边距、字号、字间距、
           字体均相同），分页固定，直接恢复保存的具体页码；签名变化时沿用
           章节内字符锚点映射到新排版中包含同一段文字的页。 *)
        (match !db_ref, !kernel_ref with
         | Some db, Some k ->
             (match (Kernel.get_ctx k).Plugin_intf.current_book with
              | Some book ->
                  (match
                     (match Db.load_setting db
                              (reading_pos_key book.Plugin_intf.id) with
                      | Some raw -> parse_reading_pos raw
                      | None -> None)
                   with
                   | Some (saved_page, saved_sig)
                     when saved_sig <> ""
                          && saved_sig = current_layout_signature () ->
                       let total = List.length !engine_pages in
                       if saved_page >= 0 && saved_page < total then begin
                         engine_cur_page := saved_page;
                         if !fixed_mode_ref && !pdf_mode_ref
                            && !fixed_continuous_ref then
                           continuous_scroll_pending_ref := Some saved_page;
                         refresh_page_highlights ();
                         refresh_page_notes ()
                       end
                   | _ -> ())
              | None -> ())
         | _ -> ());
        render_cur ();
        refresh_statusbar ();
        refresh_toc ();
        !refresh_notes_ref ();
        save_current_anchor ()
      end;
      ui_state_ready_ref := true;
      save_ui_state ();
      let rec autosave_loop () =
        ignore (Timeout.add 400 (fun () ->
          (try autosave_ui_state () with _ -> ());
          autosave_loop ()))
      in
      autosave_loop ()
    in
    match !db_ref, Layout.window_opt layout with
    | Some db, Some win ->
        let saved_fs =
          (not !secondary_window_ref)
          && load_bool_setting db "window_fullscreen" false
        in
        let saved_max =
          (not !secondary_window_ref)
          && load_bool_setting db "window_maximized" false
        in
        let saved_w = load_int_setting db "window_w" 0 320 10000 in
        let saved_h = load_int_setting db "window_h" 0 160 10000 in
        let saved_x =
          match Db.load_setting db "window_x" with
          | Some s -> int_of_string_opt s
          | None -> None
        in
        let saved_y =
          match Db.load_setting db "window_y" with
          | Some s -> int_of_string_opt s
          | None -> None
        in
        (* 新窗口不抢主窗口的位置：以保存位置为基准错开，避免完全重叠；
           拖出标签创建的新窗口使用鼠标落点指定的位置 *)
        let saved_x, saved_y =
          match !initial_window_pos_ref with
          | Some (x, y) -> (Some x, Some y)
          | None ->
              if !secondary_window_ref then
                match saved_x, saved_y with
                | Some x, Some y ->
                    let off = 36 + (Unix.getpid () mod 5) * 24 in
                    let w = if saved_w > 0 then saved_w else 580 in
                    let h = if saved_h > 0 then saved_h else 873 in
                    let nx = x + off and ny = y + off in
                    if window_pos_on_screen ~x:nx ~y:ny ~w ~h then
                      (Some nx, Some ny)
                    else (saved_x, saved_y)
                | _ -> (saved_x, saved_y)
              else (saved_x, saved_y)
        in
        (if saved_w > 0 && saved_h > 0 then begin
           let old_sdl_w, old_sdl_h = Tsdl.Sdl.get_window_size win in
           let old_lw = max 1 (logical_width_of_sdl old_sdl_w) in
           let old_lh = max 1 (logical_height_of_sdl old_sdl_h) in
           let target_sdl_w = sdl_width_for_logical saved_w old_sdl_w old_lw in
           let target_sdl_h = sdl_height_for_logical saved_h old_sdl_h old_lh in
           (match saved_x, saved_y with
            | Some x, Some y
              when window_pos_on_screen ~x ~y ~w:saved_w ~h:saved_h ->
                set_window_pos_exact_named win ~x ~y
            | _ -> ());
           set_window_size_exact win ~w:target_sdl_w ~h:target_sdl_h;
           Bogue__B_layout.resize_from_window ~flip:false (Obj.magic layout);
           let actual_w = Layout.width layout in
           let actual_h = Layout.height layout in
           if actual_w <> saved_w || actual_h <> saved_h then begin
             Layout.set_size ~keep_resize:true ~check_window:false layout
               ~w:saved_w ~h:saved_h;
             apply_window_layout saved_w saved_h
           end else
             apply_window_layout actual_w actual_h;
           (match !engine_canvas with
            | Some c -> Widget.update (Engine.widget c)
            | None -> ())
         end);
        if saved_fs then begin
          if not state.fullscreen then toggle_fullscreen ~reflow:false ();
          finish_restore ()
        end else if saved_max then begin
          Tsdl.Sdl.maximize_window win;
          ignore (Timeout.add 220 (fun () ->
            (try
               Bogue__B_layout.resize_from_window ~flip:false (Obj.magic layout);
               apply_window_layout (Layout.width layout) (Layout.height layout);
               (match !engine_canvas with
                | Some c -> Widget.update (Engine.widget c)
                | None -> ())
             with _ -> ());
            finish_restore ()))
        end else
          finish_restore ()
    | _ -> finish_restore ()
  in
  restore_window_state_ref := restore_window_state;
  (* 顶层 resize 不会被 Bogue 调用（set_size 不会触发自身的 resize），
     因此把重排挂在正文行上：根布局每次缩放都会先调用它的 resize。 *)
  Layout.on_resize body_row (fun () ->
    apply_window_layout (Layout.width layout) (Layout.height layout));
  (* refresh_toc 替换目录房间后，按当前窗口尺寸重新定位所有正文部件 *)
  relayout_ref := (fun () ->
    apply_window_layout (Layout.width layout) (Layout.height layout));

  (* ── 拖动左侧分隔线调整目录栏宽度 ──
     拖动开始后 Bogue 会把后续事件都发给按下时的部件；但松开鼠标时若指针
     已离开分隔线，button_up 不会送达该部件。因此用 30ms 定时器轮询全局
     鼠标位置和左键状态，松开即结束。拖动期间保持现有排版，只即时改变
     各栏尺寸（正文按现有分页显示，新增/裁掉的部分自然露出或裁切）；
     松开后再防抖执行一次全书重排，更新正文换行、页码和总页数。 *)
  let drag_start_x = ref 0 in
  let drag_start_w = ref 0 in
  let drag_timer : Timeout.t option ref = ref None in
  let stop_drag () =
    (match !drag_timer with Some t -> Timeout.cancel t | None -> ());
    drag_timer := None
  in
  let left_button_pressed () =
    let m, _ = Tsdl.Sdl.get_mouse_state () in
    Int32.logand m Tsdl.Sdl.Button.lmask = Tsdl.Sdl.Button.lmask
  in
  let rec drag_tick () =
    if left_button_pressed () then begin
      let x, _ = Mouse.pos () in
      let w = !drag_start_w + (x - !drag_start_x) in
      let w = max Styles.min_sidebar_width
                (min Styles.max_sidebar_width w) in
      if w <> state.left_width then begin
        state.left_width <- w;
        !relayout_ref ();
        (* 布局几何已更新，但 Bogue 不会自动重绘；请求重绘让各栏
           在拖动过程中立即跟随（正文仍保持现有分页，不重排） *)
        Widget.update splitter_widget
      end;
      drag_timer := Some (Timeout.add 30 drag_tick)
    end else begin
      stop_drag ();
      splitter_dragging := false;
      (* 松开后做一次全书重排，保证页码/总页数与新宽度一致 *)
      schedule_reflow ();
      save_ui_state ()
    end
  in
  Widget.add_connection splitter_widget
    (Widget.connect_main splitter_widget splitter_widget
       (fun _ _ _ ->
         let x, _ = Mouse.pos () in
         splitter_dragging := true;
         (* 取消拖动前已经排队、尚未执行的全书重排 *)
         (match !resize_timeout with
          | Some t -> Timeout.cancel t; resize_timeout := None
          | None -> ());
         drag_start_x := x;
         drag_start_w := state.left_width;
         stop_drag ();
         drag_timer := Some (Timeout.add 30 drag_tick))
       Trigger.buttons_down);
  (* 悬停时显示左右调整光标，并加深分隔线以提示可拖动 *)
  (match Tsdl.Sdl.create_system_cursor Tsdl.Sdl.System_cursor.size_we with
   | Ok c -> Widget.set_cursor splitter_widget (Some c)
   | Error _ -> ());
  let splitter_box = Widget.get_box splitter_widget in
  let splitter_hover = ref false in
  let set_splitter_color rgb =
    Box.set_style splitter_box (Style.of_bg (Style.opaque_bg rgb));
    Widget.update splitter_widget
  in
  Widget.add_connection splitter_widget
    (Widget.connect_main splitter_widget splitter_widget
       (fun _ _ _ -> splitter_hover := true; set_splitter_color (splitter_hover_rgb ()))
       [Trigger.mouse_enter]);
  Widget.add_connection splitter_widget
    (Widget.connect_main splitter_widget splitter_widget
       (fun _ _ _ -> splitter_hover := false; set_splitter_color (splitter_base_rgb ()))
       [Trigger.mouse_leave]);

  (* ── 拖动右侧分隔线调整笔记栏宽度 ──
     拖动向左扩大笔记栏，向右缩小；拖动期间即时按新宽度重建笔记栏
     （保留滚动位置），正文保持当前分页，松开后防抖做一次全书重排。 *)
  let rec right_drag_tick () =
    if left_button_pressed () then begin
      let x, _ = Mouse.pos () in
      let w = !drag_start_w + (!drag_start_x - x) in
      let w = max Styles.min_sidebar_width
                (min Styles.max_sidebar_width w) in
      if w <> state.right_width then begin
        state.right_width <- w;
        notes_width_ref := w;
        !refresh_notes_ref ();
        Widget.update rsplitter_widget
      end;
      drag_timer := Some (Timeout.add 30 right_drag_tick)
    end else begin
      stop_drag ();
      splitter_dragging := false;
      schedule_reflow ();
      save_ui_state ()
    end
  in
  Widget.add_connection rsplitter_widget
    (Widget.connect_main rsplitter_widget rsplitter_widget
       (fun _ _ _ ->
         let x, _ = Mouse.pos () in
         splitter_dragging := true;
         (match !resize_timeout with
          | Some t -> Timeout.cancel t; resize_timeout := None
          | None -> ());
         drag_start_x := x;
         drag_start_w := state.right_width;
         stop_drag ();
         drag_timer := Some (Timeout.add 30 right_drag_tick))
       Trigger.buttons_down);
  (match Tsdl.Sdl.create_system_cursor Tsdl.Sdl.System_cursor.size_we with
   | Ok c -> Widget.set_cursor rsplitter_widget (Some c)
   | Error _ -> ());
  let rsplitter_box = Widget.get_box rsplitter_widget in
  let rsplitter_hover = ref false in
  let set_rsplitter_color rgb =
    Box.set_style rsplitter_box (Style.of_bg (Style.opaque_bg rgb));
    Widget.update rsplitter_widget
  in
  Widget.add_connection rsplitter_widget
    (Widget.connect_main rsplitter_widget rsplitter_widget
       (fun _ _ _ -> rsplitter_hover := true; set_rsplitter_color (splitter_hover_rgb ()))
       [Trigger.mouse_enter]);
  Widget.add_connection rsplitter_widget
    (Widget.connect_main rsplitter_widget rsplitter_widget
       (fun _ _ _ -> rsplitter_hover := false; set_rsplitter_color (splitter_base_rgb ()))
       [Trigger.mouse_leave]);
  apply_chrome_theme_ref := (fun () ->
    Box.set_style (Widget.get_box menu_line_widget)
      (Style.of_bg (Style.opaque_bg (chrome_line_rgb ())));
    set_splitter_color
      (if !splitter_hover then splitter_hover_rgb () else splitter_base_rgb ());
    set_rsplitter_color
      (if !rsplitter_hover then splitter_hover_rgb () else splitter_base_rgb ());
    Widget.update menu_line_widget);

  (* 状态栏在正文行之后才被 Bogue 缩放，回调在其内置缩放之后执行 *)
  Layout.on_resize statusbar (fun () ->
    let w = Layout.width layout in
    let h = !status_height_ref in
    Layout.set_size ~keep_resize:true ~check_window:false
      statusbar ~w ~h;
    Layout.setx ~keep_resize:true statusbar 0;
    Layout.sety ~keep_resize:true statusbar (Layout.height layout - h);
    Layout.set_size ~keep_resize:true ~check_window:false
      status_label_room ~w ~h;
    Layout.setx ~keep_resize:true status_label_room 0;
    Layout.sety ~keep_resize:true status_label_room 0);
  (* 启动时先按当前窗口尺寸套用一次，保证 engine 画布与阅读区一致 *)
  apply_window_layout (Layout.width layout) (Layout.height layout);
  (* 若初始画布尺寸恰好与最终一致（不会走 apply_window_layout 的防抖重排分支），
     仍需按默认 A4 内容区尺寸对已有书籍重新排版一次 *)
  (match !resize_timeout with
   | None when !engine_pages <> [] -> schedule_reflow ()
   | _ -> ());
