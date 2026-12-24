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

(* ── Engine state ── *)
let engine_font : Engine.font option ref = ref None
let engine_canvas : Engine.canvas option ref = ref None
let engine_pages : Engine.page list ref = ref []
let engine_cur_page : int ref = ref 0
(* 固定版式文档（PDF/CBZ 等）模式；engine_pages 用空页占位数与页数一致 *)
let fixed_mode_ref : bool ref = ref false
let fixed_page_count_ref : int ref = ref 0
let fixed_fit_ref : Engine.page_fit ref = ref Engine.Fit_page
let fixed_render_path_ref : string ref = ref ""
let fixed_view_rect_ref : Engine.fixed_render_rect option ref = ref None
(* 相邻页预渲染：当前页渲染完成后延迟预取前后页到 Reader 磁盘缓存 *)
let fixed_prefetch_timeout_ref : Bogue.Timeout.t option ref = ref None
let fixed_prefetch_token_ref :
    (int * int * int * string * int * string * string) option ref = ref None
let cancel_fixed_prefetch () =
  (match !fixed_prefetch_timeout_ref with
   | Some t -> (try Bogue.Timeout.cancel t with _ -> ()); fixed_prefetch_timeout_ref := None
   | None -> ());
  fixed_prefetch_token_ref := None
(* 缩放平滑预览：先用旧分辨率页面缩放显示，再延迟同步请求高清页 *)
let fixed_highres_timeout_ref : Bogue.Timeout.t option ref = ref None
let fixed_highres_token_ref :
    (int * int * int * string * int * string * int * int) option ref = ref None
let fixed_force_highres_ref = ref false
let fixed_render_page_ref = ref (-1)
(* 当前 fixed_render_path_ref 实际图片的分辨率与主题：小幅放大(<50%)可直接复用旧图缩放，避免首次放大卡顿 *)
let fixed_last_actual_dims_ref : (int * int * int * string) option ref = ref None
(* 连续滚动/双页模式：记录每页最近一次实际渲染的图片 (路径, 请求宽, 请求高, 主题标签)，
   缩放时先用旧图缩放预览，再延迟渲染高清页，避免新页首次缩放卡顿 *)
let fixed_page_last_render :
    (int, string * int * int * string) Hashtbl.t = Hashtbl.create 32
let fixed_render_cur_ref : (unit -> unit) ref = ref (fun () -> ())
let cancel_fixed_highres () =
  (match !fixed_highres_timeout_ref with
   | Some t -> (try Bogue.Timeout.cancel t with _ -> ()); fixed_highres_timeout_ref := None
   | None -> ());
  fixed_highres_token_ref := None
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
(* ── 固定版式图形标注：手写笔迹 / 箭头 / 矩形 / 图章 ── *)
type drawing_kind =
  | Dk_ink of (float * float) list
  | Dk_arrow of float * float * float * float
  | Dk_rect of float * float * float * float
  | Dk_stamp of float * float * string * float
type drawing_info = {
  di_id : int option;
  di_page : int;              (* 0-based 页索引 *)
  di_kind : drawing_kind;
  di_color : int * int * int;
  di_width : float;           (* 页面短边归一化线宽 *)
}
type drawing_drag_mode =
  | Drawing_move
  | Drawing_resize of int * int
let all_annotations_ref : Db.annotation list ref = ref []
(* 草稿：新建笔迹/形状或拖动移动/缩放中的实时预览 *)
let drawing_draft_ref : drawing_info option ref = ref None
(* 正在拖动的已有标注 id：隐藏原位置，仅显示草稿 *)
let drawing_drag_id_ref : int option ref = ref None
(* 当前选中的图形标注（显示四角缩放手柄） *)
let selected_drawing_id_ref : int option ref = ref None
let default_drawing_color = (229, 57, 53)
let default_drawing_color_hex = "#E53935"
let default_ink_width = 0.004
let default_shape_width = 0.0035
let stamp_default_size = 0.075
(* PDF 阅读工具栏与视图状态（仅 PDF 显示工具栏按钮） *)
let pdf_mode_ref : bool ref = ref false
let fixed_tool_ref :
    [ `Select | `Hand | `Region | `Ink | `Arrow | `Rect | `Stamp ] ref =
  ref `Select
let fixed_rotation_ref : int ref = ref 0
let fixed_zoom_ref : float ref = ref 1.0
let fixed_pan_x_ref : float ref = ref 0.0
let fixed_pan_y_ref : float ref = ref 0.0
let reader_widget_ref : Bogue.Widget.t option ref = ref None
let pdf_hand_cursor = lazy (
  match Tsdl.Sdl.create_system_cursor Tsdl.Sdl.System_cursor.hand with
  | Ok c -> Some c
  | Error _ -> None)
let pdf_region_cursor = lazy (
  match Tsdl.Sdl.create_system_cursor Tsdl.Sdl.System_cursor.crosshair with
  | Ok c -> Some c
  | Error _ -> None)
let document_mode_changed_ref : (unit -> unit) ref = ref (fun () -> ())
let ensure_pdf_toolbar_ref : (unit -> unit) ref = ref (fun () -> ())
(* 连续垂直滚动模式（仅 PDF 固定版式使用） *)
type continuous_page_geom = {
  cg_x : float;
  cg_top : float;   (* 未滚动时页面顶边在内容坐标系中的 y *)
  cg_w : float;
  cg_h : float;
  cg_scale : float; (* 页面 point -> 画布逻辑像素缩放系数 *)
}
(* 固定版式链接缓存：页索引(1-based) -> 链接数组；换书时清空 *)
let fixed_links_cache : (int, Book_format.fixed_link array) Hashtbl.t =
  Hashtbl.create 16
let clear_fixed_links_cache () = Hashtbl.clear fixed_links_cache
(* 本次会话内记住已验证的加密 PDF 密码（仅内存，不写入磁盘） *)
let pdf_password_session : (string, string) Hashtbl.t = Hashtbl.create 4
(* 本次会话内已确认无需密码即可打开的 PDF 路径；切换标签时无需重复探测 *)
let pdf_verified_session : (string, unit) Hashtbl.t = Hashtbl.create 8
(* build_layout 安装：供启动时加密 PDF 弹出密码框后复用正常打开流程 *)
let open_book_from_path_ref : (string -> unit) option ref = ref None
(* build_layout 安装：用户主动打开文件/最近文件/拖放文件时在新标签页中打开 *)
let open_in_new_tab_ref : (string -> unit) option ref = ref None
(* 新建独立窗口（新进程，共享同一 SQLite/WAL 数据） *)
(* 当前进程是否为新开的次要窗口（启动时错开窗口位置、不恢复最大化/全屏） *)
let secondary_window_ref : bool ref = ref false
(* 命令行指定新窗口初始位置（逻辑屏幕坐标；用于拖出标签时新窗口跟随鼠标落点） *)
let initial_window_pos_ref : (int * int) option ref = ref None
(* 多标签页状态：同一窗口内切换标签时仅保留当前书籍在内存中，
   切到其它标签会按路径重新打开并恢复该书上次阅读位置/PDF 视图状态 *)
type reader_tab = {
  tab_id : int;
  mutable tab_path : string;
  mutable tab_title : string;
}
let reader_tabs_ref : reader_tab list ref = ref []
let active_tab_id_ref : int ref = ref (-1)
let next_tab_id_ref : int ref = ref 1
let refresh_tabs_bar_ref : (unit -> unit) ref = ref (fun () -> ())
let new_tab_dialog_ref : (unit -> unit) ref = ref (fun () -> ())
let fixed_continuous_ref : bool ref = ref false
(* PDF 双页并排模式（与连续滚动互斥） *)
let fixed_spread_ref : bool ref = ref false
type spread_page_geom = {
  spg_index : int;
  spg_x : float;
  spg_y : float;
  spg_w : float;
  spg_h : float;
}
let fixed_spread_geom_ref : spread_page_geom array ref = ref [||]
let spread_gap = 10.0
let continuous_scroll_ref : float ref = ref 0.0
let continuous_scroll_pending_ref : int option ref = ref None
let fixed_page_sizes_ref : (float * float) array ref = ref [||]
let fixed_continuous_geom_ref : continuous_page_geom array ref = ref [||]
let continuous_gap = 12.0
let continuous_margin = 8.0
let continuous_last_canvas_ref : (int * int) option ref = ref None
let kernel_ref : Kernel.t option ref = ref None
let db_ref : Db.t option ref = ref None

let ensure_fixed_page_sizes () : (float * float) array =
  let n = List.length !engine_pages in
  if n <= 0 then [||]
  else if Array.length !fixed_page_sizes_ref = n then !fixed_page_sizes_ref
  else begin
    let raw_sizes =
      match !kernel_ref with
      | Some kernel ->
          (match Kernel.request kernel "Reader" "get_fixed_page_sizes" with
           | Some raw when raw <> "" ->
               String.split_on_char ';' raw
               |> List.map (fun part ->
                    match String.split_on_char ',' part with
                    | [a; b] ->
                        (match float_of_string_opt a, float_of_string_opt b with
                         | Some w, Some h when w > 0.0 && h > 0.0 -> (w, h)
                         | _ -> (595.0, 842.0))
                    | _ -> (595.0, 842.0))
               |> Array.of_list
           | _ -> [||])
      | None -> [||]
    in
    let sizes =
      if Array.length raw_sizes = n then raw_sizes
      else Array.make n (595.0, 842.0)
    in
    fixed_page_sizes_ref := sizes;
    sizes
  end

let continuous_geometry () : continuous_page_geom array * float =
  match !engine_canvas with
  | None -> ([||], 0.0)
  | Some canvas ->
      let sizes = ensure_fixed_page_sizes () in
      let n = Array.length sizes in
      if n = 0 then ([||], 0.0)
      else begin
        let cw = float (max 1 canvas.Engine.width) in
        let ch = float (max 1 canvas.Engine.height) in
        let rot = ((!fixed_rotation_ref mod 360) + 360) mod 360 in
        let rotated = rot = 90 || rot = 270 in
        let geoms = Array.make n {
          cg_x = 0.0; cg_top = 0.0; cg_w = 1.0; cg_h = 1.0; cg_scale = 1.0;
        } in
        let y = ref continuous_margin in
        Array.iteri (fun i (w_pt, h_pt) ->
          let rw, rh =
            if rotated then (h_pt, w_pt) else (w_pt, h_pt)
          in
          let rw = max 1.0 rw and rh = max 1.0 rh in
          let base = min (cw /. rw) (ch /. rh) in
          let scale =
            match !fixed_fit_ref with
            | Engine.Fit_page -> base
            | Engine.Fit_width -> cw /. rw
            | Engine.Fit_actual -> 1.0
            | Engine.Fit_zoom z -> base *. max 0.05 (min 16.0 z)
          in
          let dw = max 1.0 (rw *. scale) in
          let dh = max 1.0 (rh *. scale) in
          let x = (cw -. dw) /. 2.0 +. !fixed_pan_x_ref in
          geoms.(i) <- {
            cg_x = x; cg_top = !y; cg_w = dw; cg_h = dh; cg_scale = scale;
          };
          y := !y +. dh +. continuous_gap
        ) sizes;
        let total_h = !y -. continuous_gap +. continuous_margin in
        (geoms, total_h)
      end

(* ── 双页并排布局（按 2 页一组：0-1、2-3 ...） ── *)

let spread_visible_pages () : (int * int option) option =
  let n = if !fixed_mode_ref then !fixed_page_count_ref else 0 in
  if n <= 0 then None
  else begin
    let cur = max 0 (min (n - 1) !engine_cur_page) in
    let left = (cur / 2) * 2 in
    let right = if left + 1 < n then Some (left + 1) else None in
    Some (left, right)
  end

type spread_metrics = {
  sm_pages : (int * float * float) list;  (* (0-based 页索引, 显示宽, 显示高) *)
  sm_base_scale : float;
  sm_scale : float;
  sm_total_dw : float;
  sm_max_dh : float;
}

(** 计算双页并排的显示尺寸（不含平移）；页面尺寸单位 pt，按旋转后的宽高比适配画布 *)
let spread_metrics () : spread_metrics option =
  match !engine_canvas, spread_visible_pages () with
  | Some canvas, Some (left, right) ->
      let cw = float (max 1 canvas.Engine.width) in
      let ch = float (max 1 canvas.Engine.height) in
      let rot = ((!fixed_rotation_ref mod 360) + 360) mod 360 in
      let rotated = rot = 90 || rot = 270 in
      let sizes = ensure_fixed_page_sizes () in
      let page_wh i =
        let w_pt, h_pt =
          if i >= 0 && i < Array.length sizes then sizes.(i)
          else (595.0, 842.0)
        in
        let w_pt = max 1.0 w_pt and h_pt = max 1.0 h_pt in
        if rotated then (h_pt, w_pt) else (w_pt, h_pt)
      in
      let lw, lh = page_wh left in
      let has_right, rw, rh =
        match right with
        | Some r ->
            let rw, rh = page_wh r in
            (true, rw, rh)
        | None -> (false, 0.0, 0.0)
      in
      let total_rw = lw +. (if has_right then spread_gap +. rw else 0.0) in
      let max_rh = max lh rh in
      let base_scale =
        min (cw /. max 1.0 total_rw) (ch /. max 1.0 max_rh)
      in
      let scale =
        match !fixed_fit_ref with
        | Engine.Fit_page -> base_scale
        | Engine.Fit_width -> cw /. max 1.0 total_rw
        | Engine.Fit_actual -> base_scale *. 2.0
        | Engine.Fit_zoom z ->
            base_scale *. max 0.05 (min 16.0 z)
      in
      let dw_l = lw *. scale and dh_l = lh *. scale in
      let pages =
        match right with
        | Some r ->
            let dw_r = rw *. scale and dh_r = rh *. scale in
            [(left, dw_l, dh_l); (r, dw_r, dh_r)]
        | None -> [(left, dw_l, dh_l)]
      in
      let total_dw =
        match List.rev pages with
        | (_, dw_r, _) :: _ -> dw_l +. (if has_right then spread_gap +. dw_r else 0.0)
        | [] -> dw_l
      in
      let max_dh =
        List.fold_left (fun acc (_, _, dh) -> max acc dh) 0.0 pages
      in
      Some {
        sm_pages = pages;
        sm_base_scale = base_scale;
        sm_scale = scale;
        sm_total_dw = total_dw;
        sm_max_dh = max_dh;
      }
  | _ -> None

(** 当前双页并排的每页画布矩形（应用平移偏移） *)
let spread_geometry () : spread_page_geom array =
  match spread_metrics (), !engine_canvas with
  | Some m, Some canvas ->
      let cw = float (max 1 canvas.Engine.width) in
      let ch = float (max 1 canvas.Engine.height) in
      let base_x, base_y =
        match !fixed_fit_ref with
        | Engine.Fit_width -> (!fixed_pan_x_ref, !fixed_pan_y_ref)
        | _ ->
            ((cw -. m.sm_total_dw) /. 2.0 +. !fixed_pan_x_ref,
             (ch -. m.sm_max_dh) /. 2.0 +. !fixed_pan_y_ref)
      in
      let n = List.length m.sm_pages in
      let x = ref base_x in
      let acc = ref [] in
      List.iteri (fun k (idx, dw, dh) ->
        acc := {
          spg_index = idx;
          spg_x = !x;
          spg_y = base_y;
          spg_w = max 1.0 dw;
          spg_h = max 1.0 dh;
        } :: !acc;
        x := !x +. dw +. (if k < n - 1 then spread_gap else 0.0)
      ) m.sm_pages;
      Array.of_list (List.rev !acc)
  | _ -> [||]

let fixed_reset_pan () =
  fixed_pan_x_ref := 0.0;
  fixed_pan_y_ref := 0.0

let fixed_clamp_pan () =
  if !fixed_spread_ref && !pdf_mode_ref && not !fixed_continuous_ref then begin
    match spread_metrics (), !engine_canvas with
    | Some m, Some canvas ->
        let cw = float (max 1 canvas.Engine.width) in
        let ch = float (max 1 canvas.Engine.height) in
        (match !fixed_fit_ref with
         | Engine.Fit_width ->
             fixed_pan_x_ref := 0.0;
             let max_y = max 0.0 (m.sm_max_dh -. ch) in
             fixed_pan_y_ref := max (-.max_y) (min 0.0 !fixed_pan_y_ref)
         | _ ->
             let max_x = max 0.0 (m.sm_total_dw -. cw) /. 2.0 in
             let max_y = max 0.0 (m.sm_max_dh -. ch) /. 2.0 in
             fixed_pan_x_ref := max (-.max_x) (min max_x !fixed_pan_x_ref);
             fixed_pan_y_ref := max (-.max_y) (min max_y !fixed_pan_y_ref))
    | _ -> fixed_pan_x_ref := 0.0; fixed_pan_y_ref := 0.0
  end else if !fixed_continuous_ref && !pdf_mode_ref then begin
    fixed_pan_y_ref := 0.0;
    match !engine_canvas with
    | None -> fixed_pan_x_ref := 0.0
    | Some c ->
        let geoms, _ = continuous_geometry () in
        let max_w =
          Array.fold_left (fun m g -> max m g.cg_w) 0.0 geoms
        in
        let cw = float (max 1 c.Engine.width) in
        let max_x = max 0.0 ((max_w -. cw) /. 2.0) in
        fixed_pan_x_ref := max (-.max_x) (min max_x !fixed_pan_x_ref)
  end else
  match !engine_canvas, !fixed_view_rect_ref with
  | Some c, Some r ->
      let cw = max 1 c.Engine.width in
      let ch = max 1 c.Engine.height in
      (match !fixed_fit_ref with
       | Engine.Fit_width ->
           fixed_pan_x_ref := 0.0;
           let max_y = max 0.0 (r.Engine.fx_h -. float ch) in
           fixed_pan_y_ref := max (-.max_y) (min 0.0 !fixed_pan_y_ref)
       | _ ->
           let max_x = max 0.0 (r.Engine.fx_w -. float cw) /. 2.0 in
           let max_y = max 0.0 (r.Engine.fx_h -. float ch) /. 2.0 in
           fixed_pan_x_ref := max (-.max_x) (min max_x !fixed_pan_x_ref);
           fixed_pan_y_ref := max (-.max_y) (min max_y !fixed_pan_y_ref))
  | _ -> ()

let update_reader_cursor () =
  match !reader_widget_ref with
  | None -> ()
  | Some w ->
      if !fixed_mode_ref && !fixed_tool_ref = `Hand then
        (match Lazy.force pdf_hand_cursor with
         | Some c -> (try Bogue.Widget.set_cursor w (Some c) with _ -> ())
         | None -> ())
      else if !fixed_mode_ref
              && (match !fixed_tool_ref with
                  | `Region | `Ink | `Arrow | `Rect | `Stamp -> true
                  | _ -> false) then
        (match Lazy.force pdf_region_cursor with
         | Some c -> (try Bogue.Widget.set_cursor w (Some c) with _ -> ())
         | None -> ())
      else
        (try Bogue.Widget.set_cursor w None with _ -> ())
let statusbar_room : Bogue.Layout.t option ref = ref None
let status_canvas_ref : Engine.canvas option ref = ref None
let status_font_ref : Engine.font option ref = ref None
let status_text_ref : string ref = ref ""
let status_width_ref : int ref = ref 1200
let status_height_ref : int ref = ref Styles.statusbar_height

(** 前向声明：状态栏/目录行数变化后按当前窗口尺寸重新套用布局 *)
let relayout_ref : (unit -> unit) ref = ref (fun () -> ())
let reader_room : Bogue.Layout.t option ref = ref None
let toc_room : Bogue.Layout.t option ref = ref None

(* ── 右侧笔记栏状态 ── *)
let notes_room : Bogue.Layout.t option ref = ref None
let notes_panel_height : int ref = ref 480
let notes_width_ref : int ref = ref Styles.default_rightbar_width
(* 笔记列表滚动偏移（Bogue clip 的 voffset，<=0）；重建笔记栏时恢复滚动位置 *)
let notes_scroll_ref : int ref = ref 0
(* 被折叠的笔记/高亮卡片 id；只显示标题行，折叠状态在本次运行内保留 *)
let collapsed_note_ids : (int, unit) Hashtbl.t = Hashtbl.create 32
let collapsed_highlight_ids : (int, unit) Hashtbl.t = Hashtbl.create 32
(* 笔记栏筛选：全部 / 高亮 / 普通笔记 / 区域批注 *)
type notes_filter = Notes_filter_all | Notes_filter_highlights
                   | Notes_filter_notes | Notes_filter_regions
let notes_filter_ref : notes_filter ref = ref Notes_filter_all
(* 前向声明：页码变化/笔记增删后重建右侧笔记栏 *)
let refresh_notes_ref : (unit -> unit) ref = ref (fun () -> ())
(* 前向声明：高亮/笔记操作时展开右侧笔记栏（若之前被收起） *)
let ensure_notes_visible_ref : (unit -> unit) ref = ref (fun () -> ())
(* 前向声明：搜索时展开左侧栏（若之前被收起） *)
let ensure_toc_visible_ref : (unit -> unit) ref = ref (fun () -> ())
let is_left_sidebar_visible_ref : (unit -> bool) ref = ref (fun () -> true)
let hide_toc_if_visible_ref : (unit -> unit) ref = ref (fun () -> ())
(* 前向声明：跳转到指定页（笔记条目点击跳转用） *)
let go_page_abs_ref : (int -> unit) ref = ref (fun _ -> ())
(* 前向声明：当前页变化后更新左栏缩略图高亮并保持当前页可见 *)
let thumbnails_page_changed_ref : (unit -> unit) ref = ref (fun () -> ())
let bookmarks_page_changed_ref : (unit -> unit) ref = ref (fun () -> ())
let toggle_menubar_ref : (unit -> unit) ref = ref (fun () -> ())
let toggle_fullscreen_ref : (unit -> unit) ref = ref (fun () -> ())
let toggle_sidebar_ref : ([ `Left | `Right ] -> unit) ref = ref (fun _ -> ())
let toggle_toolbar_ref : (unit -> unit) ref = ref (fun () -> ())
let toggle_statusbar_ref : (unit -> unit) ref = ref (fun () -> ())
let toggle_tabs_ref : (unit -> unit) ref = ref (fun () -> ())
let toggle_zen_ref : (unit -> unit) ref = ref (fun () -> ())
(* 禅模式：临时隐藏标题栏以外的所有视图（标签栏/工具栏/状态栏/目录栏/笔记栏/菜单栏），
   等效于把 F5–F10 的视图逐个隐藏；退出时恢复原视图开关与窗口位置尺寸 *)
let zen_mode_ref : bool ref = ref false
(* 禅模式是否同时隐藏标题栏（窗口收拢到只剩正文内容） *)
let zen_titlebar_hidden_ref : bool ref = ref false
(* 窗口/视图状态持久化：build_layout 安装实现，run_app 在窗口就绪后恢复 *)
let save_ui_state_ref : (unit -> unit) ref = ref (fun () -> ())
let restore_window_state_ref : (unit -> unit) ref = ref (fun () -> ())
let print_pages_ref : (unit -> unit) ref = ref (fun () -> ())
(* 在线翻译：目标语言设置（auto/zh-CN/en/...）、服务配置与右键菜单触发回调 *)
let translate_target_ref : string ref = ref "auto"
(* 自定义/更多语言按钮记住的语言；单击选中它，双击打开语言选择面板 *)
let translate_custom_target_ref : string ref = ref "auto"
(* 翻译结果弹窗的在位重新翻译状态：active 表示结果弹窗当前可见；切换弹窗/打开语言面板时
   switching 为 true，避免关闭旧弹窗时误取消进行中的请求；结果在弹窗被临时遮盖时暂存 *)
let translate_result_active_ref = ref false
let translate_result_switching_ref = ref false
let translate_result_stash_ref :
    (int * string * Translate.translation) option ref = ref None
let translate_provider_ref : string ref = ref "google"
let translate_deepl_key_ref : string ref = ref ""
let translate_openai_key_ref : string ref = ref ""
let translate_openai_base_ref : string ref =
  ref Translate.default_config.base_url
let translate_openai_model_ref : string ref =
  ref Translate.default_config.model
let current_translate_config () : Translate.provider_config =
  let provider = Translate.normalize_provider !translate_provider_ref in
  let api_key =
    match provider with
    | "deepl" -> !translate_deepl_key_ref
    | "openai" -> !translate_openai_key_ref
    | _ -> ""
  in
  { Translate.provider = provider;
    api_key = api_key;
    base_url = !translate_openai_base_ref;
    model = !translate_openai_model_ref }
let start_translation_ref : (int * int * int -> unit) ref = ref (fun _ -> ())
let translate_request_gen = ref 0
let ui_state_ready_ref = ref false

(* Windows 标题栏深色模式与自绘标题栏（win_dark_title.c） *)
external set_dark_titlebar : bool -> bool = "caml_set_dark_titlebar"
external enable_custom_titlebar : int -> int -> bool = "caml_enable_custom_titlebar"
external titlebar_window_ready : unit -> bool = "caml_titlebar_window_ready"
external set_window_exact_size : int -> int -> bool = "caml_set_window_exact_size"
external get_window_pos_x : unit -> int = "caml_get_window_pos_x"
external get_window_pos_y : unit -> int = "caml_get_window_pos_y"
external set_window_pos_exact : int -> int -> bool = "caml_set_window_pos_exact"
(* 全屏进入/退出：返回打包的客户端逻辑尺寸 (w lsl 16 lor h)，失败返回 -1 *)
external enter_fullscreen : unit -> int = "caml_enter_fullscreen"
external exit_fullscreen : unit -> int = "caml_exit_fullscreen"
(* 用系统默认浏览器/邮件客户端打开外部链接（Windows 使用 ShellExecuteW） *)
external open_url_system : string -> bool = "caml_open_url"
(* SDL2 拖放文件监听（sdl_drop_stub.c） *)
external init_drop_watch : unit -> bool = "caml_init_drop_watch"
external poll_drop_file : unit -> string = "caml_poll_drop_file"
(* 系统打印（win_print_stub.c）：1 成功，-1 取消，0 失败 *)
external print_bitmap_files : string array -> string -> int = "caml_print_bitmap_files"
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

let titlebar_obj_ref : Title_bar.t option ref = ref None
let titlebar_room_ref : Bogue.Layout.t option ref = ref None
let custom_titlebar_active_ref = ref false

let clamp_byte v = max 0 (min 255 v)
let rgb_is_dark ((r, g, b) : int * int * int) = r + g + b < 360
let rgb_luminance ((r, g, b) : int * int * int) =
  0.299 *. float r +. 0.587 *. float g +. 0.114 *. float b
let readable_text_rgb ((r, g, b) : int * int * int) : int * int * int =
  if rgb_luminance (r, g, b) < 150.0 then (255, 255, 255) else (24, 24, 24)
let rgb_shift ((r, g, b) : int * int * int) d =
  (clamp_byte (r + d), clamp_byte (g + d), clamp_byte (b + d))
let rgb_mix ((r1, g1, b1) : int * int * int)
    ((r2, g2, b2) : int * int * int) t =
  let f x y = clamp_byte (int_of_float (float x *. t +. float y *. (1. -. t) +. 0.5)) in
  (f r1 r2, f g1 g2, f b1 b2)

let hex_char_val c =
  match c with
  | '0' .. '9' -> Char.code c - Char.code '0'
  | 'a' .. 'f' -> Char.code c - Char.code 'a' + 10
  | 'A' .. 'F' -> Char.code c - Char.code 'A' + 10
  | _ -> -1

let parse_hex_color (s : string) : (int * int * int) option =
  let s = String.trim s in
  let s =
    if String.length s > 0 && s.[0] = '#'
    then String.sub s 1 (String.length s - 1)
    else s
  in
  if String.length s <> 6 then None
  else
    let v = Array.init 6 (fun i -> hex_char_val s.[i]) in
    if Array.exists (fun x -> x < 0) v then None
    else
      Some ((v.(0) * 16 + v.(1)), (v.(2) * 16 + v.(3)), (v.(4) * 16 + v.(5)))

let hex_of_rgb ((r, g, b) : int * int * int) =
  Printf.sprintf "#%02X%02X%02X" (clamp_byte r) (clamp_byte g) (clamp_byte b)

(** 通用色盘（自定义主题与高亮颜色共用）：10 列，包含灰阶、红/橙/黄、
    棕/肤色、绿、蓝、紫/粉及浅色高亮常用色 *)
let color_palette = [|
  (0,0,0); (26,26,26); (51,51,51); (77,77,77); (102,102,102);
  (128,128,128); (153,153,153); (179,179,179); (217,217,217); (255,255,255);
  (139,0,0); (178,34,34); (220,20,60); (255,69,0); (255,99,71);
  (255,140,0); (255,165,0); (255,215,0); (255,255,0); (255,250,205);
  (92,64,51); (139,69,19); (160,82,45); (205,133,63); (222,184,135);
  (245,222,179); (210,180,140); (192,160,128); (230,210,181); (250,235,215);
  (0,77,0); (0,100,0); (34,139,34); (46,139,87); (60,179,113);
  (107,142,35); (143,188,143); (144,238,144); (199,217,168); (230,242,214);
  (0,0,128); (0,0,139); (30,58,95); (47,79,79); (70,130,180);
  (100,149,237); (135,206,235); (173,216,230); (176,224,230); (224,242,247);
  (75,0,130); (106,90,205); (138,43,226); (147,112,219); (186,85,211);
  (218,112,214); (221,160,221); (255,182,193); (240,230,140); (232,183,165);
|]

let default_highlight_color = "#FFE066"

(** 当前/上次设置的高亮颜色：通过右键色块、色盘或「...」单击修改后更新并写入设置，
    之后新建的高亮（「高亮」按钮、样式按钮或单击「...」）与拖动划词预览都使用该颜色 *)
let current_highlight_color_ref = ref default_highlight_color

let normalize_highlight_color (color : string) : string option =
  match parse_hex_color color with
  | Some rgb -> Some (hex_of_rgb rgb)
  | None -> None

let current_highlight_color () : string =
  match normalize_highlight_color !current_highlight_color_ref with
  | Some c -> c
  | None -> default_highlight_color

let current_highlight_rgb () : int * int * int =
  match parse_hex_color (current_highlight_color ()) with
  | Some rgb -> rgb
  | None -> (255, 224, 102)

let remember_highlight_color (color : string) : string =
  let norm =
    match normalize_highlight_color color with
    | Some c -> c
    | None -> default_highlight_color
  in
  current_highlight_color_ref := norm;
  (match !db_ref with
   | Some db -> (try Db.save_setting db "highlight_color" norm with _ -> ())
   | None -> ());
  norm

(** 自定义颜色单独记住：只由色盘弹窗中的「自定义颜色」输入框应用更新并写入
    `custom_highlight_color`，右键预设色块和色盘网格色块都不会覆盖它 *)
let custom_highlight_color_ref : string option ref = ref None

let remember_custom_highlight_color (color : string) : string =
  let norm =
    match normalize_highlight_color color with
    | Some c -> c
    | None -> default_highlight_color
  in
  custom_highlight_color_ref := Some norm;
  (match !db_ref with
   | Some db -> (try Db.save_setting db "custom_highlight_color" norm with _ -> ())
   | None -> ());
  norm

let custom_highlight_color () : string =
  match !custom_highlight_color_ref with
  | Some c ->
      (match normalize_highlight_color c with
       | Some norm -> norm
       | None -> default_highlight_color)
  | None -> default_highlight_color

let custom_highlight_rgb () : int * int * int =
  match parse_hex_color (custom_highlight_color ()) with
  | Some rgb -> rgb
  | None -> (255, 224, 102)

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

let current_theme_mode () : [ `Light | `Dark | `Paper | `Ocean | `Forest | `Custom ] =
  match !kernel_ref with
  | Some k -> (Kernel.get_ctx k).Plugin_intf.theme
  | None -> `Light

(** 当前是否为深色主题 *)
let is_dark_mode () = current_theme_mode () = `Dark
let is_paper_mode () = current_theme_mode () = `Paper

(** 当前主题是否属于深色底色（用于下划线、弹窗遮罩等细节） *)
let theme_uses_dark_colors () =
  match current_theme_mode () with
  | `Dark | `Ocean | `Forest -> true
  | `Custom ->
      let (r, g, b) = (Styles.get_theme `Custom).Styles.bg_color in
      rgb_is_dark (r, g, b)
  | _ -> false

(** 菜单/工具栏/目录等界面框架的背景色 *)
let chrome_bg_rgb () =
  match current_theme_mode () with
  | `Dark -> (20, 20, 20)
  | `Paper -> (238, 229, 207)
  | `Ocean | `Forest | `Custom ->
      (Styles.get_theme (current_theme_mode ())).Styles.sidebar_bg
  | `Light -> (Styles.get_theme `Light).Styles.sidebar_bg
let chrome_line_rgb () =
  match current_theme_mode () with
  | `Dark -> (54, 54, 54)
  | `Paper -> (177, 163, 137)
  | `Ocean | `Forest | `Custom ->
      let th = Styles.get_theme (current_theme_mode ()) in
      rgb_mix th.Styles.text_color th.Styles.sidebar_bg 0.25
  | `Light -> (196, 214, 236)

let titlebar_colors_for_theme () =
  let bg = chrome_bg_rgb () in
  let fg = (Styles.get_theme (current_theme_mode ())).Styles.text_color in
  (bg, fg)

(** 同步窗口标题栏颜色：设置 DWM 深色属性（窗口边框/阴影），
    并更新自绘标题栏的主题配色 *)
let apply_titlebar_theme () =
  ignore (set_dark_titlebar (theme_uses_dark_colors ()));
  match !titlebar_obj_ref with
  | Some tb ->
      let (bg, fg) = titlebar_colors_for_theme () in
      Title_bar.set_theme tb ~bg ~fg
  | None -> ()
let splitter_base_rgb () =
  match current_theme_mode () with
  | `Dark -> (58, 58, 58)
  | `Paper -> (214, 202, 177)
  | `Ocean | `Forest | `Custom ->
      let th = Styles.get_theme (current_theme_mode ()) in
      rgb_shift th.Styles.sidebar_bg
        (if rgb_is_dark th.Styles.sidebar_bg then 22 else -18)
  | `Light -> (212, 223, 237)
let splitter_hover_rgb () =
  match current_theme_mode () with
  | `Dark -> (88, 88, 88)
  | `Paper -> (194, 180, 153)
  | `Ocean | `Forest | `Custom ->
      let th = Styles.get_theme (current_theme_mode ()) in
      rgb_shift th.Styles.sidebar_bg
        (if rgb_is_dark th.Styles.sidebar_bg then 38 else -34)
  | `Light -> (190, 205, 224)
(* 刷新分隔线等不随房间替换重建的界面框颜色 *)
let apply_chrome_theme_ref : (unit -> unit) ref = ref (fun () -> ())

(** 输入框（带边框）的背景样式，跟随主题 *)
let input_box_background () =
  let (bg, bd) =
    match current_theme_mode () with
    | `Dark -> ((36, 36, 36), (105, 105, 105))
    | `Paper -> ((252, 247, 236), (170, 155, 128))
    | `Ocean | `Forest | `Custom ->
        let th = Styles.get_theme (current_theme_mode ()) in
        (th.Styles.bg_color, rgb_mix th.Styles.text_color th.Styles.sidebar_bg 0.42)
    | `Light -> ((255, 255, 255), (165, 165, 165))
  in
  Bogue.Layout.style_bg
    (Bogue.Style.create
       ~background:(Bogue.Style.Solid (Bogue.Draw.opaque bg))
       ~border:(Bogue.Style.mk_border
                  (Bogue.Style.mk_line ~color:(Bogue.Draw.opaque bd) ~width:1 ()))
       ())

(* ── 本地主题文件（导出/导入） ── *)

let custom_theme_file_dir () : string =
  let dir = Filename.concat (Engine.get_data_dir ()) "themes" in
  let rec mkdir_p p =
    if Sys.file_exists p then ()
    else begin
      let parent = Filename.dirname p in
      if parent <> p then mkdir_p parent;
      (try Unix.mkdir p 0o755 with _ -> ())
    end
  in
  mkdir_p dir;
  dir

let safe_theme_file_stem (name : string) : string =
  let buf = Buffer.create (String.length name) in
  String.iter (fun ch ->
    let code = Char.code ch in
    if code < 32 || List.mem ch ['/'; '\\'; ':'; '*'; '?'; '"'; '<'; '>'; '|']
    then Buffer.add_char buf '_'
    else Buffer.add_char buf ch
  ) name;
  let s = String.trim (Buffer.contents buf) in
  let s = if s = "" then "theme" else s in
  let n = ref (String.length s) in
  while !n > 0 && (s.[!n - 1] = '.' || s.[!n - 1] = ' ') do decr n done;
  let s = if !n = 0 then "theme" else String.sub s 0 !n in
  if String.length s > 80 then String.sub s 0 80 else s

let theme_file_path (name : string) : string =
  Filename.concat (custom_theme_file_dir ())
    (safe_theme_file_stem name ^ ".json")

let custom_theme_file_json ~(name : string) (th : Styles.theme) : Yojson.Basic.t =
  `Assoc [
    ("type", `String "learningabook-theme");
    ("version", `Int 1);
    ("name", `String name);
    ("bg", `String (hex_of_rgb th.Styles.bg_color));
    ("text", `String (hex_of_rgb th.Styles.text_color));
    ("sidebar", `String (hex_of_rgb th.Styles.sidebar_bg));
    ("accent", `String (hex_of_rgb th.Styles.accent_color));
  ]

let save_theme_file ~(name : string) (th : Styles.theme) : unit =
  try
    let path = theme_file_path name in
    let oc = open_out_bin path in
    output_string oc
      (Yojson.Basic.pretty_to_string (custom_theme_file_json ~name th));
    output_char oc '\n';
    close_out oc
  with e ->
    Printf.eprintf "[Theme] save file failed: %s\n%!" (Printexc.to_string e)

let delete_theme_file (name : string) : unit =
  try Sys.remove (theme_file_path name) with _ -> ()

let read_theme_file (path : string) : (string * Styles.theme) option =
  try
    let ic = open_in_bin path in
    let n = in_channel_length ic in
    let content = really_input_string ic n in
    close_in ic;
    match Yojson.Basic.from_string content with
    | `Assoc fields ->
        let str_keys keys =
          List.find_map (fun k ->
            match List.assoc_opt k fields with
            | Some (`String v) -> Some v
            | _ -> None) keys
        in
        let fallback_name =
          let base = Filename.basename path in
          let base =
            try Filename.chop_extension base with Invalid_argument _ -> base
          in
          if base = "" then "Imported Theme" else base
        in
        let name =
          match str_keys ["name"] with
          | Some n when String.trim n <> "" -> String.trim n
          | _ -> fallback_name
        in
        (match str_keys ["bg"; "bg_color"],
               str_keys ["text"; "text_color"],
               str_keys ["sidebar"; "sidebar_bg"],
               str_keys ["accent"; "accent_color"] with
         | Some bg_s, Some tx_s, Some side_s, Some ac_s ->
             (match parse_hex_color bg_s, parse_hex_color tx_s,
                    parse_hex_color side_s, parse_hex_color ac_s with
              | Some bg, Some text, Some side, Some accent ->
                  let th : Styles.theme =
                    { Styles.bg_color = bg;
                      text_color = text;
                      accent_color = accent;
                      sidebar_bg = side;
                      statusbar_bg = side;
                      highlight_colors =
                        (Styles.get_custom_theme ()).Styles.highlight_colors }
                  in
                  Some (name, th)
              | _ -> None)
         | _ -> None)
    | _ -> None
  with _ -> None

let save_custom_themes (db : Db.t) =
  let entries =
    List.map (fun (e : Styles.custom_theme_entry) ->
      let th = e.Styles.ct_theme in
      `Assoc [
        ("id", `Int e.Styles.ct_id);
        ("name", `String e.Styles.ct_name);
        ("bg", `String (hex_of_rgb th.Styles.bg_color));
        ("text", `String (hex_of_rgb th.Styles.text_color));
        ("sidebar", `String (hex_of_rgb th.Styles.sidebar_bg));
        ("accent", `String (hex_of_rgb th.Styles.accent_color));
      ]
    ) (Styles.get_custom_themes ())
  in
  Db.save_setting db "custom_themes"
    (Yojson.Basic.to_string (`List entries));
  List.iter (fun (e : Styles.custom_theme_entry) ->
      save_theme_file ~name:e.Styles.ct_name e.Styles.ct_theme
    ) (Styles.get_custom_themes ())

let parse_custom_theme_entry (json : Yojson.Basic.t)
    : Styles.custom_theme_entry option =
  match json with
  | `Assoc fields ->
      let str k = match List.assoc_opt k fields with
        | Some (`String s) -> Some s | _ -> None in
      let int k = match List.assoc_opt k fields with
        | Some (`Int n) -> Some n | _ -> None in
      (match int "id", str "name", str "bg", str "text",
             str "sidebar", str "accent" with
       | Some id, Some name, Some bg_s, Some tx_s, Some side_s, Some ac_s ->
           (match parse_hex_color bg_s, parse_hex_color tx_s,
                  parse_hex_color side_s, parse_hex_color ac_s with
            | Some bg, Some text, Some side, Some accent ->
                let th : Styles.theme =
                  { Styles.bg_color = bg;
                    text_color = text;
                    accent_color = accent;
                    sidebar_bg = side;
                    statusbar_bg = side;
                    highlight_colors =
                      (Styles.get_custom_theme ()).Styles.highlight_colors }
                in
                Some { Styles.ct_id = id; ct_name = name; ct_theme = th }
            | _ -> None)
       | _ -> None)
  | _ -> None

let load_custom_theme_colors (db : Db.t) =
  match Db.load_setting db "custom_themes" with
  | Some raw ->
      let entries =
        try
          match Yojson.Basic.from_string raw with
          | `List items -> List.filter_map parse_custom_theme_entry items
          | _ -> []
        with _ -> []
      in
      Styles.set_custom_themes entries;
      List.iter (fun (e : Styles.custom_theme_entry) ->
          save_theme_file ~name:e.Styles.ct_name e.Styles.ct_theme
        ) entries;
      (match Db.load_setting db "custom_selected" with
       | Some s ->
           (match int_of_string_opt s with
            | Some id -> Styles.set_active_custom_theme id
            | None -> ())
       | None -> ());
      if Styles.get_active_custom_id () = None && entries <> [] then
        Styles.set_active_custom_theme (List.hd entries).Styles.ct_id
  | None ->
      (* 兼容旧版仅保存单个自定义主题的 custom_* 设置 *)
      let keys = ["custom_bg"; "custom_text"; "custom_sidebar"; "custom_accent"] in
      let has_old = List.exists (fun k -> Db.load_setting db k <> None) keys in
      let theme_setting = Db.load_setting db "theme" in
      if has_old || theme_setting = Some "custom" then begin
        let th_default = Styles.default_custom_theme in
        let get key default =
          match Db.load_setting db key with
          | Some s ->
              (match parse_hex_color s with Some c -> c | None -> default)
          | None -> default
        in
        let bg = get "custom_bg" th_default.Styles.bg_color in
        let text = get "custom_text" th_default.Styles.text_color in
        let accent = get "custom_accent" th_default.Styles.accent_color in
        let side = get "custom_sidebar" th_default.Styles.sidebar_bg in
        let th : Styles.theme =
          { Styles.bg_color = bg; text_color = text; accent_color = accent;
            sidebar_bg = side; statusbar_bg = side;
            highlight_colors = th_default.Styles.highlight_colors }
        in
        let entry =
          { Styles.ct_id = 1;
            ct_name = Locale.tr "custom.default_name";
            ct_theme = th }
        in
        Styles.set_custom_themes [entry];
        Styles.set_active_custom_theme 1;
        save_custom_themes db
      end else begin
        Styles.set_custom_themes [];
        Styles.clear_active_custom_theme ()
      end

(* ── 阅读区划词状态 ── *)
let sel_anchor : (int * int) option ref = ref None   (* (章节, 字节偏移) *)
let sel_cursor : (int * int) option ref = ref None
let sel_dragging = ref false
let sel_last_render = ref 0.0
(* 鼠标滚轮翻页的节流时间戳，避免触控板一次滑动翻很多页 *)
let last_wheel_turn = ref 0.0
(* 当前页的高亮/笔记缓存（渲染下划线与选区/右键查找用） *)
let page_highlights : Db.highlight list ref = ref []
let page_notes : Db.note list ref = ref []
(* 整本书的高亮/笔记（右侧笔记栏展示用；不随分页变化而增减） *)
let all_highlights_ref : Db.highlight list ref = ref []
let all_notes_ref : Db.note list ref = ref []
(* 当前书籍的封面图片临时文件与封面章节索引 *)
let cover_image_path_ref : string option ref = ref None
let cover_chapter_index_ref : int ref = ref (-1)
(* 封面作为第一章前的一页插入（书籍没有独立封面章节时） *)
let cover_front_page_ref : bool ref = ref false
(* 点击点状下划线后，右侧笔记栏需要定位/高亮的条目 *)
let focused_note_id : int option ref = ref None
let focused_highlight_id : int option ref = ref None
(* 下次重建笔记栏时滚动到 focused 卡片（保持列表顺序，不置顶） *)
let scroll_to_focused_ref : bool ref = ref false
(* 正在编辑的笔记 id；单击笔记后短暂高亮原文的范围 (章节, start, end) *)
let editing_note_id : int option ref = ref None
(* 通过右键“新建笔记”刚创建的空白笔记 id；取消/离开时若仍为空则删除 *)
let new_note_editing_id : int option ref = ref None
(* 编辑中的草稿（note_id, text, cursor, scroll），editor 高度变化重建时恢复状态 *)
let note_edit_draft : (int * string * int * int) option ref = ref None
let flash_range : (int * int * int) option ref = ref None
let flash_timeout : Bogue.Timeout.t option ref = ref None
let last_note_click : (int * float) option ref = ref None
(* 阅读区双击下划线：记录上次点击的卡片类型/ID/时间，用于识别双击 *)
let last_underline_click : (int * int * float) option ref = ref None
(* 阅读区最近一次左键按下的窗口坐标与时间，用于识别双击文字下划线区域 *)
let last_reader_click : (int * int * float) option ref = ref None
(* 阅读区当前上下文范围：点击/双击下划线后，右键菜单作用于该高亮范围 *)
let context_range_ref : (int * int * int) option ref = ref None
(* 清理正在编辑的空白新笔记（reset_selection 早于 DB/刷新函数定义，用回调延后绑定） *)
let cleanup_new_note_ref : (unit -> unit) ref = ref (fun () -> ())
(* 根布局，用于挂载右键菜单/提示弹窗 *)
let root_layout_ref : Bogue.Layout.t option ref = ref None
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
(* reuse the right-click menu popup/screen *)
let selection_menu_ref : (Bogue.Layout.t * Bogue.Layout.t) option ref = ref None
let close_selection_menu_ref : (unit -> unit) ref = ref (fun () -> ())
(* 右键菜单当前作用的范围与已有高亮/笔记，以及用于更新文案的按钮 *)
let menu_range_ref : (int * int * int) option ref = ref None
let menu_highlight_ref : Db.highlight option ref = ref None
let menu_note_ref : Db.note option ref = ref None
(* 高亮色盘弹窗在文件后部定义（依赖通用弹窗辅助函数），这里先留回调引用 *)
let show_highlight_palette_ref :
  (int -> int -> int -> Db.highlight option -> unit) ref =
  ref (fun _ _ _ _ -> ())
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

let cancel_palette_click () =
  incr palette_click_gen;
  (match !palette_click_timeout with
   | Some t -> Bogue.Timeout.cancel t; palette_click_timeout := None
   | None -> ());
  palette_click_pending := false

(** 当前书籍 ID；没有打开书籍时返回空串 *)
let current_book_id () =
  match !kernel_ref with
  | Some k ->
      (match (Kernel.get_ctx k).Plugin_intf.current_book with
       | Some b -> b.Plugin_intf.id
       | None -> "")
  | None -> ""

(** 书籍 ID：书籍文件内容的 MD5，同一文件移动/复制到其他目录仍对应同一本书 *)
let book_id_of_path (path : string) : string =
  try Digest.to_hex (Digest.file path)
  with _ -> Digest.to_hex (Digest.string path)

(** 构建书籍句柄；打开时把旧版按路径哈希保存的笔记/进度迁移到内容哈希 ID *)
let make_book_handle (path : string) : Plugin_intf.book_handle =
  let id = book_id_of_path path in
  let legacy_id = Digest.to_hex (Digest.string path) in
  (match !db_ref with
   | Some db when legacy_id <> id ->
       (try Db.migrate_book_id db legacy_id id
        with e ->
          Printf.eprintf "[Db] book id migration failed: %s\n%!"
            (Printexc.to_string e))
   | _ -> ());
  {
    Plugin_intf.id = id;
    Plugin_intf.title = Filename.basename path;
    Plugin_intf.author = Locale.tr "default.author";
    Plugin_intf.file_path = path;
    Plugin_intf.total_pages = 1;
  }

(** ── 最近文件（设置 recent_files 保存 JSON 路径列表，最多 20 个） ── *)
let recent_files_limit = 20

(** 路径规范化：Windows 下把 / 转为 \，并为 `/soft/books/...` 这类缺少盘符的
    根相对路径补上当前盘符；macOS/Linux 保持原有 POSIX 路径不变 *)
let normalize_path (path : string) : string =
  let path = String.trim path in
  if path = "" || not Sys.win32 then path
  else begin
    let p = String.map (fun c -> if c = '/' then '\\' else c) path in
    let is_letter c =
      (c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z')
    in
    let has_drive =
      String.length p >= 2 && p.[1] = ':' && is_letter p.[0]
    in
    let current_drive () =
      let from_path s =
        if String.length s >= 2 && s.[1] = ':' && is_letter s.[0] then
          Some (String.sub s 0 2)
        else None
      in
      match (try from_path (Sys.getcwd ()) with _ -> None) with
      | Some _ as d -> d
      | None ->
          (match Sys.getenv_opt "SystemDrive" with
           | Some s -> from_path s
           | None -> None)
    in
    if has_drive then p
    else if String.length p >= 2 && p.[0] = '\\' && p.[1] = '\\' then p
    else if String.length p >= 1 && p.[0] = '\\' then
      (match current_drive () with
       | Some d -> d ^ p
       | None -> p)
    else
      (try
         let cwd =
           String.map (fun c -> if c = '/' then '\\' else c) (Sys.getcwd ())
         in
         let n = String.length cwd in
         let cwd =
           if n > 0 && cwd.[n - 1] = '\\' then String.sub cwd 0 (n - 1)
           else cwd
         in
         if cwd = "" then p else cwd ^ "\\" ^ p
       with _ -> p)
  end

let take_n n xs =
  let rec loop k acc = function
    | [] -> List.rev acc
    | _ when k <= 0 -> List.rev acc
    | x :: rest -> loop (k - 1) (x :: acc) rest
  in
  loop n [] xs

let same_path a b =
  if Sys.win32 then String.lowercase_ascii a = String.lowercase_ascii b
  else a = b

(** ── 多标签页记录辅助 ── *)
let tab_by_id (id : int) : reader_tab option =
  List.find_opt (fun (t : reader_tab) -> t.tab_id = id) !reader_tabs_ref

let tab_by_path (path : string) : reader_tab option =
  let path = normalize_path path in
  List.find_opt (fun (t : reader_tab) -> same_path t.tab_path path)
    !reader_tabs_ref

let create_tab_record ?(activate = true) ?(title : string option)
    (path : string) : reader_tab =
  let path = normalize_path path in
  let id = !next_tab_id_ref in
  incr next_tab_id_ref;
  let title =
    match title with
    | Some t when String.trim t <> "" -> t
    | _ -> Filename.basename path
  in
  let tab : reader_tab = { tab_id = id; tab_path = path; tab_title = title } in
  reader_tabs_ref := !reader_tabs_ref @ [tab];
  if activate then active_tab_id_ref := id;
  tab

let remove_tab_record (id : int) : unit =
  reader_tabs_ref :=
    List.filter (fun (t : reader_tab) -> t.tab_id <> id) !reader_tabs_ref;
  (match !active_tab_id_ref with
   | aid when aid = id -> active_tab_id_ref := -1
   | _ -> ())

(** ── 多标签页持久化与跨窗口合并辅助 ── *)
let open_tabs_setting_key = "open_tabs"

let save_open_tabs_state () =
  if not !secondary_window_ref then
    match !db_ref with
    | None -> ()
    | Some db ->
        let tabs = !reader_tabs_ref in
        if tabs <> [] then begin
          let active_idx =
            let rec find i = function
              | [] -> 0
              | (t : reader_tab) :: rest ->
                  if t.tab_id = !active_tab_id_ref then i
                  else find (i + 1) rest
            in
            find 0 tabs
          in
          let json =
            Yojson.Basic.to_string
              (`Assoc [
                  ("active", `Int active_idx);
                  ("tabs",
                   `List (List.map
                            (fun (t : reader_tab) -> `String t.tab_path) tabs));
                ])
          in
          (try Db.save_setting db open_tabs_setting_key json with _ -> ())
        end

let load_saved_open_tabs (db : Db.t) : (string list * int) option =
  match Db.load_setting db open_tabs_setting_key with
  | None -> None
  | Some raw ->
      (try
         match Yojson.Basic.from_string raw with
         | `Assoc fields ->
             let active =
               match List.assoc_opt "active" fields with
               | Some (`Int n) -> max 0 n
               | _ -> 0
             in
             let paths =
               match List.assoc_opt "tabs" fields with
               | Some (`List items) ->
                   List.filter_map (function
                     | `String p when String.trim p <> "" -> Some (normalize_path p)
                     | _ -> None) items
               | _ -> []
             in
             let indexed = List.mapi (fun i p -> (i, p)) paths in
             let valid =
               List.filter_map (fun (i, p) ->
                 if Sys.file_exists p && not (Sys.is_directory p)
                    && Book_format.looks_like_supported p
                 then Some (i, p)
                 else None) indexed
             in
             if valid = [] then None
             else begin
               let rec active_pos i = function
                 | [] -> 0
                 | (orig, _) :: rest ->
                     if orig = active then i
                     else if orig > active then i
                     else active_pos (i + 1) rest
               in
               let active_idx =
                 let i = active_pos 0 valid in
                 max 0 (min i (List.length valid - 1))
               in
               Some (List.map snd valid, active_idx)
             end
         | _ -> None
       with _ -> None)

let window_presence_poll_ref : (unit -> unit) ref = ref (fun () -> ())

let window_presence_file_for (pid : int) : string =
  Filename.concat (Engine.get_data_dir ())
    (Printf.sprintf "window_presence_%d.json" pid)

let window_merge_request_file_for (pid : int) : string =
  Filename.concat (Engine.get_data_dir ())
    (Printf.sprintf "window_merge_%d.json" pid)

let write_file_atomic (path : string) (content : string) =
  let tmp = path ^ ".tmp." ^ string_of_int (Unix.getpid ()) in
  (try
     let oc = open_out_bin tmp in
     output_string oc content;
     close_out oc;
     (try if Sys.file_exists path then Sys.remove path with _ -> ());
     Sys.rename tmp path
   with e ->
     (try Sys.remove tmp with _ -> ());
     raise e)

let read_recent_files (db : Db.t) : string list =
  match Db.load_setting db "recent_files" with
  | None -> []
  | Some raw ->
      (try
         match Yojson.Basic.from_string raw with
         | `List items ->
             items
             |> List.filter_map (function
                  | `String p when String.trim p <> "" -> Some p
                  | _ -> None)
         | _ -> []
       with _ -> [])

let save_recent_files (db : Db.t) (files : string list) : unit =
  let files = take_n recent_files_limit files in
  let json = `List (List.map (fun p -> `String p) files) in
  (try Db.save_setting db "recent_files" (Yojson.Basic.to_string json)
   with _ -> ())

let remember_recent_file (db : Db.t) (path : string) : unit =
  let path = normalize_path path in
  if path <> "" then begin
    let existing = read_recent_files db |> List.map normalize_path in
    let files = path :: List.filter (fun p -> not (same_path p path)) existing in
    let rec dedup seen = function
      | [] -> []
      | x :: rest ->
          if List.exists (same_path x) seen then dedup seen rest
          else x :: dedup (x :: seen) rest
    in
    save_recent_files db (dedup [] files)
  end

let recent_files_for_display (db : Db.t) : string list =
  read_recent_files db
  |> List.map normalize_path
  |> List.filter (fun p -> try Sys.file_exists p with _ -> false)
  |> take_n recent_files_limit

let recent_file_label (path : string) : string =
  let path = normalize_path path in
  let base = Filename.basename path in
  let dir = Filename.dirname path in
  let raw =
    if dir = "" || dir = "." || dir = base then base
    else base ^ "  —  " ^ dir
  in
  let max_chars = 56 in
  let n = String.length raw in
  let i = ref 0 and count = ref 0 in
  while !i < n && !count < max_chars do
    i := Engine.utf8_next_pos raw !i;
    incr count
  done;
  if !i < n then String.sub raw 0 !i ^ "…" else raw

(** 阅读区显示的 1-based 页码 *)
let current_page_1 () = !engine_cur_page + 1

(** 阅读区字体路径：优先用户在设置里选择的字体，否则用系统默认中文字体。
    状态栏也用同一字体（内置 UI 字体资源可能缺字/损坏，不能保证渲染出字形）。 *)
let reader_font_path () =
  match !db_ref with
  | Some db ->
      (match Db.load_setting db "font_path" with
       | Some p when Sys.file_exists p -> p
       | _ -> Engine.default_font_path)
  | None -> Engine.default_font_path

(** 获取全书文本 *)
let get_book_text (kernel : Kernel.t) : string =
  let ctx = Kernel.get_ctx kernel in
  match ctx.Plugin_intf.current_book with
  | None -> Locale.tr "welcome"
  | Some _ ->
      match Kernel.request kernel "Reader" "get_all_text" with
      | Some text when text <> "" -> text
      | _ -> Locale.tr "loading"

(** 排版全书 *)
let corrected_pages : int array ref = ref [||]

(* 懒加载排版缓存 *)
let ch_texts_cache : string array ref = ref [||]
let ch_pages_cache : (Engine.page list) option array ref = ref [||]
let ch_page_offset : int array ref = ref [||]  (* 每章在 engine_pages 中的起始 0-based 索引 *)

(** ── 已排版流式书籍缓存（多标签切换时避免重复全书排版） ── *)
type reflow_layout_entry = {
  rle_signature : string;              (* 排版参数签名 + 封面状态 *)
  rle_ch_texts : string array;
  rle_ch_pages : Engine.page list option array;
  rle_ch_page_offset : int array;
  rle_corrected_pages : int array;
  rle_engine_pages : Engine.page list;
}

let reflow_layout_cache : (string, reflow_layout_entry) Hashtbl.t =
  Hashtbl.create 8
let reflow_layout_cache_order : string list ref = ref []
let reflow_layout_cache_max = 4

let touch_reflow_layout_cache key =
  reflow_layout_cache_order :=
    key :: List.filter (fun k -> k <> key) !reflow_layout_cache_order;
  let rec trim keys =
    if List.length keys > reflow_layout_cache_max then
      match List.rev keys with
      | oldest :: rest_rev ->
          Hashtbl.remove reflow_layout_cache oldest;
          trim (List.rev rest_rev)
      | [] -> []
    else keys
  in
  reflow_layout_cache_order := trim !reflow_layout_cache_order

let store_reflow_layout_cache key signature =
  let entry = {
    rle_signature = signature;
    rle_ch_texts = !ch_texts_cache;
    rle_ch_pages = !ch_pages_cache;
    rle_ch_page_offset = !ch_page_offset;
    rle_corrected_pages = !corrected_pages;
    rle_engine_pages = !engine_pages;
  } in
  Hashtbl.replace reflow_layout_cache key entry;
  touch_reflow_layout_cache key

let restore_reflow_layout_cache key signature =
  match Hashtbl.find_opt reflow_layout_cache key with
  | Some e when e.rle_signature = signature ->
      ch_texts_cache := e.rle_ch_texts;
      ch_pages_cache := e.rle_ch_pages;
      ch_page_offset := e.rle_ch_page_offset;
      corrected_pages := e.rle_corrected_pages;
      engine_pages := e.rle_engine_pages;
      touch_reflow_layout_cache key;
      true
  | _ -> false

(** 排版单章，更新全局状态 *)
let layout_chapter ?(log = true) (i : int) : unit =
  if i >= 0 && i < Array.length !ch_texts_cache then begin
    match !engine_font, !engine_canvas with
    | Some font, Some canvas ->
        let t0 = Unix.gettimeofday () in
        let margin_l = !Menubar.margin_left_ref in
        let margin_r = !Menubar.margin_right_ref in
        let margin_t = !Menubar.margin_top_ref in
        let margin_b = !Menubar.margin_bottom_ref in
        let max_w = max 100 (canvas.Engine.width - margin_l - margin_r) in
        let vp_h = max 40 (canvas.Engine.height - margin_t - margin_b) in
        let text = !ch_texts_cache.(i) in
        let line_h = font.Engine.line_skip + !Menubar.line_spacing_ref in
        let image_reserve = 2 * line_h + 8 in
        let lines = Engine.layout_text
            ~char_spacing:!Menubar.char_spacing_ref
            ~line_spacing:!Menubar.line_spacing_ref
            ~max_image_height:(max 40 (vp_h - image_reserve)) font ~max_width:max_w text in
        let t1 = Unix.gettimeofday () in
        let pages = Engine.paginate ~lines ~viewport_height:vp_h in
        let pages =
          if !cover_front_page_ref && i = 0 then
            { Engine.lines = []; total_height = 0 } :: pages
          else pages
        in
        let t2 = Unix.gettimeofday () in
        if log then
          Printf.eprintf "[Layout] ch%d layout_text:%.3fs paginate:%.3fs lines:%d pages:%d text_len:%d\n%!"
            i (t1 -. t0) (t2 -. t1) (List.length lines) (List.length pages) (String.length text);
        let insert_at = ref 0 in
        for j = 0 to i - 1 do
          match !ch_pages_cache.(j) with
          | Some prev_pages -> insert_at := !insert_at + List.length prev_pages
          | None -> ()
        done;
        let old_len = match !ch_pages_cache.(i) with Some p -> List.length p | None -> 0 in
        let before = List.filteri (fun idx _ -> idx < !insert_at) !engine_pages in
        let after = List.filteri (fun idx _ -> idx >= !insert_at + old_len) !engine_pages in
        engine_pages := before @ pages @ after;
        !ch_pages_cache.(i) <- Some pages;
        let offset = ref 0 in
        let new_offsets = Array.make (Array.length !ch_texts_cache) 0 in
        let new_corrected = Array.make (Array.length !ch_texts_cache) 0 in
        for j = 0 to Array.length !ch_texts_cache - 1 do
          new_offsets.(j) <- !offset;
          new_corrected.(j) <-
            !offset + 1 + (if j = 0 && !cover_front_page_ref then 1 else 0);
          (match !ch_pages_cache.(j) with
           | Some p -> offset := !offset + List.length p
           | None -> offset := !offset + 2)
        done;
        ch_page_offset := new_offsets;
        corrected_pages := new_corrected
    | _ -> ()
  end

(* 后台 UI 刷新函数引用 *)
let bg_update_ref : (unit -> unit) ref = ref (fun () -> ())

(** ── 分页 ↔ 章节字符偏移 ──
    页码会随窗口尺寸/字号变化，不能作为持久化锚点。
    用 (章节索引, 章节内字节偏移) 记录位置，再按当前排版换算成页码。 *)

let chapter_of_page (page : int) : int =
  let ch = ref 0 in
  if Array.length !ch_page_offset > 0 then
    for i = 0 to Array.length !ch_page_offset - 1 do
      if !ch_page_offset.(i) <= page then ch := i
    done;
  !ch

let page_in_chapter (ch : int) (page : int) : int =
  max 0 (page - !ch_page_offset.(ch))

(** 当前页是否为插入在最前面的独立封面页 *)
let is_front_cover_page (page : int) : bool =
  !cover_front_page_ref
  && Array.length !ch_page_offset > 0
  && chapter_of_page page = 0
  && page_in_chapter 0 page = 0

(** 全局页 -> (章节索引, 页首字符偏移) *)
let anchor_of_page (page : int) : (int * int) option =
  if Array.length !ch_page_offset = 0
     || page < 0 || page >= List.length !engine_pages
     || is_front_cover_page page
  then None
  else begin
    let ch = chapter_of_page page in
    match !ch_pages_cache.(ch) with
    | Some pages ->
        let local = page_in_chapter ch page in
        (match List.nth_opt pages local with
         | Some p ->
             let (start_off, _) = Engine.page_source_range p in
             Some (ch, start_off)
         | None -> None)
    | None -> None
  end

(** (章节索引, 字符偏移) -> 当前排版下的全局页 *)
let page_of_anchor (ch : int) (off : int) : int option =
  if ch < 0 || ch >= Array.length !ch_pages_cache then None
  else
    match !ch_pages_cache.(ch) with
    | None | Some [] -> None
    | Some pages ->
        let rec find idx = function
          | [] -> None
          | p :: rest ->
              let (_, e) = Engine.page_source_range p in
              if off < e then Some idx else find (idx + 1) rest
        in
        (match find 0 pages with
         | Some local -> Some (!ch_page_offset.(ch) + local)
         | None -> Some (!ch_page_offset.(ch) + List.length pages - 1))

let anchor_setting_key (book_id : string) = "anchor_" ^ book_id

let parse_anchor (s : string) : (int * int) option =
  match String.split_on_char ':' s with
  | [a; b] ->
      (match int_of_string_opt a, int_of_string_opt b with
       | Some ch, Some off when ch >= 0 && off >= 0 -> Some (ch, off)
       | _ -> None)
  | _ -> None

let load_saved_anchor () : (int * int) option =
  match !db_ref, !kernel_ref with
  | Some db, Some k ->
      (match (Kernel.get_ctx k).Plugin_intf.current_book with
       | Some book ->
           Option.bind
             (Db.load_setting db (anchor_setting_key book.Plugin_intf.id))
             parse_anchor
       | None -> None)
  | _ -> None

let reading_pos_key (book_id : string) = "reading_pos_" ^ book_id

(** 当前排版参数签名：书本内容区尺寸、上下左右边距、字号、字间距与字体。
    相同签名下分页固定，可直接恢复上次的具体页码；签名变化时回退到锚点重排。 *)
let current_layout_signature () : string =
  match !engine_canvas with
  | None -> ""
  | Some c ->
      let font_size =
        match !engine_font with
        | Some f -> f.Engine.size
        | None -> !Menubar.font_size_ref
      in
      Printf.sprintf "%dx%d|%d,%d,%d,%d|%d|%d|%d|%s"
        c.Engine.width c.Engine.height
        !Menubar.margin_left_ref !Menubar.margin_top_ref
        !Menubar.margin_right_ref !Menubar.margin_bottom_ref
        font_size !Menubar.char_spacing_ref !Menubar.line_spacing_ref
        (reader_font_path ())

let parse_reading_pos (s : string) : (int * string) option =
  try
    match Yojson.Basic.from_string s with
    | `Assoc fields ->
        let int_field k =
          match List.assoc_opt k fields with
          | Some (`Int n) -> Some n
          | _ -> None
        in
        let str_field k =
          match List.assoc_opt k fields with
          | Some (`String v) -> Some v
          | _ -> None
        in
        (match int_field "page", str_field "layout" with
         | Some page, Some layout -> Some (page, layout)
         | _ -> None)
    | _ -> None
  with _ -> None

(** 把当前页锚点/页码与排版签名写回设置；锚点用于布局变化后的重排定位，
    排版签名相同时则直接恢复到同一具体页码。 *)
let save_current_anchor () =
  match !db_ref, !kernel_ref with
  | Some db, Some k ->
      (match (Kernel.get_ctx k).Plugin_intf.current_book with
       | Some book ->
           let book_id = book.Plugin_intf.id in
           Db.save_setting db ("page_" ^ book_id)
             (string_of_int !engine_cur_page);
           if not !fixed_mode_ref then begin
             (match anchor_of_page !engine_cur_page with
              | Some (ch, off) ->
                  Db.save_setting db (anchor_setting_key book_id)
                    (Printf.sprintf "%d:%d" ch off)
              | None -> ());
             let pos_json =
               Yojson.Basic.to_string
                 (`Assoc [
                     ("page", `Int !engine_cur_page);
                     ("layout", `String (current_layout_signature ()));
                   ])
             in
             Db.save_setting db (reading_pos_key book_id) pos_json
           end
       | None -> ())
  | _ -> ()

(** 全书排版：加载文本缓存，排版第一章，启动后台排版 *)
(* ── 阅读区划词 ── *)

let reset_selection () =
  !cleanup_new_note_ref ();
  sel_anchor := None;
  sel_cursor := None;
  sel_dragging := false;
  context_range_ref := None;
  focused_note_id := None;
  focused_highlight_id := None;
  editing_note_id := None;
  Note_editor.clear_active_editor ();
  note_edit_draft := None;
  new_note_editing_id := None;
  flash_range := None;
  (match !flash_timeout with
   | Some t -> Bogue.Timeout.cancel t; flash_timeout := None
   | None -> ());
  !close_selection_menu_ref ();
  (match !kernel_ref with
   | Some k -> Kernel.clear_selection k
   | None -> ())

(** 当前选区的 (章节, 起始偏移, 结束偏移)；没有有效选区时 None *)
let selection_range () : (int * int * int) option =
  match !sel_anchor, !sel_cursor with
  | Some (ch1, o1), Some (ch2, o2) when ch1 = ch2 ->
      let s = min o1 o2 and e = max o1 o2 in
      if e > s then Some (ch1, s, e) else None
  | _ -> None

(** 当前页需要绘制的选区范围（章节内字节偏移） *)
let selection_marks () : (int * int) list =
  match selection_range () with
  | Some (ch, s, e)
    when Array.length !ch_page_offset > 0
         && ch = chapter_of_page !engine_cur_page ->
      [(s, e)]
  | _ -> []

(** 当前页需要叠加绘制的高亮范围：选区 + 短暂闪烁；选区预览使用上次设置的高亮颜色 *)
let selection_flash_marks () : (int * int * (int * int * int)) list =
  let sel_rgb = current_highlight_rgb () in
  let selection =
    List.map (fun (s, e) -> (s, e, sel_rgb)) (selection_marks ())
  in
  let flash =
    match !flash_range with
    | Some (ch, s, e)
      when Array.length !ch_page_offset > 0
           && ch = chapter_of_page !engine_cur_page ->
        [(s, e, (255, 225, 90))]
    | _ -> []
  in
  selection @ flash

let selected_text (ch : int) (s : int) (e : int) : string =
  if ch < 0 || ch >= Array.length !ch_texts_cache then ""
  else begin
    let text = !ch_texts_cache.(ch) in
    let n = String.length text in
    let s = max 0 (min n s) and e = max 0 (min n e) in
    if e > s then String.trim (String.sub text s (e - s)) else ""
  end

let mouse_left_pressed () =
  let m, _ = Tsdl.Sdl.get_mouse_state () in
  Int32.logand m Tsdl.Sdl.Button.lmask = Tsdl.Sdl.Button.lmask

let current_page_source_range () : int * int =
  match List.nth_opt !engine_pages !engine_cur_page with
  | Some p -> Engine.page_source_range p
  | None -> (0, 0)

(** 刷新当前页高亮缓存：新数据按锚点筛，旧数据回退到 page 字段 *)
(* 固定版式文本层按需惰性加载：只请求当前页，缓存到 ch_texts_cache *)
let fixed_lazy_page_text (idx : int) : string =
  if idx < 0 then ""
  else if idx < Array.length !ch_texts_cache && !ch_texts_cache.(idx) <> "" then
    !ch_texts_cache.(idx)
  else begin
    let text =
      match !kernel_ref with
      | Some kernel ->
          (match Kernel.request kernel "Reader"
                   (Printf.sprintf "get_fixed_page_text:%d" (idx + 1)) with
           | Some s -> s
           | None -> "")
      | None -> ""
    in
    if idx >= Array.length !ch_texts_cache then begin
      let old = !ch_texts_cache in
      let n = max (idx + 1) (max 0 !fixed_page_count_ref) in
      let arr = Array.make n "" in
      Array.blit old 0 arr 0 (min (Array.length old) n);
      ch_texts_cache := arr
    end;
    if idx < Array.length !ch_texts_cache then
      !ch_texts_cache.(idx) <- text;
    text
  end

(** 导入笔记时需要全文搜索：固定版式此时才按需加载全部页文本 *)
let ensure_fixed_texts_loaded () : unit =
  if !fixed_mode_ref then
    match !kernel_ref with
    | Some kernel ->
        (match Kernel.request kernel "Reader" "get_chapter_texts" with
         | Some raw ->
             let arr =
               if raw = "" then [||]
               else Array.of_list (String.split_on_char '\x00' raw)
             in
             if Array.length arr > 0 then ch_texts_cache := arr
         | None -> ())
    | None -> ()

let refresh_page_highlights () =
  match !db_ref with
  | Some db when current_book_id () <> "" ->
      (try
         let ch, pstart, pend =
           if !fixed_mode_ref then
             let text = fixed_lazy_page_text !engine_cur_page in
             (!engine_cur_page, 0, String.length text)
           else
             let ch = chapter_of_page !engine_cur_page in
             let (pstart, pend) = current_page_source_range () in
             (ch, pstart, pend)
         in
         let page1 = current_page_1 () in
         let all = Db.get_highlights_for_book db (current_book_id ()) in
         all_highlights_ref := all;
         page_highlights :=
           all
           |> List.filter (fun (h : Db.highlight) ->
                if h.Db.h_chapter_index >= 0 then
                  h.Db.h_chapter_index = ch
                  && h.Db.h_start_offset < pend
                  && h.Db.h_end_offset > pstart
                else
                  h.Db.h_page = page1
                  && h.Db.h_end_offset > h.Db.h_start_offset)
       with e ->
         Printf.eprintf "[Highlight] load failed: %s\n%!" (Printexc.to_string e);
         all_highlights_ref := [];
         page_highlights := [])
  | _ ->
      all_highlights_ref := [];
      page_highlights := []

let highlight_display_page (h : Db.highlight) : int =
  if h.Db.h_chapter_index >= 0 then
    if !fixed_mode_ref then h.Db.h_chapter_index + 1
    else
      match page_of_anchor h.Db.h_chapter_index h.Db.h_start_offset with
      | Some p -> p + 1
      | None -> max 1 h.Db.h_page
  else max 1 h.Db.h_page

(** 书签在当前排版下的显示页码：优先使用稳定锚点换算，旧书签回退到保存页码 *)
let bookmark_display_page (bm : Db.bookmark) : int =
  if bm.Db.bm_chapter_index >= 0 then
    if !fixed_mode_ref then bm.Db.bm_chapter_index + 1
    else
      match page_of_anchor bm.Db.bm_chapter_index bm.Db.bm_char_offset with
      | Some p -> p + 1
      | None -> max 1 bm.Db.bm_page
  else max 1 bm.Db.bm_page

(** 读取当前书籍书签，按当前排版下的页码排序（旧版仅记录页码的书签仍按页码显示） *)
let load_book_bookmarks (db : Db.t) (book_id : string) : Db.bookmark list =
  let list = Db.get_bookmarks_for_book db book_id in
  List.sort (fun (a : Db.bookmark) (b : Db.bookmark) ->
    let pa = bookmark_display_page a and pb = bookmark_display_page b in
    if pa <> pb then compare pa pb else compare a.Db.bm_id b.Db.bm_id
  ) list

(** 读取当前书籍的图形标注缓存 *)
let refresh_annotations () : unit =
  match !db_ref with
  | Some db when current_book_id () <> "" ->
      (try
         all_annotations_ref := Db.get_annotations_for_book db (current_book_id ())
       with e ->
         Printf.eprintf "[Annotation] load failed: %s\n%!"
           (Printexc.to_string e);
         all_annotations_ref := [])
  | _ -> all_annotations_ref := []

(** 刷新当前页笔记缓存；旧笔记按当前排版回填锚点 *)
let refresh_page_notes () =
  refresh_annotations ();
  match !db_ref with
  | Some db when current_book_id () <> "" ->
      (try
         let notes = Db.get_notes_for_book db (current_book_id ()) in
         let changed = ref false in
         if not !fixed_mode_ref then
           List.iter (fun (n : Db.note) ->
             if n.Db.n_chapter_index < 0 then begin
               let page0 = max 0 (n.Db.n_page - 1) in
               match anchor_of_page page0 with
               | Some (ch, off) ->
                   Db.update_note_anchor db n.Db.n_id ch off;
                   changed := true
               | None -> ()
             end
           ) notes;
         let notes =
           if !changed then Db.get_notes_for_book db (current_book_id ())
           else notes in
         all_notes_ref := notes;
         let ch, pstart, pend =
           if !fixed_mode_ref then
             let text = fixed_lazy_page_text !engine_cur_page in
             (!engine_cur_page, 0, String.length text)
           else
             let ch = chapter_of_page !engine_cur_page in
             let (pstart, pend) = current_page_source_range () in
             (ch, pstart, pend)
         in
         let page1 = current_page_1 () in
         page_notes :=
           List.filter (fun (n : Db.note) ->
             if n.Db.n_chapter_index >= 0 then
               if n.Db.n_char_end_offset > n.Db.n_char_offset then
                 n.Db.n_chapter_index = ch
                 && n.Db.n_char_offset < pend
                 && n.Db.n_char_end_offset > pstart
               else
                 n.Db.n_chapter_index = ch
                 && n.Db.n_char_offset >= pstart
                 && (n.Db.n_char_offset < pend
                     || (pstart = pend && n.Db.n_char_offset = pstart))
             else n.Db.n_page = page1) notes
       with e ->
         Printf.eprintf "[Notes] load failed: %s\n%!" (Printexc.to_string e);
         all_notes_ref := [];
         page_notes := [])
  | _ ->
      all_notes_ref := [];
      page_notes := []

(** 当前页需要画点下划线的笔记范围（只包含从选区创建的笔记） *)
let note_underline_ranges () : (int * int) list =
  List.filter_map (fun (n : Db.note) ->
    if n.Db.n_chapter_index >= 0
       && n.Db.n_char_end_offset > n.Db.n_char_offset
    then Some (n.Db.n_char_offset, n.Db.n_char_end_offset)
    else None) !page_notes

(** 取消/离开正在编辑的新建空白笔记时，如果还没保存就删除它 *)
let cleanup_new_note () =
  match !new_note_editing_id, !editing_note_id with
  | Some nid, Some eid when nid = eid ->
      (match !db_ref with
       | Some db -> (try Db.delete_note db nid with _ -> ())
       | None -> ());
      (match !focused_note_id with
       | Some fid when fid = nid -> focused_note_id := None
       | _ -> ());
      new_note_editing_id := None;
      note_edit_draft := None;
      refresh_page_notes ()
  | _ ->
      new_note_editing_id := None;
      note_edit_draft := None

let () = cleanup_new_note_ref := cleanup_new_note

(** 从 Reader 插件获取封面图片路径与封面章节索引 *)
let refresh_cover_info (kernel : Kernel.t) : unit =
  let cover_path =
    match Kernel.request kernel "Reader" "get_cover_image" with
    | Some p when p <> "" && Sys.file_exists p -> Some p
    | _ -> None
  in
  cover_image_path_ref := cover_path;
  cover_chapter_index_ref :=
    (match Kernel.request kernel "Reader" "get_cover_chapter" with
     | Some s ->
         (match int_of_string_opt s with Some i -> i | None -> -1)
     | None -> -1);
  cover_front_page_ref :=
    cover_path <> None &&
    (match Kernel.request kernel "Reader" "get_cover_front" with
     | Some "1" -> true
     | _ -> false)

let do_full_layout ?(book_changed = false) ?(save_anchor = true) () = (* 执行完整的重新排版：读取所有章节文本，逐章排版，恢复阅读位置 *)
  let t_total0 = Unix.gettimeofday () in (* 记录排版开始时间，用于最终性能日志 *)
  let old_total = List.length !engine_pages in (* 排版前已有的页面总数 *)
  let saved_page = if old_total > 0 && not book_changed then !engine_cur_page (* 如果已有页面，直接记住当前页码 *)
    else match !db_ref, !kernel_ref with (* 否则尝试从数据库恢复上次阅读位置 *)
      | Some d, Some k -> (* 数据库和内核都可用时 *)
          let ctx = Kernel.get_ctx k in (* 获取内核上下文 *)
          let book_id = match ctx.Plugin_intf.current_book with (* 获取当前打开的书籍 ID *)
            | Some b -> b.Plugin_intf.id | None -> "" in (* 有书则取 ID，无书则为空字符串 *)
          if book_id <> "" then (* 如果存在有效的书籍 ID *)
            match Db.load_setting d ("page_" ^ book_id) with (* 从数据库加载该书的上次阅读页码 *)
            | Some s -> (try int_of_string s with _ -> 0) | None -> 0 (* 解析为整数，失败则默认 0 *)
          else 0 (* 无书籍 ID 则页码为 0 *)
      | _ -> 0 in (* 数据库或内核不可用时页码为 0 *)
  (* 重排前先记住当前页对应的稳定锚点；换书时不能使用旧书的当前页 *)
  let restore_anchor =
    let live_anchor =
      if (not book_changed) && old_total > 0
      then anchor_of_page !engine_cur_page
      else None in
    match live_anchor with
    | Some _ -> live_anchor
    | None -> load_saved_anchor () in
  match !kernel_ref with (* 检查内核引用是否可用 *)
  | Some kernel -> (* 内核可用 *)
      let fixed =
        match Kernel.request kernel "Reader" "get_document_kind" with
        | Some "fixed" -> true
        | _ -> false
      in
      if fixed then begin
        (* 固定版式文档：用空页占位，页数/目录/页面图像由 Reader 管理 *)
        let total =
          match Kernel.request kernel "Reader" "get_fixed_page_count" with
          | Some s -> (match int_of_string_opt s with Some n -> max 0 n | None -> 0)
          | None ->
              (match Kernel.request kernel "Reader" "get_page_count" with
               | Some s -> int_of_string_opt s |> Option.value ~default:0
               | None -> 0)
        in
        let was_pdf = !pdf_mode_ref in
        let was_fixed = !fixed_mode_ref in
        let fmt =
          match Kernel.request kernel "Reader" "get_document_format" with
          | Some f -> f
          | None -> ""
        in
        let is_pdf = fmt = "pdf" in
        pdf_mode_ref := is_pdf;
        let mode_changed = was_pdf <> is_pdf || not was_fixed in
        fixed_mode_ref := true;
        fixed_page_count_ref := total;
        if book_changed then begin
          clear_fixed_links_cache ();
          cancel_fixed_prefetch ();
          cancel_fixed_highres ();
          fixed_render_path_ref := "";
          fixed_render_page_ref := -1;
          fixed_last_actual_dims_ref := None;
          Hashtbl.clear fixed_page_last_render;
          region_draft_ref := None;
          drawing_draft_ref := None;
          drawing_drag_id_ref := None;
          selected_drawing_id_ref := None;
          all_annotations_ref := [];
          fixed_tool_ref := `Select;
          fixed_rotation_ref := 0;
          fixed_zoom_ref := 1.0;
          fixed_fit_ref := Engine.Fit_page;
          fixed_continuous_ref := false;
          fixed_spread_ref := false;
          fixed_spread_geom_ref := [||];
          continuous_scroll_ref := 0.0;
          continuous_scroll_pending_ref := None;
          fixed_page_sizes_ref := [||];
          fixed_continuous_geom_ref := [||];
          continuous_last_canvas_ref := None;
          if is_pdf then
            (match !db_ref, (Kernel.get_ctx kernel).Plugin_intf.current_book with
             | Some db, Some book ->
                 (match Db.load_setting db ("pdf_view_" ^ book.Plugin_intf.id) with
                  | Some raw ->
                      (try
                         match Yojson.Basic.from_string raw with
                         | `Assoc fields ->
                             let str k default =
                               match List.assoc_opt k fields with
                               | Some (`String v) -> v
                               | _ -> default
                             in
                             let int k default =
                               match List.assoc_opt k fields with
                               | Some (`Int v) -> v
                               | _ -> default
                             in
                             let flt k default =
                               match List.assoc_opt k fields with
                               | Some (`Float v) -> v
                               | Some (`Int v) -> float_of_int v
                               | _ -> default
                             in
                             let bool k default =
                               match List.assoc_opt k fields with
                               | Some (`Bool v) -> v
                               | _ -> default
                             in
                             let fit_name = str "fit" "fit_page" in
                             let zoom = max 0.25 (min 8.0 (flt "zoom" 1.0)) in
                             fixed_fit_ref :=
                               (match fit_name with
                                | "fit_width" -> Engine.Fit_width
                                | "actual" -> Engine.Fit_actual
                                | "zoom" -> fixed_zoom_ref := zoom; Engine.Fit_zoom zoom
                                | _ -> Engine.Fit_page);
                             fixed_zoom_ref := zoom;
                             let rot = int "rotation" 0 in
                             fixed_rotation_ref := ((rot / 90 * 90) mod 360 + 360) mod 360;
                             fixed_tool_ref :=
                               (match str "tool" "select" with
                                | "hand" -> `Hand
                                | "region" -> `Region
                                | "ink" -> `Ink
                                | "arrow" -> `Arrow
                                | "rect" -> `Rect
                                | "stamp" -> `Stamp
                                | _ -> `Select);
                             let spread = is_pdf && bool "spread" false in
                             let continuous = is_pdf && bool "continuous" false in
                             fixed_spread_ref := spread;
                             fixed_continuous_ref := continuous && not spread
                         | _ -> ()
                       with _ -> ())
                  | None -> ())
             | _ -> ())
        end;
        fixed_reset_pan ();
        update_reader_cursor ();
        if book_changed || mode_changed then !document_mode_changed_ref ();
        refresh_cover_info kernel;
        (* 固定版式文本层惰性加载：打开时不再一次性抽取全书文本 *)
        ch_texts_cache := (if total <= 0 then [||] else Array.make total "");
        ch_pages_cache := [||];
        ch_page_offset := [||];
        corrected_pages := [||];
        engine_pages :=
          List.init total (fun _ -> { Engine.lines = []; total_height = 0 });
        let target =
          if total <= 0 then 0
          else if old_total > 0 && not book_changed then
            max 0 (min !engine_cur_page (total - 1))
          else
            max 0 (min saved_page (total - 1))
        in
        engine_cur_page := target;
        fixed_view_rect_ref := None;
        if !fixed_continuous_ref && !pdf_mode_ref then begin
          continuous_scroll_ref := 0.0;
          continuous_scroll_pending_ref := Some target
        end else
          continuous_scroll_pending_ref := None;
        refresh_page_highlights ();
        refresh_page_notes ();
        Printf.eprintf "[Layout] do_full_layout fixed pages:%d page:%d total:%.3fs
%!"
          total (target + 1) (Unix.gettimeofday () -. t_total0);
        if save_anchor then save_current_anchor ()
      end else begin
        let was_pdf = !pdf_mode_ref in
        let was_fixed = !fixed_mode_ref in
        pdf_mode_ref := false;
        fixed_mode_ref := false;
        fixed_page_count_ref := 0;
        fixed_tool_ref := `Select;
        fixed_rotation_ref := 0;
        fixed_zoom_ref := 1.0;
        fixed_fit_ref := Engine.Fit_page;
        fixed_continuous_ref := false;
        fixed_spread_ref := false;
        fixed_spread_geom_ref := [||];
        continuous_scroll_ref := 0.0;
        continuous_scroll_pending_ref := None;
        fixed_page_sizes_ref := [||];
        fixed_continuous_geom_ref := [||];
        continuous_last_canvas_ref := None;
        fixed_view_rect_ref := None;
        fixed_reset_pan ();
        update_reader_cursor ();
        if was_pdf || was_fixed then !document_mode_changed_ref ();
        refresh_cover_info kernel;
        let reflow_book_id =
          match (Kernel.get_ctx kernel).Plugin_intf.current_book with
          | Some b -> b.Plugin_intf.id
          | None -> ""
        in
        let reflow_sig =
          current_layout_signature ()
          ^ (if !cover_front_page_ref then "|cf" else "")
          ^ (if !cover_image_path_ref <> None then "|cov" else "")
          ^ (match !cover_chapter_index_ref with
             | i when i >= 0 -> "|ci" ^ string_of_int i
             | _ -> "")
        in
        let restore_layout_position () =
          let total = List.length !engine_pages in
          if total > 0 then begin
            let target =
              match restore_anchor with
              | Some (ch, off) ->
                  (match page_of_anchor ch off with
                   | Some p -> p
                   | None -> saved_page)
              | None -> saved_page
            in
            engine_cur_page := min target (max 0 (total - 1));
            refresh_page_highlights ();
            refresh_page_notes ();
            if save_anchor then save_current_anchor ()
          end
        in
        if reflow_book_id <> ""
           && restore_reflow_layout_cache reflow_book_id reflow_sig then begin
          Printf.eprintf
            "[Layout] do_full_layout cache hit: chapters:%d pages:%d total:%.3fs\n%!"
            (Array.length !ch_texts_cache) (List.length !engine_pages)
            (Unix.gettimeofday () -. t_total0);
          restore_layout_position ()
        end else
        (match Kernel.request kernel "Reader" "get_chapter_texts" with (* 向 Reader 插件请求所有章节的文本 *)
       | Some raw -> (* 成功获取到原始文本数据 *)
           (try (* 捕获排版过程中可能出现的任何异常 *)
              let t_raw = Unix.gettimeofday () in (* 记录接收到原始文本的时间 *)
              let texts = if raw = "" then [] else String.split_on_char '\x00' raw in (* 按 null 字符分割原始文本得到各章节文本列表，空字符串则返回空列表 *)
              let n = List.length texts in (* 章节总数 *)
              Printf.eprintf "[Layout] split raw:%.3fs raw_len:%d chapters:%d\n%!" (* 输出分割阶段的耗时日志 *)
                (Unix.gettimeofday () -. t_raw) (String.length raw) n; (* 计算分割耗时、原始文本长度、章节数 *)
              ch_texts_cache := Array.of_list texts; (* 将章节文本列表转为数组缓存，方便按索引快速访问 *)
              ch_pages_cache := Array.make n None; (* 初始化每章排版结果缓存数组，初始值为 None 表示尚未排版 *)
              ch_page_offset := Array.make n 0; (* 初始化每章在全局页面列表中的起始偏移量数组，全部为 0 *)
              engine_pages := []; (* 清空全局页面列表，layout_chapter 会逐步追加新页面 *)
              corrected_pages := Array.make n 0; (* 初始化每章校正后的页面数数组，全部为 0 *)
              if n > 0 then begin (* 如果存在至少一个章节 *)
                layout_chapter 0; (* 首先排版第 0 章（第一章），确保首页尽快可用 *)
                let target_ch = if saved_page > 0 && (match !ch_pages_cache.(0) with Some p -> List.length p > 0 | None -> false) then (* 如果保存的页码有效且第 0 章已排版出页面 *)
                  let ch0_pages = match !ch_pages_cache.(0) with Some p -> List.length p | None -> 1 in (* 获取第 0 章的页面数，None 时默认 1 防止除零 *)
                  min (saved_page / (max 1 ch0_pages)) (n - 1) (* 用保存页码除以每章页数估算目标章节，并限制在有效范围内 *)
                else 0 in (* 无法估算时目标章节为 0 *)
                (* 同步排版所有章节，无后台延迟 *)
                let skip_ch = if target_ch > 1 then target_ch else -1 in
                let rec bg_layout j = (* 定义递归函数，从章节 j 开始依次排版剩余所有章节 *)
                  if j < n then begin (* 如果章节索引未超出范围 *)
                    if j <> skip_ch then layout_chapter j; (* 跳过已优先排版过的目标章节 *)
                    bg_layout (j + 1) (* 递归排版下一章 *)
                  end
                in
                if target_ch > 1 then begin (* 如果目标章节在更后面（大于第 1 章） *)
                  layout_chapter target_ch; (* 优先排版目标章节，让用户能更快跳转到上次阅读位置 *)
                  bg_layout 1 (* 然后从第 1 章开始排版其余章节 *)
                end else
                  bg_layout 1 (* 目标章节靠前时直接从第 1 章顺序排版 *)
              end;
              let total = List.length !engine_pages in (* 排版完成后的总页数 *)
              Printf.eprintf "[Layout] do_full_layout total:%.3fs chapters:%d pages:%d\n%!" (* 输出完整排版的总耗时日志 *)
                (Unix.gettimeofday () -. t_total0) n total; (* 计算总耗时、章节数、总页数 *)
              if reflow_book_id <> "" then
                store_reflow_layout_cache reflow_book_id reflow_sig;
              restore_layout_position ()
           with e -> (* 捕获排版过程中的任何异常 *)
             Printf.eprintf "[Layout] do_full_layout ERROR: %s\n%!" (Printexc.to_string e)) (* 将异常信息输出到 stderr *)
       | None -> ()) (* Kernel.request 返回 None 表示获取章节文本失败，静默跳过 *)
      end
  | None -> () (* kernel_ref 为 None 表示内核未初始化，静默跳过 *)



(* 高亮颜色调色板（背景高亮/下划线/删除线共用）与样式辅助 *)
let highlight_palette = [
  "#FFE066"; (* 黄 *)
  "#A8E6A3"; (* 绿 *)
  "#A3D5FF"; (* 蓝 *)
  "#FFB3C7"; (* 粉 *)
  "#FFC078"; (* 橙 *)
  "#D0B3FF"; (* 紫 *)
]

let highlight_rgb (h : Db.highlight) : int * int * int =
  match parse_hex_color h.Db.h_color with
  | Some rgb -> rgb
  | None -> (255, 224, 102)

let highlight_style_code (h : Db.highlight) : string =
  match h.Db.h_style with
  | "underline" -> "underline"
  | "strikethrough" -> "strikethrough"
  | _ -> "highlight"

let highlight_engine_style (h : Db.highlight) : Engine.text_annotation_style =
  match highlight_style_code h with
  | "underline" -> Engine.Mark_underline
  | "strikethrough" -> Engine.Mark_strikethrough
  | _ -> Engine.Mark_highlight

let highlight_fixed_overlay_style (h : Db.highlight)
    : Engine.fixed_overlay_style * int =
  match highlight_style_code h with
  | "underline" -> (Engine.Fo_underline, 235)
  | "strikethrough" -> (Engine.Fo_strikethrough, 235)
  | _ -> (Engine.Fo_fill, 95)

(** 区域批注笔记：归一化矩形有效且非空 *)
let note_is_region (n : Db.note) : bool =
  n.Db.n_region_x0 >= 0.0 && n.Db.n_region_y0 >= 0.0
  && n.Db.n_region_x1 > n.Db.n_region_x0
  && n.Db.n_region_y1 > n.Db.n_region_y0

let note_region_rgb (n : Db.note) : int * int * int =
  match parse_hex_color n.Db.n_region_color with
  | Some rgb -> rgb
  | None -> current_highlight_rgb ()

let region_overlay_for_note (n : Db.note) : Engine.fixed_overlay option =
  if note_is_region n then
    let (r, g, b) = note_region_rgb n in
    Some { Engine.fo_x0 = n.Db.n_region_x0; fo_y0 = n.Db.n_region_y0;
           fo_x1 = n.Db.n_region_x1; fo_y1 = n.Db.n_region_y1;
           fo_color = (r, g, b, 225); fo_style = Engine.Fo_region }
  else None

let region_draft_overlay_for_page (page_idx : int) : Engine.fixed_overlay option =
  match !region_draft_ref with
  | Some (p, x0, y0, x1, y1, (r, g, b)) when p = page_idx ->
      Some { Engine.fo_x0 = min x0 x1; fo_y0 = min y0 y1;
             fo_x1 = max x0 x1; fo_y1 = max y0 y1;
             fo_color = (r, g, b, 235); fo_style = Engine.Fo_region }
  | _ -> None

(** 框选工具激活时在已有区域四角绘制小方块，提示可拖动/缩放 *)
let region_handles_for_note (n : Db.note) : Engine.fixed_overlay list =
  if note_is_region n && !fixed_tool_ref = `Region
     && !region_drag_note_id_ref <> Some n.Db.n_id then
    let (r, g, b) = note_region_rgb n in
    let hs = 0.009 in
    let x0 = n.Db.n_region_x0 and y0 = n.Db.n_region_y0 in
    let x1 = n.Db.n_region_x1 and y1 = n.Db.n_region_y1 in
    List.map (fun (cx, cy) ->
        { Engine.fo_x0 = cx -. hs; fo_y0 = cy -. hs;
          fo_x1 = cx +. hs; fo_y1 = cy +. hs;
          fo_color = (r, g, b, 235); fo_style = Engine.Fo_fill })
      [ (x0, y0); (x1, y0); (x0, y1); (x1, y1) ]
  else []

(** 区域的叠加层：拖拽已有区域时隐藏原位置，避免与草稿重叠；
    框选工具下额外返回四角缩放手柄 *)
let region_overlays_for_note (n : Db.note) : Engine.fixed_overlay list =
  if !region_drag_note_id_ref = Some n.Db.n_id then []
  else
    match region_overlay_for_note n with
    | Some o -> o :: region_handles_for_note n
    | None -> []

(** 命中测试已有区域：靠近边/角返回缩放模式（-1 左/上，1 右/下），
    内部返回移动模式；用于框选工具拖动已有矩形移动或缩放 *)
let region_hit_test (page_idx : int) (nx : float) (ny : float)
    : (Db.note * region_drag_mode) option =
  List.find_map (fun (n : Db.note) ->
      if not (note_is_region n) || n.Db.n_chapter_index <> page_idx then None
      else
        let x0 = n.Db.n_region_x0 and y0 = n.Db.n_region_y0 in
        let x1 = n.Db.n_region_x1 and y1 = n.Db.n_region_y1 in
        let tx = min 0.014 (max 0.004 ((x1 -. x0) *. 0.25)) in
        let ty = min 0.014 (max 0.004 ((y1 -. y0) *. 0.25)) in
        if nx < x0 -. tx || nx > x1 +. tx
           || ny < y0 -. ty || ny > y1 +. ty then None
        else begin
          let dl = Float.abs (nx -. x0) and dr = Float.abs (nx -. x1) in
          let dt = Float.abs (ny -. y0) and db = Float.abs (ny -. y1) in
          let hx = if min dl dr <= tx then (if dl <= dr then -1 else 1) else 0 in
          let hy = if min dt db <= ty then (if dt <= db then -1 else 1) else 0 in
          if hx <> 0 || hy <> 0 then
            Some (n, Region_drag_resize (hx, hy))
          else if nx >= x0 && nx <= x1 && ny >= y0 && ny <= y1 then
            Some (n, Region_drag_move)
          else None
        end
    ) !all_notes_ref

(* ── 图形标注几何解析、变换、命中测试与叠加层 ── *)

let json_number (j : Yojson.Basic.t) : float option =
  match j with
  | `Float f -> Some f
  | `Int n -> Some (float_of_int n)
  | _ -> None

let drawing_kind_of_annotation (a : Db.annotation) : drawing_kind option =
  try
    let json = Yojson.Basic.from_string a.Db.an_data in
    match a.Db.an_kind, json with
    | "ink", `Assoc fields ->
        (match List.assoc_opt "points" fields with
         | Some (`List pts) ->
             let points =
               List.filter_map (function
                 | `List [ x; y ] ->
                     (match json_number x, json_number y with
                      | Some fx, Some fy -> Some (fx, fy)
                      | _ -> None)
                 | _ -> None) pts
             in
             if points = [] then None else Some (Dk_ink points)
         | _ -> None)
    | ("arrow" | "rect"), `Assoc fields ->
        let num k =
          match List.assoc_opt k fields with
          | Some v -> json_number v
          | None -> None
        in
        (match num "x0", num "y0", num "x1", num "y1" with
         | Some x0, Some y0, Some x1, Some y1 ->
             if a.Db.an_kind = "arrow" then Some (Dk_arrow (x0, y0, x1, y1))
             else Some (Dk_rect (x0, y0, x1, y1))
         | _ -> None)
    | "stamp", `Assoc fields ->
        let num k =
          match List.assoc_opt k fields with
          | Some v -> json_number v
          | None -> None
        in
        (match num "x", num "y", List.assoc_opt "text" fields with
         | Some x, Some y, Some (`String text) ->
             let size =
               match num "size" with
               | Some sz when sz > 0.0 -> sz
               | _ -> stamp_default_size
             in
             Some (Dk_stamp (x, y, text, size))
         | _ -> None)
    | _ -> None
  with _ -> None

let drawing_kind_to_data (kind : drawing_kind) : string =
  match kind with
  | Dk_ink points ->
      Yojson.Basic.to_string
        (`Assoc [
           ("points",
            `List (List.map (fun (x, y) -> `List [ `Float x; `Float y ])
                     points)) ])
  | Dk_arrow (x0, y0, x1, y1) | Dk_rect (x0, y0, x1, y1) ->
      Yojson.Basic.to_string
        (`Assoc [
           ("x0", `Float x0); ("y0", `Float y0);
           ("x1", `Float x1); ("y1", `Float y1) ])
  | Dk_stamp (x, y, text, size) ->
      Yojson.Basic.to_string
        (`Assoc [
           ("x", `Float x); ("y", `Float y);
           ("text", `String text); ("size", `Float size) ])

let drawing_kind_name (kind : drawing_kind) : string =
  match kind with
  | Dk_ink _ -> "ink"
  | Dk_arrow _ -> "arrow"
  | Dk_rect _ -> "rect"
  | Dk_stamp _ -> "stamp"

let drawing_of_annotation (a : Db.annotation) : drawing_info option =
  match drawing_kind_of_annotation a with
  | None -> None
  | Some kind ->
      let color =
        match parse_hex_color a.Db.an_color with
        | Some rgb -> rgb
        | None -> default_drawing_color
      in
      let width =
        if a.Db.an_width > 0.0005 then a.Db.an_width
        else if a.Db.an_kind = "ink" then default_ink_width
        else default_shape_width
      in
      Some { di_id = Some a.Db.an_id; di_page = a.Db.an_page_index;
             di_kind = kind; di_color = color; di_width = width }

let utf8_char_count (s : string) : int =
  let n = String.length s in
  let i = ref 0 and c = ref 0 in
  while !i < n do
    let dec = String.get_utf_8_uchar s !i in
    i := !i + max 1 (Uchar.utf_decode_length dec);
    incr c
  done;
  !c

(** 图形标注在未旋转页面归一化坐标中的包围盒 *)
let drawing_bounds (kind : drawing_kind) : float * float * float * float =
  match kind with
  | Dk_ink points ->
      (match points with
       | [] -> (0.0, 0.0, 0.0, 0.0)
       | (x, y) :: rest ->
           List.fold_left (fun (x0, y0, x1, y1) (px, py) ->
               (min x0 px, min y0 py, max x1 px, max y1 py))
             (x, y, x, y) rest)
  | Dk_arrow (x0, y0, x1, y1) | Dk_rect (x0, y0, x1, y1) ->
      (min x0 x1, min y0 y1, max x0 x1, max y0 y1)
  | Dk_stamp (cx, cy, text, size) ->
      let chars = max 1 (utf8_char_count text) in
      let hw = max (size *. 0.6) (0.31 *. float chars *. size) in
      let hh = max (size *. 0.65) (size *. 0.625 +. 0.01) in
      (max 0.0 (cx -. hw), max 0.0 (cy -. hh),
       min 1.0 (cx +. hw), min 1.0 (cy +. hh))

let clamp01 v = max 0.0 (min 1.0 v)

(** 将原始图形从 orig_rect 线性变换到 new_rect 内 *)
let transform_drawing_kind (kind : drawing_kind)
    ~(orig_rect : float * float * float * float)
    ~(new_rect : float * float * float * float) : drawing_kind =
  let (ox0, oy0, ox1, oy1) = orig_rect in
  let (nx0, ny0, nx1, ny1) = new_rect in
  let ow = max 0.0005 (ox1 -. ox0) and oh = max 0.0005 (oy1 -. oy0) in
  let sx = (nx1 -. nx0) /. ow and sy = (ny1 -. ny0) /. oh in
  let map (x, y) =
    (clamp01 (nx0 +. (x -. ox0) *. sx),
     clamp01 (ny0 +. (y -. oy0) *. sy))
  in
  match kind with
  | Dk_ink points -> Dk_ink (List.map map points)
  | Dk_arrow (x0, y0, x1, y1) ->
      let a, b = map (x0, y0) in
      let c, d = map (x1, y1) in
      Dk_arrow (a, b, c, d)
  | Dk_rect (x0, y0, x1, y1) ->
      let a, b = map (x0, y0) in
      let c, d = map (x1, y1) in
      Dk_rect (min a c, min b d, max a c, max b d)
  | Dk_stamp (cx, cy, text, size) ->
      let ncx, ncy = map (cx, cy) in
      let scale = (sx +. sy) /. 2.0 in
      Dk_stamp (ncx, ncy, text, max 0.025 (min 0.45 (size *. scale)))

let drawing_to_engine (d : drawing_info) ~(alpha : int) : Engine.fixed_drawing =
  let (r, g, b) = d.di_color in
  let kind =
    match d.di_kind with
    | Dk_ink pts -> Engine.Fd_ink pts
    | Dk_arrow (x0, y0, x1, y1) -> Engine.Fd_arrow (x0, y0, x1, y1)
    | Dk_rect (x0, y0, x1, y1) -> Engine.Fd_rect (x0, y0, x1, y1)
    | Dk_stamp (cx, cy, text, size) ->
        Engine.Fd_stamp (cx, cy, text, size)
  in
  { Engine.fd_kind = kind; fd_color = (r, g, b, alpha);
    fd_width = d.di_width }

(** 某页需要绘制的已保存图形标注 + 当前草稿 *)
let drawing_overlays_for_page (page_idx : int) : Engine.fixed_drawing list =
  let saved =
    List.filter_map (fun (a : Db.annotation) ->
        if a.Db.an_page_index <> page_idx then None
        else if !drawing_drag_id_ref = Some a.Db.an_id then None
        else
          match drawing_of_annotation a with
          | Some d -> Some (drawing_to_engine d ~alpha:230)
          | None -> None
      ) !all_annotations_ref
  in
  let draft =
    match !drawing_draft_ref with
    | Some d when d.di_page = page_idx ->
        [ drawing_to_engine d ~alpha:235 ]
    | _ -> []
  in
  saved @ draft

(** 选中图形的四角缩放手柄 *)
let drawing_handles_overlays_for_page (page_idx : int) : Engine.fixed_overlay list =
  match !selected_drawing_id_ref with
  | None -> []
  | Some id ->
      if !drawing_drag_id_ref = Some id then []
      else
        (match List.find_map (fun (a : Db.annotation) ->
            if a.Db.an_id <> id || a.Db.an_page_index <> page_idx then None
            else
              match drawing_of_annotation a with
              | None -> None
              | Some d ->
                  let (x0, y0, x1, y1) = drawing_bounds d.di_kind in
                  let (r, g, b) = d.di_color in
                  let hs = 0.012 in
                  Some (List.map (fun (cx, cy) ->
                      { Engine.fo_x0 = cx -. hs; fo_y0 = cy -. hs;
                        fo_x1 = cx +. hs; fo_y1 = cy +. hs;
                        fo_color = (r, g, b, 240);
                        fo_style = Engine.Fo_fill })
                      [ (x0, y0); (x1, y0); (x0, y1); (x1, y1) ])
          ) !all_annotations_ref with
         | Some handles -> handles
         | None -> [])

let drawing_point_to_segment_dist (px, py) (x0, y0) (x1, y1) : float =
  let vx = x1 -. x0 and vy = y1 -. y0 in
  let l2 = vx *. vx +. vy *. vy in
  if l2 < 1e-12 then sqrt ((px -. x0) ** 2.0 +. (py -. y0) ** 2.0)
  else begin
    let t = clamp01 (((px -. x0) *. vx +. (py -. y0) *. vy) /. l2) in
    let cx = x0 +. t *. vx and cy = y0 +. t *. vy in
    sqrt ((px -. cx) ** 2.0 +. (py -. cy) ** 2.0)
  end

let drawing_ink_hit (points : (float * float) list) (nx : float) (ny : float)
    ~(tol : float) : bool =
  match points with
  | [] -> false
  | [ (x, y) ] ->
      let dx = nx -. x and dy = ny -. y in
      sqrt (dx *. dx +. dy *. dy) <= tol *. 2.0
  | first :: rest ->
      let rec loop prev = function
        | [] -> false
        | cur :: tl ->
            if drawing_point_to_segment_dist (nx, ny) prev cur <= tol then true
            else loop cur tl
      in
      loop first rest

let drawing_hit_test (page_idx : int) (nx : float) (ny : float)
    : (drawing_info * drawing_drag_mode) option =
  let tol = 0.022 in
  let handle_tol = 0.02 in
  let selected_hit =
    match !selected_drawing_id_ref with
    | None -> None
    | Some id ->
        List.find_map (fun (a : Db.annotation) ->
            if a.Db.an_id <> id || a.Db.an_page_index <> page_idx then None
            else
              match drawing_of_annotation a with
              | None -> None
              | Some d ->
                  let (x0, y0, x1, y1) = drawing_bounds d.di_kind in
                  let dl = Float.abs (nx -. x0) and dr = Float.abs (nx -. x1) in
                  let dt = Float.abs (ny -. y0) and db = Float.abs (ny -. y1) in
                  let hx = if min dl dr <= handle_tol then
                      (if dl <= dr then -1 else 1) else 0 in
                  let hy = if min dt db <= handle_tol then
                      (if dt <= db then -1 else 1) else 0 in
                  if hx <> 0 && hy <> 0 then
                    Some (d, Drawing_resize (hx, hy))
                  else if nx >= x0 -. tol && nx <= x1 +. tol
                       && ny >= y0 -. tol && ny <= y1 +. tol then
                    Some (d, Drawing_move)
                  else None) !all_annotations_ref
  in
  match selected_hit with
  | Some _ as hit -> hit
  | None ->
      List.find_map (fun (a : Db.annotation) ->
          if a.Db.an_page_index <> page_idx then None
          else
            match drawing_of_annotation a with
            | None -> None
            | Some d ->
                let hit =
                  match d.di_kind with
                  | Dk_ink pts -> drawing_ink_hit pts nx ny ~tol
                  | Dk_arrow (x0, y0, x1, y1) ->
                      drawing_point_to_segment_dist (nx, ny) (x0, y0) (x1, y1)
                      <= tol
                  | Dk_rect (x0, y0, x1, y1) ->
                      let bx0 = min x0 x1 -. tol and bx1 = max x0 x1 +. tol in
                      let by0 = min y0 y1 -. tol and by1 = max y0 y1 +. tol in
                      nx >= bx0 && nx <= bx1 && ny >= by0 && ny <= by1
                  | Dk_stamp _ ->
                      let (x0, y0, x1, y1) = drawing_bounds d.di_kind in
                      nx >= x0 -. tol && nx <= x1 +. tol
                      && ny >= y0 -. tol && ny <= y1 +. tol
                in
                if hit then Some (d, Drawing_move) else None
        ) (List.rev !all_annotations_ref)

let fixed_drawing_tool () =
  match !fixed_tool_ref with
  | `Ink -> Some `Ink
  | `Arrow -> Some `Arrow
  | `Rect -> Some `Rect
  | `Stamp -> Some `Stamp
  | _ -> None

(** 当前页需要绘制的高亮/笔记标注 *)
let current_underlines () : Engine.text_annotation list =
  let dark_bg = theme_uses_dark_colors () in
  let note_underline_rgb =
    if dark_bg then (255, 125, 105) else (220, 65, 55) in
  let highlights =
    List.filter_map (fun (h : Db.highlight) ->
      if h.Db.h_end_offset > h.Db.h_start_offset then
        Some {
          Engine.ta_start = h.Db.h_start_offset;
          ta_end = h.Db.h_end_offset;
          ta_rgb = highlight_rgb h;
          ta_style = highlight_engine_style h;
        }
      else None) !page_highlights in
  let notes =
    List.map (fun (s, e) ->
      { Engine.ta_start = s; ta_end = e;
        ta_rgb = note_underline_rgb; ta_style = Engine.Mark_dotted })
      (note_underline_ranges ()) in
  highlights @ notes

(** 解析 Reader 返回的固定页选区矩形列表 "x0,y0,x1,y1;..."（归一化坐标） *)
let parse_fixed_rects (raw : string) : (float * float * float * float) list =
  if raw = "" then []
  else
    String.split_on_char ';' raw
    |> List.filter_map (fun part ->
         let part = String.trim part in
         if part = "" then None
         else
           match String.split_on_char ',' part with
           | [a; b; c; d] ->
               (match float_of_string_opt a, float_of_string_opt b,
                      float_of_string_opt c, float_of_string_opt d with
                | Some x0, Some y0, Some x1, Some y1 -> Some (x0, y0, x1, y1)
                | _ -> None)
           | _ -> None)

let fixed_range_rects_for_page (ch : int) (s : int) (e : int) =
  if (not !fixed_mode_ref) || e <= s
     || ((not !fixed_continuous_ref) && (not !fixed_spread_ref)
         && ch <> !engine_cur_page) then []
  else
    match !kernel_ref with
    | Some kernel ->
        (match Kernel.request kernel "Reader"
           (Printf.sprintf "get_fixed_range_rects:%d:%d:%d" (ch + 1) s e) with
         | Some raw -> parse_fixed_rects raw
         | None -> [])
    | None -> []

(** 解析 Reader 返回的固定页链接 JSON 数组 *)
let parse_fixed_links_json (json : string) : Book_format.fixed_link array =
  try
    match Yojson.Basic.from_string json with
    | `List items ->
        items
        |> List.filter_map (function
             | `Assoc fields ->
                 let num k =
                   match List.assoc_opt k fields with
                   | Some (`Float f) -> Some f
                   | Some (`Int i) -> Some (float_of_int i)
                   | _ -> None
                 in
                 (match num "x0", num "y0", num "x1", num "y1" with
                  | Some x0, Some y0, Some x1, Some y1 ->
                      (match List.assoc_opt "kind" fields with
                       | Some (`String "goto") ->
                           (match List.assoc_opt "page" fields with
                            | Some (`Int p) when p >= 0 ->
                                Some {
                                  Book_format.fl_x0 = x0; fl_y0 = y0;
                                  fl_x1 = x1; fl_y1 = y1;
                                  fl_kind = Book_format.Fl_goto p;
                                }
                            | _ -> None)
                       | Some (`String "uri") ->
                           (match List.assoc_opt "url" fields with
                            | Some (`String u) when u <> "" ->
                                Some {
                                  Book_format.fl_x0 = x0; fl_y0 = y0;
                                  fl_x1 = x1; fl_y1 = y1;
                                  fl_kind = Book_format.Fl_uri u;
                                }
                            | _ -> None)
                       | _ -> None)
                  | _ -> None)
             | _ -> None)
        |> Array.of_list
    | _ -> [||]
  with _ -> [||]

(** 获取指定页（1-based）的链接并缓存；链接属于当前 PDF 文档，换书时清空 *)
let get_fixed_page_links_cached (page : int) : Book_format.fixed_link array =
  if page < 1 || page > !fixed_page_count_ref then [||]
  else
    match Hashtbl.find_opt fixed_links_cache page with
    | Some links -> links
    | None ->
        let links =
          match !kernel_ref with
          | Some kernel ->
              (match Kernel.request kernel "Reader"
                 (Printf.sprintf "get_fixed_page_links:%d" page) with
               | Some json -> parse_fixed_links_json json
               | None -> [||])
          | None -> [||]
        in
        Hashtbl.replace fixed_links_cache page links;
        links

(** 按页面实际显示尺寸计算渲染像素包围盒：按 Bogue 渲染目标实际像素比
    （dpi_xscale，未缩放时为 1，纹理与画布像素 1:1，避免 2 倍超采样带来的
    额外编码/解码与软件缩放开销）；高倍缩放时显示尺寸增大，自动向 PDFium
    请求更高分辨率位图。总像素上限 24MP，避免极限缩放下编解码阻塞过久 *)
let fixed_render_dims ~(display_w : float) ~(display_h : float) : int * int =
  let dpi_factor v = if v >= 1.0 && v <= 3.0 then v else 1.0 in
  let fx = dpi_factor !Bogue__B_draw.dpi_xscale in
  let fy = dpi_factor !Bogue__B_draw.dpi_yscale in
  let mw = max 200 (int_of_float (display_w *. fx +. 0.5)) in
  let mh = max 200 (int_of_float (display_h *. fy +. 0.5)) in
  let mw = min 8192 mw and mh = min 8192 mh in
  let pixels = mw * mh in
  if pixels > 24_000_000 then begin
    let f = sqrt (24_000_000.0 /. float pixels) in
    (max 200 (int_of_float (float mw *. f +. 0.5)),
     max 200 (int_of_float (float mh *. f +. 0.5)))
  end else (mw, mh)

(** 指定页在当前适配/缩放/旋转下的显示逻辑尺寸（与 render_fixed_page 一致） *)
let fixed_display_dims_for_page (canvas : Engine.canvas) (page_idx : int)
    : float * float =
  let sizes = ensure_fixed_page_sizes () in
  let w_pt, h_pt =
    if page_idx >= 0 && page_idx < Array.length sizes then sizes.(page_idx)
    else (595.0, 842.0)
  in
  let rot = ((!fixed_rotation_ref mod 360) + 360) mod 360 in
  let rotated = rot = 90 || rot = 270 in
  let rw, rh =
    if rotated then (max 1.0 h_pt, max 1.0 w_pt)
    else (max 1.0 w_pt, max 1.0 h_pt)
  in
  let cw = float (max 1 canvas.Engine.width) in
  let ch = float (max 1 canvas.Engine.height) in
  let base = min (cw /. rw) (ch /. rh) in
  let scale =
    match !fixed_fit_ref with
    | Engine.Fit_page -> base
    | Engine.Fit_width -> cw /. rw
    | Engine.Fit_actual -> 1.0
    | Engine.Fit_zoom z -> base *. max 0.05 (min 16.0 z)
  in
  (rw *. scale, rh *. scale)

(** 构造固定页渲染请求：PDF 内容跟随主题时附带主题背景色/前景色；
    亮色主题或非 PDF 固定版式（CBZ/CBR）保持原始渲染请求 *)
let fixed_page_render_request theme_mode theme page max_w max_h =
  if theme_mode = `Light || not !pdf_mode_ref then
    Printf.sprintf "get_fixed_page_render:%d:%d:%d" page max_w max_h
  else begin
    let (br, bg, bb) = theme.Styles.bg_color in
    let (fr, fg, fb) = theme.Styles.text_color in
    Printf.sprintf
      "get_fixed_page_render_theme:%d:%d:%d:%d:%d:%d:%d:%d:%d"
      page max_w max_h br bg bb fr fg fb
  end

let fixed_page_render_peek_request theme_mode theme page max_w max_h =
  if theme_mode = `Light || not !pdf_mode_ref then
    Printf.sprintf "peek_fixed_page_render:%d:%d:%d" page max_w max_h
  else begin
    let (br, bg, bb) = theme.Styles.bg_color in
    let (fr, fg, fb) = theme.Styles.text_color in
    Printf.sprintf
      "peek_fixed_page_render_theme:%d:%d:%d:%d:%d:%d:%d:%d:%d"
      page max_w max_h br bg bb fr fg fb
  end

let fixed_theme_tag = function
  | `Light -> "light" | `Dark -> "dark" | `Paper -> "paper"
  | `Ocean -> "ocean" | `Forest -> "forest" | `Custom -> "custom"

let fixed_fit_key () =
  match !fixed_fit_ref with
  | Engine.Fit_page -> "fit_page"
  | Engine.Fit_width -> "fit_width"
  | Engine.Fit_actual -> "actual"
  | Engine.Fit_zoom z -> Printf.sprintf "zoom:%.4f" z

(** 缩放后延迟触发高清渲染：让旧分辨率预览先显示一帧，避免点击放大时界面立即卡住。
    [page_idx] 为 -1 表示连续滚动模式，-2 表示双页并排模式，否则是单页页索引。 *)
let schedule_fixed_highres
    (canvas : Engine.canvas) (page_idx : int)
    (theme_mode : [ `Light | `Dark | `Paper | `Ocean | `Forest | `Custom ])
    (max_w : int) (max_h : int) : unit =
  let token =
    (page_idx, canvas.Engine.width, canvas.Engine.height, fixed_fit_key (),
     !fixed_rotation_ref, fixed_theme_tag theme_mode, max_w, max_h)
  in
  if !fixed_highres_token_ref <> Some token then begin
    cancel_fixed_highres ();
    fixed_highres_token_ref := Some token;
    fixed_highres_timeout_ref :=
      Some (Bogue.Timeout.add 250 (fun () ->
        fixed_highres_timeout_ref := None;
        let target_ok =
          match page_idx with
          | -1 -> !fixed_continuous_ref && not !fixed_spread_ref
          | -2 -> !fixed_spread_ref && not !fixed_continuous_ref
          | p ->
              (not !fixed_continuous_ref) && (not !fixed_spread_ref)
              && !engine_cur_page = p
        in
        if !fixed_highres_token_ref = Some token
           && !fixed_mode_ref && !pdf_mode_ref && target_ok then begin
          fixed_force_highres_ref := true;
          (try !fixed_render_cur_ref ()
           with e -> fixed_force_highres_ref := false; raise e);
          fixed_force_highres_ref := false
        end))
  end

(** 选择连续滚动/双页模式某页要显示的图片：优先命中精确尺寸缓存；
    尚未强制高清且已有同主题旧图时先复用旧图缩放预览（请求尺寸超过旧图 1.5 倍
    时标记需要延迟高清重渲染），否则同步渲染。返回 (路径, 是否预览, 是否待高清)。 *)
let fixed_resolve_page_image ~(force : bool)
    ~(theme_mode : [ `Light | `Dark | `Paper | `Ocean | `Forest | `Custom ])
    ~(theme : Styles.theme) ~(theme_tag : string) ~(page_idx : int)
    ~(max_w : int) ~(max_h : int) : string * bool * bool =
  let cached_path =
    if !fixed_page_count_ref <= 0 then None
    else
      match !kernel_ref with
      | Some kernel ->
          (match Kernel.request kernel "Reader"
                   (fixed_page_render_peek_request theme_mode theme
                      (page_idx + 1) max_w max_h) with
           | Some p when p <> "" -> Some p
           | _ -> None)
      | None -> None
  in
  let request_page () =
    match !kernel_ref with
    | Some kernel ->
        (match Kernel.request kernel "Reader"
                 (fixed_page_render_request theme_mode theme
                    (page_idx + 1) max_w max_h) with
         | Some p -> p
         | None -> "")
    | None -> ""
  in
  match cached_path with
  | Some p ->
      Hashtbl.replace fixed_page_last_render page_idx
        (p, max_w, max_h, theme_tag);
      (p, false, false)
  | None ->
      let old_entry =
        match Hashtbl.find_opt fixed_page_last_render page_idx with
        | Some (p, aw, ah, at) when at = theme_tag && Sys.file_exists p ->
            Some (p, aw, ah)
        | _ -> None
      in
      if force then begin
        let p = request_page () in
        if p <> "" then
          Hashtbl.replace fixed_page_last_render page_idx
            (p, max_w, max_h, theme_tag);
        (p, false, false)
      end else
        match old_entry with
        | Some (p, aw, ah) ->
            let reuse_only =
              max_w <= int_of_float (float aw *. 1.5 +. 0.5)
              && max_h <= int_of_float (float ah *. 1.5 +. 0.5)
            in
            (p, true, not reuse_only)
        | None ->
            let p = request_page () in
            if p <> "" then
              Hashtbl.replace fixed_page_last_render page_idx
                (p, max_w, max_h, theme_tag);
            (p, false, false)

(** 渲染 PDF 连续垂直滚动模式：只渲染视口内的页面及其叠加层 *)
let render_fixed_continuous_cur () =
  match !engine_canvas with
  | None ->
      fixed_view_rect_ref := None;
      fixed_continuous_geom_ref := [||]
  | Some canvas ->
      let theme_mode = match !kernel_ref with
        | Some k -> (Kernel.get_ctx k).Plugin_intf.theme
        | None -> `Light
      in
      let theme = Styles.get_theme theme_mode in
      let theme_tag = fixed_theme_tag theme_mode in
      let force = !fixed_force_highres_ref in
      if not force then cancel_fixed_highres ();
      let (br, bg, bb) = theme.Styles.bg_color in
      (try Engine.set_canvas_bg canvas br bg bb with _ -> ());
      let cw_i = max 1 canvas.Engine.width in
      let ch_i = max 1 canvas.Engine.height in
      (match !continuous_last_canvas_ref with
       | Some (lw, lh)
         when Array.length !fixed_continuous_geom_ref > 0
              && (lw <> cw_i || lh <> ch_i) ->
           if !continuous_scroll_pending_ref = None then
             continuous_scroll_pending_ref := Some !engine_cur_page
       | _ -> ());
      continuous_last_canvas_ref := Some (cw_i, ch_i);
      fixed_view_rect_ref := None;
      let geoms, total_h = continuous_geometry () in
      fixed_continuous_geom_ref := geoms;
      let chf = float (max 1 canvas.Engine.height) in
      let max_scroll = max 0.0 (total_h -. chf) in
      let scroll =
        match !continuous_scroll_pending_ref with
        | Some idx ->
            continuous_scroll_pending_ref := None;
            let top =
              if idx >= 0 && idx < Array.length geoms then geoms.(idx).cg_top
              else continuous_margin
            in
            max 0.0 (min max_scroll (top -. continuous_margin))
        | None ->
            max 0.0 (min max_scroll !continuous_scroll_ref)
      in
      continuous_scroll_ref := scroll;
      let pages = ref [] in
      let needs_highres = ref false in
      Array.iteri (fun i (g : continuous_page_geom) ->
        let y = g.cg_top -. scroll in
        if y +. g.cg_h > 0.0 && y < chf then begin
          let max_w, max_h =
            fixed_render_dims ~display_w:g.cg_w ~display_h:g.cg_h
          in
          let path, _used_preview, need_hi =
            fixed_resolve_page_image ~force ~theme_mode ~theme ~theme_tag
              ~page_idx:i ~max_w ~max_h
          in
          if need_hi then needs_highres := true;
          if path <> "" then begin
            let ovs = ref [] in
            let add_range ?(style = Engine.Fo_fill)
                (color : int * int * int * int) ch_p s e =
              if ch_p = i && e > s then
                List.iter (fun (x0, y0, x1, y1) ->
                  ovs := { Engine.fo_x0 = x0; fo_y0 = y0;
                           fo_x1 = x1; fo_y1 = y1; fo_color = color;
                           fo_style = style } :: !ovs
                ) (fixed_range_rects_for_page ch_p s e)
            in
            let (sel_r, sel_g, sel_b) = current_highlight_rgb () in
            (match selection_range () with
             | Some (ch_p, s, e) -> add_range (sel_r, sel_g, sel_b, 90) ch_p s e
             | None -> ());
            (match !flash_range with
             | Some (ch_p, s, e) -> add_range (255, 225, 90, 150) ch_p s e
             | None -> ());
            List.iter (fun (h : Db.highlight) ->
              if h.Db.h_chapter_index = i
                 && h.Db.h_end_offset > h.Db.h_start_offset then begin
                let (hr, hg, hb) = highlight_rgb h in
                let style, alpha = highlight_fixed_overlay_style h in
                add_range ~style (hr, hg, hb, alpha)
                  i h.Db.h_start_offset h.Db.h_end_offset
              end
            ) !all_highlights_ref;
            List.iter (fun (n : Db.note) ->
              if n.Db.n_chapter_index = i
                 && n.Db.n_char_end_offset > n.Db.n_char_offset then
                add_range (255, 140, 110, 80)
                  i n.Db.n_char_offset n.Db.n_char_end_offset
            ) !all_notes_ref;
            List.iter (fun (n : Db.note) ->
              if n.Db.n_chapter_index = i then
                List.iter (fun o -> ovs := o :: !ovs)
                  (region_overlays_for_note n)
            ) !all_notes_ref;
            (match region_draft_overlay_for_page i with
             | Some o -> ovs := o :: !ovs
             | None -> ());
            List.iter (fun o -> ovs := o :: !ovs)
              (drawing_handles_overlays_for_page i);
            pages := {
              Engine.fcp_index = i;
              fcp_image_path = path;
              fcp_x = g.cg_x;
              fcp_y = y;
              fcp_w = g.cg_w;
              fcp_h = g.cg_h;
              fcp_rotation = !fixed_rotation_ref;
              fcp_overlays = List.rev !ovs;
              fcp_drawings = drawing_overlays_for_page i;
            } :: !pages
          end
        end
      ) geoms;
      if !needs_highres && not force then
        schedule_fixed_highres canvas (-1) theme_mode 0 0;
      Engine.render_fixed_continuous canvas (List.rev !pages)

(** 渲染 PDF 双页并排模式：请求左右两页图片并按并排几何绘制，叠加两页的选区/高亮/笔记 *)
let render_fixed_spread_cur () =
  match !engine_canvas with
  | None ->
      fixed_view_rect_ref := None;
      fixed_spread_geom_ref := [||]
  | Some canvas ->
      let theme_mode = match !kernel_ref with
        | Some k -> (Kernel.get_ctx k).Plugin_intf.theme
        | None -> `Light
      in
      let theme = Styles.get_theme theme_mode in
      let theme_tag = fixed_theme_tag theme_mode in
      let force = !fixed_force_highres_ref in
      if not force then cancel_fixed_highres ();
      let (br, bg, bb) = theme.Styles.bg_color in
      (try Engine.set_canvas_bg canvas br bg bb with _ -> ());
      fixed_view_rect_ref := None;
      let geoms = spread_geometry () in
      fixed_spread_geom_ref := geoms;
      let pages = ref [] in
      let needs_highres = ref false in
      Array.iter (fun (g : spread_page_geom) ->
        let max_w, max_h =
          fixed_render_dims ~display_w:g.spg_w ~display_h:g.spg_h
        in
        let path, _used_preview, need_hi =
          fixed_resolve_page_image ~force ~theme_mode ~theme ~theme_tag
            ~page_idx:g.spg_index ~max_w ~max_h
        in
        if need_hi then needs_highres := true;
        if path <> "" then begin
          let ovs = ref [] in
          let add_range ?(style = Engine.Fo_fill)
              (color : int * int * int * int) ch_p s e =
            if ch_p = g.spg_index && e > s then
              List.iter (fun (x0, y0, x1, y1) ->
                ovs := { Engine.fo_x0 = x0; fo_y0 = y0;
                         fo_x1 = x1; fo_y1 = y1; fo_color = color;
                         fo_style = style } :: !ovs
              ) (fixed_range_rects_for_page ch_p s e)
          in
          let (sel_r, sel_g, sel_b) = current_highlight_rgb () in
          (match selection_range () with
           | Some (ch_p, s, e) -> add_range (sel_r, sel_g, sel_b, 90) ch_p s e
           | None -> ());
          (match !flash_range with
           | Some (ch_p, s, e) -> add_range (255, 225, 90, 150) ch_p s e
           | None -> ());
          List.iter (fun (h : Db.highlight) ->
            if h.Db.h_chapter_index = g.spg_index
               && h.Db.h_end_offset > h.Db.h_start_offset then begin
              let (hr, hg, hb) = highlight_rgb h in
              let style, alpha = highlight_fixed_overlay_style h in
              add_range ~style (hr, hg, hb, alpha)
                g.spg_index h.Db.h_start_offset h.Db.h_end_offset
            end
          ) !all_highlights_ref;
          List.iter (fun (n : Db.note) ->
            if n.Db.n_chapter_index = g.spg_index
               && n.Db.n_char_end_offset > n.Db.n_char_offset then
              add_range (255, 140, 110, 80)
                g.spg_index n.Db.n_char_offset n.Db.n_char_end_offset
          ) !all_notes_ref;
          List.iter (fun (n : Db.note) ->
            if n.Db.n_chapter_index = g.spg_index then
              List.iter (fun o -> ovs := o :: !ovs)
                (region_overlays_for_note n)
          ) !all_notes_ref;
          (match region_draft_overlay_for_page g.spg_index with
           | Some o -> ovs := o :: !ovs
           | None -> ());
          List.iter (fun o -> ovs := o :: !ovs)
            (drawing_handles_overlays_for_page g.spg_index);
          pages := {
            Engine.fcp_index = g.spg_index;
            fcp_image_path = path;
            fcp_x = g.spg_x;
            fcp_y = g.spg_y;
            fcp_w = g.spg_w;
            fcp_h = g.spg_h;
            fcp_rotation = !fixed_rotation_ref;
            fcp_overlays = List.rev !ovs;
            fcp_drawings = drawing_overlays_for_page g.spg_index;
          } :: !pages
        end
      ) geoms;
      if !needs_highres && not force then
        schedule_fixed_highres canvas (-2) theme_mode 0 0;
      Engine.render_fixed_continuous canvas (List.rev !pages)

let fixed_prefetch_token (canvas : Engine.canvas) (page_idx : int)
    (theme_mode : [ `Light | `Dark | `Paper | `Ocean | `Forest | `Custom ]) =
  (page_idx, canvas.Engine.width, canvas.Engine.height, fixed_fit_key (),
   !fixed_rotation_ref, fixed_theme_tag theme_mode, !fixed_render_path_ref)

(** 当前页显示完成后延迟预渲染前后相邻页（仅单页模式、PDF）：
    写入 Reader 的页面图片 LRU 缓存，翻页时直接命中，避免等待 PDFium 渲染 *)
let schedule_fixed_prefetch (canvas : Engine.canvas)
    (theme_mode : [ `Light | `Dark | `Paper | `Ocean | `Forest | `Custom ])
    (theme : Styles.theme) : unit =
  let page_idx = !engine_cur_page in
  let token = fixed_prefetch_token canvas page_idx theme_mode in
  if !fixed_prefetch_token_ref <> Some token then begin
    cancel_fixed_prefetch ();
    fixed_prefetch_token_ref := Some token;
    if !pdf_mode_ref && !fixed_mode_ref
       && not !fixed_continuous_ref && not !fixed_spread_ref
       && !fixed_page_count_ref > 1
       && (match !fixed_fit_ref with
           | Engine.Fit_zoom _ -> false  (* 放大模式不预取邻页，避免大 PDF 高清渲染卡顿 *)
           | _ -> true) then begin
      fixed_prefetch_timeout_ref :=
        Some (Bogue.Timeout.add 120 (fun () ->
          fixed_prefetch_timeout_ref := None;
          if !fixed_prefetch_token_ref = Some token
             && !fixed_mode_ref && !pdf_mode_ref
             && not !fixed_continuous_ref && not !fixed_spread_ref
             && !engine_cur_page = page_idx then begin
            match !kernel_ref with
            | Some kernel ->
                let prefetch p =
                  if p >= 0 && p < !fixed_page_count_ref then begin
                    let disp_w, disp_h =
                      fixed_display_dims_for_page canvas p
                    in
                    let mw, mh =
                      fixed_render_dims ~display_w:disp_w ~display_h:disp_h
                    in
                    ignore
                      (Kernel.request kernel "Reader"
                         (fixed_page_render_request theme_mode theme
                            (p + 1) mw mh))
                  end
                in
                prefetch (page_idx - 1);
                prefetch (page_idx + 1)
            | None -> ()
          end))
    end
  end

(** 渲染固定版式当前页：向 Reader 请求页面图片后按适配模式绘制，
    并在页面上叠加选区、高亮与笔记范围的半透明色块 *)
let render_fixed_cur () =
  if !fixed_continuous_ref && !pdf_mode_ref then begin
    cancel_fixed_prefetch ();
    render_fixed_continuous_cur ()
  end else if !fixed_spread_ref && !pdf_mode_ref then begin
    cancel_fixed_prefetch ();
    render_fixed_spread_cur ()
  end else
  match !engine_canvas with
  | None ->
      fixed_view_rect_ref := None;
      fixed_spread_geom_ref := [||]
  | Some canvas ->
      let theme_mode = match !kernel_ref with
        | Some k -> (Kernel.get_ctx k).Plugin_intf.theme
        | None -> `Light
      in
      let theme = Styles.get_theme theme_mode in
      let (br, bg, bb) = theme.Styles.bg_color in
      (try Engine.set_canvas_bg canvas br bg bb with _ -> ());
      let page_idx = !engine_cur_page in
      let page = page_idx + 1 in
      (* 按实际显示尺寸请求高清位图：高倍缩放自动向 PDFium 请求更高分辨率 *)
      let disp_w, disp_h = fixed_display_dims_for_page canvas page_idx in
      let max_w, max_h = fixed_render_dims ~display_w:disp_w ~display_h:disp_h in
      let cached_path =
        if !fixed_page_count_ref <= 0 then None
        else
          match !kernel_ref with
          | Some kernel ->
              (match Kernel.request kernel "Reader"
                       (fixed_page_render_peek_request theme_mode theme
                          page max_w max_h) with
               | Some p when p <> "" -> Some p
               | _ -> None)
          | None -> None
      in
      let theme_tag = fixed_theme_tag theme_mode in
      let preview_possible =
        cached_path = None
        && (not !fixed_force_highres_ref)
        && !fixed_render_page_ref = page_idx
        && !fixed_render_path_ref <> ""
        && Sys.file_exists !fixed_render_path_ref
      in
      (* 小幅放大（新请求尺寸不超过已渲染尺寸 1.5 倍）时直接缩放旧图，不触发重新渲染 *)
      let preview_reuse_only =
        preview_possible
        && (match !fixed_last_actual_dims_ref with
            | Some (pi, aw, ah, at) when pi = page_idx && at = theme_tag ->
                max_w <= int_of_float (float aw *. 1.5 +. 0.5)
                && max_h <= int_of_float (float ah *. 1.5 +. 0.5)
            | _ -> false)
      in
      let used_preview = preview_possible && not preview_reuse_only in
      let path =
        match cached_path with
        | Some p ->
            cancel_fixed_highres ();
            fixed_last_actual_dims_ref := Some (page_idx, max_w, max_h, theme_tag);
            p
        | None ->
            if preview_possible then begin
              if preview_reuse_only then begin
                cancel_fixed_highres ();
                !fixed_render_path_ref
              end else begin
                schedule_fixed_highres canvas page_idx theme_mode max_w max_h;
                !fixed_render_path_ref
              end
            end else begin
              cancel_fixed_highres ();
              let p =
                if !fixed_page_count_ref <= 0 then ""
                else
                  match !kernel_ref with
                  | Some kernel ->
                      (match Kernel.request kernel "Reader"
                         (fixed_page_render_request theme_mode theme
                            page max_w max_h) with
                       | Some p -> p
                       | None -> "")
                  | None -> ""
              in
              if p <> "" then
                fixed_last_actual_dims_ref :=
                  Some (page_idx, max_w, max_h, theme_tag);
              p
            end
      in
      fixed_render_path_ref := path;
      if path <> "" then fixed_render_page_ref := page_idx;
      let overlays = ref [] in
      let add_rects ?(style = Engine.Fo_fill)
          (color : int * int * int * int) ch s e =
        List.iter (fun (x0, y0, x1, y1) ->
          overlays := { Engine.fo_x0 = x0; fo_y0 = y0;
                        fo_x1 = x1; fo_y1 = y1; fo_color = color;
                        fo_style = style } :: !overlays
        ) (fixed_range_rects_for_page ch s e)
      in
      let (sel_r, sel_g, sel_b) = current_highlight_rgb () in
      (match selection_range () with
       | Some (ch, s, e) -> add_rects (sel_r, sel_g, sel_b, 90) ch s e
       | None -> ());
      (match !flash_range with
       | Some (ch, s, e) -> add_rects (255, 225, 90, 150) ch s e
       | None -> ());
      List.iter (fun (h : Db.highlight) ->
        if h.Db.h_chapter_index >= 0
           && h.Db.h_end_offset > h.Db.h_start_offset then begin
          let (hr, hg, hb) = highlight_rgb h in
          let style, alpha = highlight_fixed_overlay_style h in
          add_rects ~style (hr, hg, hb, alpha)
            h.Db.h_chapter_index h.Db.h_start_offset h.Db.h_end_offset
        end
      ) !page_highlights;
      List.iter (fun (n : Db.note) ->
        if n.Db.n_chapter_index >= 0
           && n.Db.n_char_end_offset > n.Db.n_char_offset then
          add_rects (255, 140, 110, 80)
            n.Db.n_chapter_index n.Db.n_char_offset n.Db.n_char_end_offset
      ) !page_notes;
      List.iter (fun (n : Db.note) ->
        if n.Db.n_chapter_index = !engine_cur_page then
          List.iter (fun o -> overlays := o :: !overlays)
            (region_overlays_for_note n)
      ) !page_notes;
      (match region_draft_overlay_for_page !engine_cur_page with
       | Some o -> overlays := o :: !overlays
       | None -> ());
      List.iter (fun o -> overlays := o :: !overlays)
        (drawing_handles_overlays_for_page !engine_cur_page);
      let rect =
        Engine.render_fixed_page ~fit:!fixed_fit_ref
          ~offset_x:(int_of_float (Float.round !fixed_pan_x_ref))
          ~offset_y:(int_of_float (Float.round !fixed_pan_y_ref))
          ~rotation:!fixed_rotation_ref
          ~overlays:(List.rev !overlays)
          ~drawings:(drawing_overlays_for_page !engine_cur_page)
          canvas path
      in
      fixed_view_rect_ref := rect;
      if path <> "" then begin
        if used_preview then cancel_fixed_prefetch ()
        else schedule_fixed_prefetch canvas theme_mode theme
      end;
      if path = "" then
        Printf.eprintf "[Render] fixed page %d render failed or empty
%!" page

(** 渲染当前页 *)
let render_cur () =
  if !fixed_mode_ref then render_fixed_cur ()
  else
  match !engine_font, !engine_canvas with
  | Some font, Some canvas ->
      let t0 = Unix.gettimeofday () in
      let theme_mode = match !kernel_ref with
        | Some k -> (Kernel.get_ctx k).Plugin_intf.theme
        | None -> `Light
      in
      let theme = Styles.get_theme theme_mode in
      let (tr, tg, tb) = theme.Styles.text_color in
      let color = Tsdl.Sdl.Color.create ~r:tr ~g:tg ~b:tb ~a:255 in
      let (br, bg, bb) = theme.Styles.bg_color in
      (try Engine.set_canvas_bg canvas br bg bb with _ -> ());
      let underlines = current_underlines () in
      let cover_image =
        if is_front_cover_page !engine_cur_page
           || (!cover_chapter_index_ref >= 0
               && !cover_chapter_index_ref < Array.length !ch_page_offset
               && chapter_of_page !engine_cur_page = !cover_chapter_index_ref
               && page_in_chapter !cover_chapter_index_ref !engine_cur_page = 0)
        then !cover_image_path_ref
        else None
      in
      (match List.nth_opt !engine_pages !engine_cur_page with
       | Some page ->
           (* 封面页显示封面图片，不绘制原封面文字 *)
           let page =
             match cover_image with
             | Some _ -> { page with Engine.lines = [] }
             | None -> page
           in
           Engine.render_page canvas font page color
             ~x0:!Menubar.margin_left_ref ~y0:!Menubar.margin_top_ref
             ~char_spacing:!Menubar.char_spacing_ref
             ~marks:(selection_flash_marks ()) ~underlines ~cover_image
       | None -> ());
      let t1 = Unix.gettimeofday () in
      if t1 -. t0 > 0.05 then
        Printf.eprintf "[Render] render_cur: %.3fs page:%d\n%!" (t1 -. t0) !engine_cur_page
  | _ -> ()

let () = fixed_render_cur_ref := render_cur

(** 只刷新选区/闪烁图层，不重绘整页文字（拖动划词时使用，避免闪烁） *)
let render_marks_only () =
  if !fixed_mode_ref then render_cur ()
  else
  match !engine_canvas with
  | Some canvas -> Engine.update_marks canvas (selection_flash_marks ())
  | None -> ()

(** 只刷新高亮/笔记下划线图层（复用缓存页内容），增删笔记时避免整页重绘。
    同步刷新选区/闪烁层，避免应用高亮颜色后旧选区预览色块残留在新高亮之上。 *)
let render_underlines_only () =
  if !fixed_mode_ref then render_cur ()
  else
  match !engine_canvas with
  | Some canvas ->
      Engine.update_marks_and_underlines canvas
        (selection_flash_marks ()) (current_underlines ())
  | None -> ()

(** 短暂高亮一段原文（单击笔记/高亮卡片时提示对应段落） *)
let flash_text_range (ch : int) (s : int) (e : int) =
  (match !flash_timeout with
   | Some t -> Bogue.Timeout.cancel t
   | None -> ());
  flash_range := Some (ch, s, e);
  render_marks_only ();
  flash_timeout := Some (Bogue.Timeout.add 1600 (fun () ->
    flash_timeout := None;
    flash_range := None;
    render_marks_only ()))

(** 根据范围查找已存在的高亮/笔记：优先精确范围，其次包含在已有范围内 *)
let find_highlight_for_range (ch : int) (s : int) (e : int)
    : Db.highlight option =
  let source = if !fixed_mode_ref then !all_highlights_ref else !page_highlights in
  let exact = List.find_opt (fun (h : Db.highlight) ->
      h.Db.h_chapter_index = ch
      && h.Db.h_start_offset = s && h.Db.h_end_offset = e) source in
  match exact with
  | Some _ as r -> r
  | None ->
      List.find_opt (fun (h : Db.highlight) ->
        h.Db.h_chapter_index = ch
        && h.Db.h_end_offset > h.Db.h_start_offset
        && h.Db.h_start_offset <= s && e <= h.Db.h_end_offset) source

let find_note_for_range ?highlight_id (ch : int) (s : int) (e : int)
    : Db.note option =
  let source_notes = if !fixed_mode_ref then !all_notes_ref else !page_notes in
  let candidates =
    List.filter (fun (n : Db.note) ->
      n.Db.n_chapter_index = ch
      && n.Db.n_char_end_offset > n.Db.n_char_offset) source_notes in
  let exact = List.find_opt (fun (n : Db.note) ->
      n.Db.n_char_offset = s && n.Db.n_char_end_offset = e) candidates in
  match exact with
  | Some _ as r -> r
  | None ->
      let linked =
        match highlight_id with
        | Some hid ->
            List.find_opt (fun (n : Db.note) -> n.Db.n_highlight_id = Some hid)
              candidates
        | None -> None
      in
      match linked with
      | Some _ as r -> r
      | None ->
          List.find_opt (fun (n : Db.note) ->
            n.Db.n_char_offset <= s && e <= n.Db.n_char_end_offset) candidates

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

(* ── 右键菜单：高亮/取消高亮、笔记/删除笔记、翻译 ── *)

let stop_selection_menu_poll () =
  incr selection_menu_gen;
  (match !selection_menu_poll with
   | Some t -> Bogue.Timeout.cancel t
   | None -> ());
  selection_menu_poll := None;
  selection_menu_bounds := None;
  selection_menu_armed := false

let close_selection_menu () =
  cancel_palette_click ();
  stop_selection_menu_poll ();
  match !selection_menu_ref with
  | Some (popup, screen) ->
      Bogue.Layout.hide ~duration:0 popup;
      Bogue.Layout.hide ~duration:0 screen
  | None -> ()

let () = close_selection_menu_ref := close_selection_menu

(** 主题/语言变化后销毁旧的右键菜单，下次右键时按当前配色和文案重新创建 *)
let reset_selection_menu () =
  close_selection_menu ();
  match !selection_menu_ref with
  | None -> ()
  | Some (popup, screen) ->
      (match !root_layout_ref with
       | Some root ->
           (try
              let rooms = Bogue.Layout.get_rooms root in
              let same_room a b =
                Bogue__B_layout.equal
                  (Obj.magic a : Bogue__B_layout.room)
                  (Obj.magic b : Bogue__B_layout.room)
              in
              let kept =
                List.filter (fun r ->
                    not (same_room r popup)
                    && not (same_room r screen)) rooms
              in
              Bogue.Layout.set_rooms root ~sync:false kept
            with _ -> ())
       | None -> ());
      selection_menu_ref := None;
      selection_menu_highlight_btn := None;
      selection_menu_note_btn := None;
      selection_menu_palette_btn := None

let rec poll_selection_menu gen =
  if gen <> !selection_menu_gen then ()
  else match !selection_menu_bounds with
  | None -> ()
  | Some (bx, by, bw, bh) ->
      let mask, _ = Tsdl.Sdl.get_mouse_state () in
      (* 只响应左键：右键用于打开/重新定位菜单，避免按住或快速连点右键时误关 *)
      let left_pressed = Int32.logand mask Tsdl.Sdl.Button.lmask <> 0l in
      let elapsed = Unix.gettimeofday () -. !selection_menu_opened_at in
      if elapsed >= 0.12 then begin
        if not !selection_menu_armed then begin
          (* 打开菜单的那次点击先松开，之后再检测下一次点击 *)
          if not left_pressed then selection_menu_armed := true
        end else if left_pressed then begin
          let x, y = Bogue.Mouse.pos () in
          if x < bx || x > bx + bw || y < by || y > by + bh then
            close_selection_menu ()
        end
      end;
      if gen = !selection_menu_gen && !selection_menu_bounds <> None then
        selection_menu_poll :=
          Some (Bogue.Timeout.add 15 (fun () -> poll_selection_menu gen))

let on_selection_menu_copy () =
  let range = !menu_range_ref in
  close_selection_menu ();
  match range with
  | Some (ch, s, e) ->
      let text = selected_text ch s e in
      if text <> "" then
        (try ignore (Tsdl.Sdl.set_clipboard_text text) with _ -> ())
  | None -> ()

let on_selection_menu_highlight () =
  let range = !menu_range_ref in
  let existing = !menu_highlight_ref in
  close_selection_menu ();
  match range, existing with
  | Some _, Some h ->
      (* 已高亮：取消高亮 *)
      reset_selection ();
      delete_highlight_by_id h.Db.h_id
  | Some (ch, s, e), None ->
      (* 未高亮：使用上次设置的颜色正常创建高亮 *)
      reset_selection ();
      add_highlight_range ~color:(current_highlight_color ()) ch s e
  | _ -> ()

let on_selection_menu_note () =
  let range = !menu_range_ref in
  let existing_note = !menu_note_ref in
  let existing_highlight = !menu_highlight_ref in
  close_selection_menu ();
  match range with
  | Some (ch, s, e) ->
      (match existing_note with
       | Some n ->
           (* 已有笔记：删除笔记 *)
           reset_selection ();
           delete_note_by_id n.Db.n_id
       | None ->
           (* 没有笔记：新建空白笔记并打开 editor 编辑 *)
           create_blank_note_for_range ch s e existing_highlight)
  | None -> ()

(* 右键调色板/样式：已有高亮则修改颜色或样式，未高亮则按点击的颜色/样式新建 *)
let apply_highlight_color (ch : int) (s : int) (e : int)
    (existing : Db.highlight option) (color : string) =
  let color = remember_highlight_color color in
  reset_selection ();
  match existing with
  | Some h ->
      (match !db_ref with
       | Some db ->
           (try Db.update_highlight_color db h.Db.h_id color with _ -> ())
       | None -> ());
      refresh_page_highlights ();
      render_underlines_only ();
      !refresh_notes_ref ()
  | None ->
      add_highlight_range ~color ~style:"highlight" ch s e

let on_selection_menu_color (color : string) =
  let range = !menu_range_ref in
  let existing = !menu_highlight_ref in
  close_selection_menu ();
  match range with
  | Some (ch, s, e) -> apply_highlight_color ch s e existing color
  | None -> ()

(** 「...」按钮：单击把当前高亮/选区改为上次设置的颜色，双击打开色盘选择颜色 *)
let on_selection_menu_palette_click () =
  let now = Unix.gettimeofday () in
  match !menu_range_ref with
  | None -> ()
  | Some (ch, s, e) ->
      let existing = !menu_highlight_ref in
      if !palette_click_pending && now -. !palette_click_last <= 0.35 then begin
        cancel_palette_click ();
        close_selection_menu ();
        !show_highlight_palette_ref ch s e existing
      end else begin
        cancel_palette_click ();
        palette_click_last := now;
        palette_click_pending := true;
        let gen = !palette_click_gen in
        palette_click_timeout :=
          Some (Bogue.Timeout.add 360 (fun () ->
            if gen = !palette_click_gen && !palette_click_pending then begin
              palette_click_pending := false;
              palette_click_timeout := None;
              close_selection_menu ();
              apply_highlight_color ch s e existing (custom_highlight_color ())
            end))
      end

let on_selection_menu_style (style : string) =
  let range = !menu_range_ref in
  let existing = !menu_highlight_ref in
  close_selection_menu ();
  match range with
  | Some (ch, s, e) ->
      reset_selection ();
      (match existing with
       | Some h ->
           (match !db_ref with
            | Some db ->
                (try Db.update_highlight_style db h.Db.h_id style with _ -> ())
            | None -> ());
           refresh_page_highlights ();
           render_underlines_only ();
           !refresh_notes_ref ()
       | None ->
           add_highlight_range ~color:(current_highlight_color ()) ~style ch s e)
  | None -> ()

(** 色块行末「...」按钮的配色：背景为当前高亮颜色，文字按亮度自动取黑/白 *)
let palette_button_palette ((r, g, b) : int * int * int) =
  let dark = 0.299 *. float r +. 0.587 *. float g +. 0.114 *. float b < 150.0 in
  let hover = if dark then rgb_shift (r, g, b) 24 else rgb_shift (r, g, b) (-16) in
  let press = if dark then rgb_shift (r, g, b) 36 else rgb_shift (r, g, b) (-28) in
  let border = if dark then rgb_shift (r, g, b) 45 else rgb_shift (r, g, b) (-45) in
  let fg = if dark then (255, 255, 255) else (24, 24, 24) in
  (hover, press, border, fg)

let build_selection_menu (root : Bogue.Layout.t) : Bogue.Layout.t * Bogue.Layout.t =
  let open Bogue in
  let theme_mode =
    match !kernel_ref with
    | Some k -> (Kernel.get_ctx k).Plugin_intf.theme
    | None -> `Light
  in
  let (r, g, b) = (Styles.get_theme theme_mode).Styles.sidebar_bg in
  let menu_w = 220 in
  let item text action =
    Layout.resident ~w:menu_w ~h:30
      (Widget.button ~kind:Button.Trigger text ~action) in
  let highlight_btn =
    Widget.button ~kind:Button.Trigger (Locale.tr "menu.highlight")
      ~action:(fun _ -> on_selection_menu_highlight ()) in
  let note_btn =
    Widget.button ~kind:Button.Trigger (Locale.tr "menu.new_note")
      ~action:(fun _ -> on_selection_menu_note ()) in
  selection_menu_highlight_btn := Some highlight_btn;
  selection_menu_note_btn := Some note_btn;
  let swatch color =
    let rgb =
      match parse_hex_color color with Some c -> c | None -> (255, 224, 102)
    in
    let border_line =
      Style.mk_line ~color:(Draw.opaque (110, 110, 110)) ~width:1 ()
    in
    let style =
      Style.create
        ~background:(Style.Solid (Draw.opaque rgb))
        ~border:(Style.mk_border border_line) ()
    in
    let box = Widget.box ~w:22 ~h:22 ~style () in
    Widget.on_click ~click:(fun _ -> on_selection_menu_color color) box;
    Layout.resident ~w:22 ~h:22 box
  in
  let palette_btn =
    let default_rgb = custom_highlight_rgb () in
    let (hover, press, border, fg) = palette_button_palette default_rgb in
    let label =
      Label.create ~size:12 ~align:Draw.Center ~fg:(Draw.opaque fg) "..."
    in
    let btn =
      Widget.button ~kind:Button.Trigger ~label
        ~bg_off:(Style.opaque_bg default_rgb)
        ~bg_on:(Style.opaque_bg press)
        ~bg_over:(Some (Style.opaque_bg hover))
        ~border_color:(Draw.opaque border)
        ~action:(fun _ -> on_selection_menu_palette_click ())
        "..."
    in
    selection_menu_palette_btn := Some btn;
    Layout.resident ~w:22 ~h:22 btn
  in
  let color_row =
    Layout.flat ~sep:4 ~hmargin:4 ~vmargin:2 ~align:Draw.Center
      (List.map swatch highlight_palette @ [palette_btn])
  in
  let style_button key style =
    let text = Locale.tr key in
    let btn = Widget.button ~kind:Button.Trigger text
        ~action:(fun _ -> on_selection_menu_style style) in
    Layout.resident ~w:68 ~h:26 btn
  in
  let style_row =
    Layout.flat ~sep:4 ~hmargin:4 ~vmargin:2 ~align:Draw.Center [
      style_button "menu.style_highlight" "highlight";
      style_button "menu.style_underline" "underline";
      style_button "menu.style_strikethrough" "strikethrough";
    ]
  in
  let divider =
    Layout.resident ~w:menu_w ~h:1
      (Widget.box ~w:menu_w ~h:1
         ~style:(Style.of_bg
                   (Style.opaque_bg (rgb_mix (r, g, b) (255, 255, 255) 0.15)))
         ())
  in
  let popup = Layout.tower ~name:"selection_menu" ~sep:2 ~margins:6
      ~background:(Layout.opaque_bg (r, g, b)) [
        item (Locale.tr "menu.copy")
          (fun _ -> on_selection_menu_copy ());
        Layout.resident ~w:menu_w ~h:30 highlight_btn;
        Layout.resident ~w:menu_w ~h:30 note_btn;
        divider;
        color_row;
        style_row;
        divider;
        item (Locale.tr "menu.translate")
          (fun _ ->
            let range = !menu_range_ref in
            close_selection_menu ();
            match range with
            | Some range -> !start_translation_ref range
            | None -> ());
      ] in
  let screen = Popup.attach root popup in
  Layout.disable_resize popup;
  (* 点击菜单外任意区域（由全屏透明遮罩接收）自动关闭菜单；
     刚打开时短暂免疫，避免快速连点右键/点击穿透把菜单误关；
     点在菜单范围内的空白边距/分隔线上也不关闭 *)
  let screen_widget = Layout.widget screen in
  Widget.add_connection screen_widget
    (Widget.connect_main screen_widget screen_widget
       (fun _ _ ev ->
         let kind = Trigger.event_kind ev in
         let elapsed = Unix.gettimeofday () -. !selection_menu_opened_at in
         let button =
           if kind = `Mouse_button_down
           then Tsdl.Sdl.Event.get ev Tsdl.Sdl.Event.mouse_button_button
           else 0
         in
         let allowed =
           match kind with
           | `Mouse_button_down when button = 1 -> elapsed >= 0.12
           | `Mouse_button_down when button = 3 -> elapsed >= 0.5
           | `Finger_down -> elapsed >= 0.12
           | _ -> false
         in
         if allowed then begin
           let x, y =
             try Mouse.pointer_pos ev with _ -> Mouse.pos ()
           in
           let inside =
             match !selection_menu_bounds with
             | Some (bx, by, bw, bh) ->
                 x >= bx && x <= bx + bw && y >= by && y <= by + bh
             | None -> false
           in
           if not inside then close_selection_menu ()
         end)
       Trigger.buttons_down);
  (popup, screen)

(** 更新色块行末「...」按钮的背景为当前高亮颜色（无高亮时为默认黄色） *)
let set_palette_button_color (rgb : int * int * int) =
  match !selection_menu_palette_btn with
  | None -> ()
  | Some w ->
      (try
         let open Bogue in
         let (hover, press, border, fg) = palette_button_palette rgb in
         let mk bg border_col =
           Bogue__B_style.create
             ~background:(Bogue__B_style.opaque_bg bg)
             ~border:(Bogue__B_style.mk_border
                        (Bogue__B_style.mk_line
                           ~color:(Bogue__B_draw.opaque border_col)
                           ~width:1 ()))
             ()
         in
         let btn = Bogue__B_widget.get_button (Obj.magic w : Bogue__B_widget.t) in
         Bogue__B_box.set_style btn.Bogue__B_button.box_off (mk rgb border);
         Bogue__B_box.set_style btn.Bogue__B_button.box_on (mk press border);
         (match btn.Bogue__B_button.box_over with
          | Some b -> Bogue__B_box.set_style b (mk hover border)
          | None -> ());
         Bogue__B_label.set_fg_color btn.Bogue__B_button.label_on
           (Bogue__B_draw.opaque fg);
         Bogue__B_label.set_fg_color btn.Bogue__B_button.label_off
           (Bogue__B_draw.opaque fg);
         Widget.update w
       with _ -> ())

let show_selection_menu (x : int) (y : int) (range : int * int * int) =
  match !root_layout_ref with
  | None -> ()
  | Some root ->
      let popup, screen =
        match !selection_menu_ref with
        | Some pair -> pair
        | None ->
            let pair = build_selection_menu root in
            selection_menu_ref := Some pair;
            pair
      in
      let ch, s, e = range in
      let existing_highlight = find_highlight_for_range ch s e in
      let existing_note =
        find_note_for_range
          ?highlight_id:(Option.map (fun (h : Db.highlight) -> h.Db.h_id)
                            existing_highlight)
          ch s e
      in
      menu_range_ref := Some range;
      menu_highlight_ref := existing_highlight;
      menu_note_ref := existing_note;
      (match !selection_menu_highlight_btn with
       | Some w ->
           Bogue.Widget.set_text w
             (if existing_highlight <> None then Locale.tr "menu.unhighlight"
              else Locale.tr "menu.highlight")
       | None -> ());
      (match !selection_menu_note_btn with
       | Some w ->
           Bogue.Widget.set_text w
             (if existing_note <> None then Locale.tr "menu.delete_note"
              else Locale.tr "menu.new_note")
       | None -> ());
      let palette_rgb = custom_highlight_rgb () in
      set_palette_button_color palette_rgb;
      Bogue.Layout.show ~duration:0 popup;
      Bogue.Layout.show ~duration:0 screen;
      selection_menu_opened_at := Unix.gettimeofday ();
      let rw = Bogue.Layout.width root in
      let rh = Bogue.Layout.height root in
      let pw = Bogue.Layout.width popup in
      let ph = Bogue.Layout.height popup in
      let px = max 4 (min x (max 4 (rw - pw - 4))) in
      let py = max 4 (min y (max 4 (rh - ph - 4))) in
      Bogue.Layout.setx popup px;
      Bogue.Layout.sety popup py;
      stop_selection_menu_poll ();
      selection_menu_bounds := Some (px, py, pw, ph);
      let gen = !selection_menu_gen in
      selection_menu_poll :=
        Some (Bogue.Timeout.add 15 (fun () -> poll_selection_menu gen))

(** 状态栏最多显示两行且高度固定：避免窗口宽度因侧栏显示/隐藏变化时
    状态栏换行数变化，进而带动正文区高度变化触发全书重排。
    超出两行的内容在第二行末尾以省略号截断。 *)
let status_max_lines = 2

let prev_utf8_boundary (s : string) (pos : int) : int =
  let rec loop p =
    if p <= 0 then 0
    else if (Char.code s.[p - 1]) land 0xC0 = 0x80 then loop (p - 1)
    else p - 1
  in
  loop (min pos (String.length s))

let truncate_text_with_ellipsis (font : Engine.font) ~(max_w : int)
    (s : string) : string =
  let ell = "…" in
  let ell_w = Engine.display_width font ~char_spacing:0 ell in
  if max_w <= ell_w then ell
  else
    let rec loop end_pos =
      let sub = String.sub s 0 end_pos in
      if Engine.display_width font ~char_spacing:0 sub + ell_w <= max_w
      then sub ^ ell
      else if end_pos = 0 then ell
      else loop (prev_utf8_boundary s end_pos)
    in
    loop (String.length s)

(** 按当前窗口宽度重新排版并绘制状态栏文本，返回固定的状态栏高度。
    状态栏用阅读引擎排版，CJK 长标题逐字换行，最多两行。 *)
let update_status_canvas () =
  match !status_canvas_ref, !status_font_ref with
  | Some canvas, Some font ->
      let w = max 100 !status_width_ref in
      canvas.Engine.width <- w;
      let max_w = max 80 (w - 20) in
      let lines =
        Engine.layout_text font ~max_width:max_w !status_text_ref
      in
      let lines =
        if List.length lines > status_max_lines then begin
          let rec take n = function
            | [] -> []
            | l :: rest ->
                if n <= 1 then
                  let s =
                    truncate_text_with_ellipsis font ~max_w l.Engine.text
                  in
                  [{ l with Engine.text = s;
                            width = Engine.display_width font ~char_spacing:0 s }]
                else l :: take (n - 1) rest
          in
          take status_max_lines lines
        end else lines
      in
      let lines =
        match lines with
        | [] -> [{ Engine.text = ""; width = 0; height = font.Engine.line_skip;
                   start_off = 0; end_off = 0; image = None; parts = [] }]
        | l -> l
      in
      let content_h = List.length lines * font.Engine.line_skip in
      let h = max Styles.statusbar_height
          (status_max_lines * font.Engine.line_skip + 4) in
      canvas.Engine.height <- h;
      let theme_mode = match !kernel_ref with
        | Some k -> (Kernel.get_ctx k).Plugin_intf.theme
        | None -> `Light
      in
      let theme = Styles.get_theme theme_mode in
      let (tr, tg, tb) = theme.Styles.text_color in
      let (br, bg, bb) = theme.Styles.bg_color in
      Engine.set_canvas_bg canvas br bg bb;
      Engine.render_page ~y0:(max 0 ((h - content_h) / 2)) canvas font
        { Engine.lines = lines; total_height = content_h }
        (Tsdl.Sdl.Color.create ~r:tr ~g:tg ~b:tb ~a:255);
      h
  | _ -> !status_height_ref

let refresh_statusbar () =
  match !kernel_ref with
  | Some kernel ->
      let ctx = Kernel.get_ctx kernel in
      let total = List.length !engine_pages in
      let cur = if total = 0 then 0 else !engine_cur_page + 1 in
      let info = match ctx.Plugin_intf.current_book with
        | Some book ->
            let spread_range =
              if !fixed_mode_ref && !pdf_mode_ref && !fixed_spread_ref
                 && total > 0 then
                let cur0 = max 0 (min (total - 1) !engine_cur_page) in
                let left = (cur0 / 2) * 2 in
                let right = min (total - 1) (left + 1) in
                if right > left then Some (left, right) else None
              else None
            in
            (match spread_range with
             | Some (left, right) ->
                 let fmt = Scanf.format_from_string
                     (Locale.tr "status.page_spread") "%d %d %d %s %s" in
                 Printf.sprintf fmt (left + 1) (right + 1) total
                   book.Plugin_intf.title book.Plugin_intf.author
             | None ->
                 let fmt = Scanf.format_from_string (Locale.tr "status.page") "%d %d %s %s" in
                 Printf.sprintf fmt
                   cur total book.Plugin_intf.title book.Plugin_intf.author)
        | None -> Locale.tr "status.no_book" in
      status_text_ref := info;
      (match !status_canvas_ref with
       | Some _ ->
           let h = update_status_canvas () in
           if h <> !status_height_ref then begin
             status_height_ref := h;
             !relayout_ref ()
           end
       | None -> ())
  | None -> ()

let go_page delta =
  let total = List.length !engine_pages in
  if total = 0 then () else
  let new_page =
    if !fixed_mode_ref && !pdf_mode_ref && !fixed_spread_ref then
      let left = (!engine_cur_page / 2) * 2 in
      if delta > 0 then left + 2
      else if delta < 0 then left - 2
      else !engine_cur_page
    else !engine_cur_page + delta
  in
  if new_page >= 0 && new_page < total then begin
    reset_selection ();
    engine_cur_page := new_page;
    if !fixed_mode_ref then begin
      if !fixed_continuous_ref && !pdf_mode_ref then begin
        continuous_scroll_pending_ref := Some new_page;
        fixed_clamp_pan ()
      end else
        fixed_reset_pan ()
    end;
    refresh_page_highlights ();
    refresh_page_notes ();
    render_cur ();
    refresh_statusbar ();
    (try !thumbnails_page_changed_ref () with _ -> ());
    !refresh_notes_ref ();
    save_current_anchor ();
    (match !db_ref, !kernel_ref with
     | Some d, Some k ->
         let ctx = Kernel.get_ctx k in
         let book_id = match ctx.Plugin_intf.current_book with
           | Some b -> b.Plugin_intf.id | None -> "" in
         if book_id <> "" then Db.save_setting d ("page_" ^ book_id) (string_of_int new_page)
     | _ -> ());
    (match !kernel_ref with
     | Some kernel -> Kernel.go_to_page kernel (new_page + 1)
     | None -> ())
  end

(** 跳转到指定页，如果目标章节未排版则立即排版 *)
let go_page_abs page =
  let total = List.length !engine_pages in
  if total = 0 then () else
  let new_page = page - 1 in
  let continuous = !fixed_mode_ref && !pdf_mode_ref && !fixed_continuous_ref in
  if new_page >= 0 && new_page < total
     && (new_page <> !engine_cur_page || continuous) then begin
    reset_selection ();
    (* 找到目标页属于哪个章节，未排版则立即排版 *)
    let ch_idx = ref (-1) in
    for i = Array.length !ch_page_offset - 1 downto 0 do
      if !ch_page_offset.(i) <= new_page then (ch_idx := i; ())
    done;
    (match !ch_idx with
     | i when i >= 0 && i < Array.length !ch_pages_cache ->
         if !ch_pages_cache.(i) = None then layout_chapter i
     | _ -> ());
    engine_cur_page := new_page;
    if !fixed_mode_ref then begin
      if continuous then begin
        continuous_scroll_pending_ref := Some new_page;
        fixed_clamp_pan ()
      end else
        fixed_reset_pan ()
    end;
    refresh_page_highlights ();
    refresh_page_notes ();
    render_cur ();
    refresh_statusbar ();
    (try !thumbnails_page_changed_ref () with _ -> ());
    !refresh_notes_ref ();
    save_current_anchor ();
    (match !db_ref, !kernel_ref with
     | Some d, Some k ->
         let ctx = Kernel.get_ctx k in
         let book_id = match ctx.Plugin_intf.current_book with
           | Some b -> b.Plugin_intf.id | None -> "" in
         if book_id <> "" then Db.save_setting d ("page_" ^ book_id) (string_of_int new_page)
     | _ -> ());
    (match !kernel_ref with
     | Some kernel -> Kernel.go_to_page kernel (new_page + 1)
     | None -> ())
  end

let () = go_page_abs_ref := go_page_abs

(** 章节切换：delta=1 下一章，delta=-1 上一章；跳到目标章节起始页 *)
let go_chapter (delta : int) : unit =
  if !fixed_mode_ref then begin
    (* 固定版式：PageUp/PageDown 按目录（书签）条目跳转；无目录时逐页翻页 *)
    let pages =
      match !kernel_ref with
      | Some kernel ->
          (match Kernel.request kernel "Reader" "get_toc" with
           | Some raw ->
               (try
                  match Yojson.Basic.from_string raw with
                  | `List items ->
                      items
                      |> List.filter_map (function
                           | `Assoc fields ->
                               (match List.assoc_opt "page" fields with
                                | Some (`Int p) when p > 0 -> Some p
                                | _ -> None)
                           | _ -> None)
                      |> List.sort_uniq compare
                  | _ -> []
                with _ -> [])
           | None -> [])
      | None -> []
    in
    if pages = [] then go_page delta
    else begin
      let cur = !engine_cur_page + 1 in
      let target =
        if delta > 0 then List.find_opt (fun p -> p > cur) pages
        else List.fold_left (fun acc p -> if p < cur then Some p else acc) None pages
      in
      match target with
      | Some p -> go_page_abs p
      | None -> ()
    end
  end else
  let nch = Array.length !ch_page_offset in
  if nch > 0 then begin
    let starts =
      List.init nch (fun i ->
        let off = !ch_page_offset.(i) in
        let corrected =
          if i < Array.length !corrected_pages then !corrected_pages.(i)
          else off + 1
        in
        (i, max 0 (corrected - 1)))
      |> List.filter (fun (i, _) ->
        match Array.get !ch_pages_cache i with
        | Some (_ :: _) -> true
        | _ -> false)
    in
    let cur_page = !engine_cur_page in
    let cur_ch = chapter_of_page cur_page in
    let target =
      if is_front_cover_page cur_page then
        if delta > 0 then
          (match List.find_opt (fun (i, _) -> i = 0) starts with
           | Some (_, s) -> Some s
           | None -> (match starts with (_, s) :: _ -> Some s | [] -> None))
        else None
      else if delta > 0 then
        List.find_map (fun (i, s) -> if i > cur_ch then Some s else None) starts
      else
        List.fold_left (fun acc (i, s) ->
          if i < cur_ch then Some s else acc) None starts
    in
    match target with
    | Some page0 -> go_page_abs (page0 + 1)
    | None -> ()
  end

(* ── 目录栏 ── *)

(** TOC 条目 *)
type toc_item = {
  toc_index : int;  (* 在原始 TOC 中的稳定索引，用于折叠状态 *)
  toc_title : string;
  toc_page  : int;
  toc_depth : int;
  toc_has_children : bool;
}

(** 折叠状态：key = toc 索引, value = true 表示已折叠 *)
let toc_collapsed : (int, bool) Hashtbl.t = Hashtbl.create 32

(** 前向声明，稍后由 refresh_toc 填充 *)
let do_refresh_toc : (unit -> unit) ref = ref (fun () -> ())
let do_refresh_menubar : (unit -> unit) ref = ref (fun () -> ())
let do_refresh_toolbar : (unit -> unit) ref = ref (fun () -> ())
let menu_cbs_ref : Menubar.menu_callbacks option ref = ref None

(* ── PDF 视图操作：工具切换、缩放、旋转、适合页面/宽度、滚动 ── *)

let refresh_pdf_toolbar () =
  try !do_refresh_toolbar () with _ -> ()

let fixed_current_relative_zoom () =
  if !fixed_spread_ref && !pdf_mode_ref then begin
    match spread_metrics () with
    | Some m when m.sm_base_scale > 0.0 ->
        (match !fixed_fit_ref with
         | Engine.Fit_zoom z -> z
         | _ -> m.sm_scale /. m.sm_base_scale)
    | _ ->
        (match !fixed_fit_ref with
         | Engine.Fit_zoom z -> z
         | _ -> !fixed_zoom_ref)
  end else if !fixed_continuous_ref && !pdf_mode_ref then begin
    match !engine_canvas with
    | None -> !fixed_zoom_ref
    | Some canvas ->
        let sizes = ensure_fixed_page_sizes () in
        if Array.length sizes = 0 then !fixed_zoom_ref
        else begin
          let idx =
            if !engine_cur_page >= 0
               && !engine_cur_page < Array.length sizes then !engine_cur_page
            else 0
          in
          let w_pt, h_pt = sizes.(idx) in
          let rot = ((!fixed_rotation_ref mod 360) + 360) mod 360 in
          let rotated = rot = 90 || rot = 270 in
          let rw, rh =
            if rotated then (max 1.0 h_pt, max 1.0 w_pt)
            else (max 1.0 w_pt, max 1.0 h_pt)
          in
          let cw = float (max 1 canvas.Engine.width) in
          let ch = float (max 1 canvas.Engine.height) in
          let base = min (cw /. rw) (ch /. rh) in
          let scale =
            match !fixed_fit_ref with
            | Engine.Fit_page -> base
            | Engine.Fit_width -> cw /. rw
            | Engine.Fit_actual -> 1.0
            | Engine.Fit_zoom z -> base *. z
          in
          if base > 0.0 then scale /. base else !fixed_zoom_ref
        end
  end else
  match !fixed_view_rect_ref with
  | Some r when r.Engine.fx_base_scale > 0.0 ->
      r.Engine.fx_scale /. r.Engine.fx_base_scale
  | _ ->
      (match !fixed_fit_ref with
       | Engine.Fit_zoom z -> z
       | _ -> !fixed_zoom_ref)

let continuous_page_at_scroll (geoms : continuous_page_geom array)
    (scroll : float) (viewport_h : float) : int =
  let n = Array.length geoms in
  if n = 0 then 0
  else begin
    let ref_y = scroll +. viewport_h *. 0.25 in
    let cur = ref 0 in
    (try
       for i = 0 to n - 1 do
         let g = geoms.(i) in
         if ref_y >= g.cg_top then begin
           if ref_y < g.cg_top +. g.cg_h then begin
             cur := i;
             raise Exit
           end else
             cur := i
         end
       done
     with Exit -> ());
    !cur
  end

let sync_continuous_current_page () =
  if !fixed_continuous_ref && !pdf_mode_ref then begin
    let geoms, _ = continuous_geometry () in
    if Array.length geoms > 0 then begin
      let viewport_h =
        match !engine_canvas with
        | Some c -> float (max 1 c.Engine.height)
        | None -> 1.0
      in
      let idx = continuous_page_at_scroll geoms !continuous_scroll_ref viewport_h in
      if idx <> !engine_cur_page then begin
        engine_cur_page := idx;
        refresh_page_highlights ();
        refresh_page_notes ();
        refresh_statusbar ();
        (try !thumbnails_page_changed_ref () with _ -> ());
        save_current_anchor ();
        (match !db_ref, !kernel_ref with
         | Some d, Some k ->
             (match (Kernel.get_ctx k).Plugin_intf.current_book with
              | Some b ->
                  (try
                     Db.save_setting d ("page_" ^ b.Plugin_intf.id)
                       (string_of_int idx)
                   with _ -> ())
              | None -> ())
         | _ -> ());
        (match !kernel_ref with
         | Some k -> (try Kernel.go_to_page k (idx + 1) with _ -> ())
         | None -> ());
        (try !refresh_notes_ref () with _ -> ())
      end
    end
  end

(* 滚轮滚动固定页；返回 true 表示页面发生滚动，false 表示已到边界/无需滚动 *)
let fixed_scroll_wheel ~(down : bool) : bool =
  if !fixed_continuous_ref && !pdf_mode_ref then begin
    let _, total_h = continuous_geometry () in
    let viewport_h =
      match !engine_canvas with
      | Some c -> float (max 1 c.Engine.height)
      | None -> 1.0
    in
    let max_scroll = max 0.0 (total_h -. viewport_h) in
    let before = !continuous_scroll_ref in
    let step = 72.0 in
    let dir = if down then 1.0 else -1.0 in
    let next = max 0.0 (min max_scroll (before +. dir *. step)) in
    if abs_float (next -. before) > 0.1 then begin
      continuous_scroll_ref := next;
      sync_continuous_current_page ();
      render_cur ();
      true
    end else
      false
  end else if !fixed_spread_ref && !pdf_mode_ref then begin
    fixed_clamp_pan ();
    match !engine_canvas with
    | None -> false
    | Some _ ->
        let before_y = !fixed_pan_y_ref in
        let step = 64.0 in
        let dir = if down then -1.0 else 1.0 in
        fixed_pan_y_ref := before_y +. dir *. step;
        fixed_clamp_pan ();
        if abs_float (!fixed_pan_y_ref -. before_y) > 0.01 then begin
          render_cur ();
          true
        end else begin
          fixed_pan_y_ref := before_y;
          false
        end
  end else begin
    fixed_clamp_pan ();
    match !engine_canvas, !fixed_view_rect_ref with
    | Some _, Some _ ->
        let before_y = !fixed_pan_y_ref in
        let step = 64.0 in
        let dir = if down then -1.0 else 1.0 in
        fixed_pan_y_ref := before_y +. dir *. step;
        fixed_clamp_pan ();
        if abs_float (!fixed_pan_y_ref -. before_y) > 0.01 then begin
          render_cur ();
          true
        end else begin
          fixed_pan_y_ref := before_y;
          false
        end
    | _ -> false
  end

let set_fixed_fit (fit : Engine.page_fit) =
  fixed_fit_ref := fit;
  (match fit with
   | Engine.Fit_page | Engine.Fit_width | Engine.Fit_actual ->
       fixed_zoom_ref := 1.0
   | Engine.Fit_zoom z -> fixed_zoom_ref := z);
  fixed_reset_pan ();
  if !fixed_continuous_ref && !pdf_mode_ref then
    continuous_scroll_pending_ref := Some !engine_cur_page;
  render_cur ();
  refresh_pdf_toolbar ()

let save_pdf_view_state () =
  if !fixed_mode_ref && !pdf_mode_ref then
    match !db_ref, !kernel_ref with
    | Some db, Some k ->
        (match (Kernel.get_ctx k).Plugin_intf.current_book with
         | Some book ->
             let fit_name =
               match !fixed_fit_ref with
               | Engine.Fit_page -> "fit_page"
               | Engine.Fit_width -> "fit_width"
               | Engine.Fit_actual -> "actual"
               | Engine.Fit_zoom _ -> "zoom"
             in
             let tool =
               match !fixed_tool_ref with
               | `Hand -> "hand"
               | `Region -> "region"
               | `Ink -> "ink"
               | `Arrow -> "arrow"
               | `Rect -> "rect"
               | `Stamp -> "stamp"
               | `Select -> "select"
             in
             let json =
               Yojson.Basic.to_string
                 (`Assoc [
                     ("fit", `String fit_name);
                     ("zoom", `Float !fixed_zoom_ref);
                     ("rotation", `Int !fixed_rotation_ref);
                     ("tool", `String tool);
                     ("continuous", `Bool !fixed_continuous_ref);
                     ("spread", `Bool !fixed_spread_ref);
                   ])
             in
             (try
                Db.save_setting db ("pdf_view_" ^ book.Plugin_intf.id) json
              with _ -> ())
         | None -> ())
    | _ -> ()

let pdf_view_action (action : string) : unit =
  if !fixed_mode_ref then begin
    let choose_tool tool =
      fixed_tool_ref := tool;
      region_draft_ref := None;
      drawing_draft_ref := None;
      drawing_drag_id_ref := None;
      selected_drawing_id_ref := None;
      reset_selection ();
      update_reader_cursor ();
      render_cur ();
      refresh_pdf_toolbar ()
    in
    (match action with
    | "select" -> choose_tool `Select
    | "hand" -> choose_tool `Hand
    | "region" -> choose_tool `Region
    | "ink" -> choose_tool `Ink
    | "arrow" -> choose_tool `Arrow
    | "rect" -> choose_tool `Rect
    | "stamp" -> choose_tool `Stamp
    | "toggle_region" ->
        choose_tool (if !fixed_tool_ref = `Region then `Select else `Region)
    | "toggle_ink" ->
        choose_tool (if !fixed_tool_ref = `Ink then `Select else `Ink)
    | "toggle_arrow" ->
        choose_tool (if !fixed_tool_ref = `Arrow then `Select else `Arrow)
    | "toggle_rect" ->
        choose_tool (if !fixed_tool_ref = `Rect then `Select else `Rect)
    | "toggle_stamp" ->
        choose_tool (if !fixed_tool_ref = `Stamp then `Select else `Stamp)
    | "zoom_in" ->
        let z = fixed_current_relative_zoom () *. 1.25 in
        set_fixed_fit (Engine.Fit_zoom (max 0.25 (min 8.0 z)))
    | "zoom_out" ->
        let z = fixed_current_relative_zoom () /. 1.25 in
        set_fixed_fit (Engine.Fit_zoom (max 0.25 (min 8.0 z)))
    | "rotate" ->
        fixed_rotation_ref := (!fixed_rotation_ref + 90) mod 360;
        fixed_reset_pan ();
        if !fixed_continuous_ref then
          continuous_scroll_pending_ref := Some !engine_cur_page;
        render_cur ();
        refresh_pdf_toolbar ()
    | "fit_page" -> set_fixed_fit Engine.Fit_page
    | "fit_width" -> set_fixed_fit Engine.Fit_width
    | "toggle_continuous" ->
        if !pdf_mode_ref then begin
        fixed_continuous_ref := not !fixed_continuous_ref;
        fixed_spread_ref := false;
        fixed_spread_geom_ref := [||];
        if !fixed_continuous_ref then begin
          (match !fixed_fit_ref with
           | Engine.Fit_page ->
               fixed_fit_ref := Engine.Fit_width;
               fixed_zoom_ref := 1.0
           | _ -> ());
          fixed_reset_pan ();
          fixed_view_rect_ref := None;
          continuous_last_canvas_ref := None;
          continuous_scroll_ref := 0.0;
          continuous_scroll_pending_ref := Some !engine_cur_page
        end else begin
          fixed_reset_pan ();
          continuous_last_canvas_ref := None;
          continuous_scroll_pending_ref := None;
          fixed_continuous_geom_ref := [||];
          fixed_view_rect_ref := None
        end;
        render_cur ();
        refresh_statusbar ();
        refresh_pdf_toolbar ()
        end
    | "toggle_spread" ->
        if !pdf_mode_ref then begin
        fixed_spread_ref := not !fixed_spread_ref;
        if !fixed_spread_ref then begin
          fixed_continuous_ref := false;
          continuous_last_canvas_ref := None;
          continuous_scroll_pending_ref := None;
          fixed_continuous_geom_ref := [||];
          fixed_view_rect_ref := None;
          fixed_spread_geom_ref := [||];
          fixed_reset_pan ()
        end else begin
          fixed_spread_geom_ref := [||];
          fixed_view_rect_ref := None;
          fixed_reset_pan ()
        end;
        render_cur ();
        refresh_statusbar ();
        refresh_pdf_toolbar ()
        end
    | _ -> ());
    save_pdf_view_state ()
  end

let () =
  Menubar.pdf_mode_get := (fun () -> !fixed_mode_ref);
  Menubar.pdf_page_modes_get := (fun () -> !pdf_mode_ref);
  Menubar.pdf_tool_get := (fun () ->
    match !fixed_tool_ref with
    | `Hand -> "hand"
    | `Region -> "region"
    | `Ink -> "ink"
    | `Arrow -> "arrow"
    | `Rect -> "rect"
    | `Stamp -> "stamp"
    | `Select -> "select");
  Menubar.pdf_fit_get := (fun () ->
    match !fixed_fit_ref with
    | Engine.Fit_page -> "fit_page"
    | Engine.Fit_width -> "fit_width"
    | Engine.Fit_zoom _ -> "zoom"
    | Engine.Fit_actual -> "actual");
  Menubar.pdf_continuous_get := (fun () -> !fixed_continuous_ref);
  Menubar.pdf_spread_get := (fun () -> !fixed_spread_ref);
  Menubar.pdf_action_cb := pdf_view_action

(** TOC 布局引用 *)
let toc_layout_ref : Bogue.Layout.t option ref = ref None
(* 目录栏隐藏时刷新只记脏标记，展开时再重建，避免切换标签时构建不可见控件 *)
let toc_dirty_ref : bool ref = ref false
let toc_clip_height : int ref = ref 530
let menubar_ref : Bogue.Layout.t option ref = ref None
let toolbar_room_ref : Bogue.Layout.t option ref = ref None
let toolbar_refresh_for_width_ref : (int -> unit) ref = ref (fun _ -> ())
let toolbar_width_ref : int ref = ref 572
let topbar_ref : Bogue.Layout.t option ref = ref None

(** 解析 TOC JSON 并构建带层级和折叠的目录内容 *)
let build_toc_content ~(width : int) ~(height : int) () : Bogue.Layout.t =
  let open Bogue in
  let theme_mode = current_theme_mode () in
  let theme = Styles.get_theme theme_mode in
  let toc_bg =
    if theme_mode = `Light then (240, 240, 240)
    else theme.Styles.sidebar_bg
  in
  let toc_fg =
    match theme_mode with
    | `Light -> (91, 155, 213)
    | `Dark -> (138, 190, 240)
    | `Paper | `Ocean | `Forest | `Custom -> theme.Styles.accent_color
  in
  let toc_placeholder_fg = theme.Styles.text_color in
  let items = match !kernel_ref with
    | Some kernel ->
        (match Kernel.request kernel "Reader" "get_toc" with
         | Some json ->
             (try
                let toc = Yojson.Basic.from_string json in
                match toc with
                | `List chapters ->
                    let idx = ref (-1) in
                    let entries = List.filter_map (fun ch ->
                      incr idx;
                      let i = !idx in
                      match ch with
                      | `Assoc fields ->
                          let title = ref "?" in
                          let page = ref 1 in
                          let depth = ref 0 in
                          List.iter (fun (k, v) ->
                            match k, v with
                            | "title", `String s -> title := s
                            | "page", `Int n -> page := n
                            | "depth", `Int d -> depth := d
                            | _ -> ()
                          ) fields;
                          let real_page =
                            if i < Array.length !corrected_pages then !corrected_pages.(i)
                            else !page in
                          Some { toc_index = i; toc_title = !title; toc_page = real_page;
                                 toc_depth = !depth; toc_has_children = false }
                      | _ -> None
                    ) chapters in
                    (* 计算哪些条目有子节点：紧邻的下一条深度更大即表示有子节点 *)
                    let entries_arr = Array.of_list entries in
                    let n = Array.length entries_arr in
                    let entries_arr =
                      Array.mapi (fun i e ->
                        let has_children =
                          i + 1 < n
                          && entries_arr.(i + 1).toc_depth > e.toc_depth
                        in
                        { e with toc_has_children = has_children }
                      ) entries_arr
                    in
                    (* 构建可见条目列表（跳过被折叠隐藏的条目） *)
                    let visible_acc = ref [] in
                    let vi = ref 0 in
                    while !vi < n do
                      let e = entries_arr.(!vi) in
                      visible_acc := e :: !visible_acc;
                      let is_collapsed =
                        match Hashtbl.find_opt toc_collapsed e.toc_index with
                        | Some true -> true
                        | _ -> false
                      in
                      if is_collapsed then begin
                        (* 跳过所有更深层的子条目 *)
                        let j = ref (!vi + 1) in
                        while !j < n
                              && entries_arr.(!j).toc_depth > e.toc_depth do
                          incr j
                        done;
                        vi := !j
                      end else incr vi
                    done;
                    let visible_entries = List.rev !visible_acc in
                    (* 构建控件 *)
                    List.map (fun e ->
                      let indent_str = String.make (e.toc_depth * 2) ' ' in
                      let collapsed =
                        Hashtbl.find_opt toc_collapsed e.toc_index
                        |> Option.value ~default:false
                      in
                      let prefix = if e.toc_has_children then
                        (if collapsed then "+ " else "- ")
                      else indent_str in
                      let label = prefix ^ e.toc_title in
                      let btn = Widget.button ~kind:Button.Trigger label
                        (* 目录条目：去掉按钮底色，文字用淡蓝色 *)
                        ~fg:(Draw.opaque toc_fg)
                        ~bg_on:(Style.color_bg Draw.none)
                        ~bg_off:(Style.color_bg Draw.none)
                        ~bg_over:None
                        ~action:(fun _ ->
                          if e.toc_has_children then begin
                            Hashtbl.replace toc_collapsed e.toc_index (not collapsed);
                            !do_refresh_toc ()
                          end else
                            go_page_abs e.toc_page
                        ) in
                      Layout.resident ~name:("toc_item_" ^ string_of_int e.toc_index) btn
                    ) visible_entries
                | _ -> []
              with _ -> [])
         | None -> [])
    | None -> []
  in
  if items = [] then
    Layout.resident ~name:"toc_placeholder"
      (Widget.label ~fg:(Draw.opaque toc_placeholder_fg) (Locale.tr "sidebar.toc"))
  else
    let toc_list = Layout.tower ~name:"toc_list" ~sep:1 ~background:(Layout.opaque_bg toc_bg) items in
    let clip = Layout.make_clip ~w:width ~h:height ~scrollbar:true toc_list in
    Layout.set_background clip (Some (Layout.opaque_bg toc_bg));
    clip

(* ── 左栏页签与固定页缩略图（Thumbnails 静态功能插件的前端） ── *)

type left_panel_tab = Left_tab_toc | Left_tab_thumbnails | Left_tab_bookmarks
let left_tab_ref : left_panel_tab ref = ref Left_tab_toc

type thumbnail_list_metrics = {
  tlm_item_w : int;
  tlm_item_h : int array;
  tlm_prefix : int array;     (* 长度 n+1 的前缀和，prefix.(i) 为第 i 项顶部偏移 *)
  tlm_tw : int array;
  tlm_th : int array;
  tlm_top_pad : int;
  tlm_gap : int;
  tlm_label_h : int;
  tlm_view_h : int;
  tlm_total_h : int;
}

let thumb_long_list_ref : Bogue.Long_list.t option ref = ref None
let thumb_metrics_ref : thumbnail_list_metrics option ref = ref None
let thumb_entries_ref : (int * Bogue.Widget.t * Bogue.Sdl_area.t) list ref = ref []
(* 记录上次高亮的缩略图页，用于页变化时只重绘新旧两项 *)
let thumb_highlighted_page_ref : int ref = ref (-1)

let thumb_label_font : Engine.font option Lazy.t = lazy (
  try Some (Engine.open_font ~size:11 Engine.default_font_path)
  with _ -> None)

let clear_thumbnail_state () =
  thumb_long_list_ref := None;
  thumb_metrics_ref := None;
  thumb_entries_ref := [];
  thumb_highlighted_page_ref := -1

(** 向 Thumbnails 插件请求缩略图路径；主题化仅用于 PDF（与主视图一致） *)
let thumbnail_render_request (theme_mode : [ `Light | `Dark | `Paper | `Ocean | `Forest | `Custom ])
    (theme : Styles.theme) (page : int) (max_w : int) (max_h : int) : string =
  let req =
    if theme_mode = `Light || not !pdf_mode_ref then
      Printf.sprintf "get:%d:%d:%d" page max_w max_h
    else begin
      let (br, bg, bb) = theme.Styles.bg_color in
      let (fr, fg, fb) = theme.Styles.text_color in
      Printf.sprintf "get_theme:%d:%d:%d:%d:%d:%d:%d:%d:%d"
        page max_w max_h br bg bb fr fg fb
    end
  in
  match !kernel_ref with
  | Some kernel ->
      (match Kernel.request kernel "Thumbnails" req with
       | Some p -> p
       | None -> "")
  | None -> ""

(** 构建固定页缩略图列表度量：每页按宽高比缩放到统一最大尺寸，项高固定由页高决定 *)
let build_thumbnail_metrics ~(width : int) (n : int)
    (sizes : (float * float) array) : thumbnail_list_metrics =
  let row_w = max 60 (width - 12) in
  let max_tw = max 48 (min 140 (row_w - 24)) in
  let max_th = 180 in
  let top_pad = 8 and gap = 4 and label_h = 18 and bottom_pad = 4 in
  let item_h = Array.make n 0 in
  let tw = Array.make n 0 in
  let th = Array.make n 0 in
  let prefix = Array.make (n + 1) 0 in
  for i = 0 to n - 1 do
    let (pw, ph) =
      if i < Array.length sizes then sizes.(i) else (595.0, 842.0)
    in
    let pw = max 1.0 pw and ph = max 1.0 ph in
    let sc = min (float max_tw /. pw) (float max_th /. ph) in
    let w = max 24 (int_of_float (pw *. sc +. 0.5)) in
    let h = max 24 (int_of_float (ph *. sc +. 0.5)) in
    let ih = top_pad + h + gap + label_h + bottom_pad in
    tw.(i) <- w;
    th.(i) <- h;
    item_h.(i) <- ih;
    prefix.(i + 1) <- prefix.(i) + ih
  done;
  {
    tlm_item_w = row_w;
    tlm_item_h = item_h;
    tlm_prefix = prefix;
    tlm_tw = tw;
    tlm_th = th;
    tlm_top_pad = top_pad;
    tlm_gap = gap;
    tlm_label_h = label_h;
    tlm_view_h = 1;
    tlm_total_h = prefix.(n);
  }

(** 在 SdlArea 内居中绘制页面编号文字（使用阅读区同一套 TTF 字体接口） *)
let draw_thumb_text (renderer : Tsdl.Sdl.renderer) (font : Engine.font)
    ~(color : Tsdl.Sdl.color) ~(cx : int) ~(y : int) (text : string) : unit =
  try
    match Tsdl_ttf.Ttf.render_utf8_blended font.ttf text color with
    | Ok surface ->
        let sw, sh = Tsdl.Sdl.get_surface_size surface in
        (match Tsdl.Sdl.create_texture_from_surface renderer surface with
         | Ok tex ->
             let dst = Tsdl.Sdl.Rect.create ~x:(cx - sw / 2) ~y ~w:sw ~h:sh in
             ignore (Tsdl.Sdl.render_copy renderer tex ~dst);
             Tsdl.Sdl.destroy_texture tex
         | Error _ -> ());
        Tsdl.Sdl.free_surface surface
    | Error (`Msg _) -> ()
  with _ -> ()

(** 构建缩略图列表内容区（Bogue Long_list 只生成可见区域附近的项，
    每项的图片在首次真正显示时才向 Thumbnails 插件请求渲染） *)
let build_thumbnail_content ~(width : int) ~(height : int) () : Bogue.Layout.t =
  let open Bogue in
  let theme_mode = current_theme_mode () in
  let theme = Styles.get_theme theme_mode in
  let panel_bg =
    if theme_mode = `Light then (240, 240, 240)
    else theme.Styles.sidebar_bg
  in
  let text_rgb = theme.Styles.text_color in
  let accent_rgb = theme.Styles.accent_color in
  let muted_rgb =
    if theme_mode = `Dark then (160, 160, 160)
    else if theme_mode = `Paper then (120, 105, 85)
    else if theme_mode = `Ocean || theme_mode = `Forest || theme_mode = `Custom
    then rgb_mix text_rgb theme.Styles.sidebar_bg 0.45
    else (120, 120, 120)
  in
  let sep_rgb =
    if theme_mode = `Light then (215, 215, 215)
    else if theme_mode = `Dark then (54, 54, 54)
    else if theme_mode = `Paper then (205, 192, 168)
    else rgb_mix text_rgb theme.Styles.sidebar_bg 0.2
  in
  let active_bg = rgb_mix accent_rgb panel_bg 0.22 in
  let placeholder_bg = rgb_mix panel_bg text_rgb 0.10 in
  let n = if !fixed_mode_ref then max 0 !fixed_page_count_ref else 0 in
  if n <= 0 then begin
    clear_thumbnail_state ();
    Layout.resident ~name:"thumbnail_placeholder"
      (Widget.label ~fg:(Draw.opaque muted_rgb) (Locale.tr "sidebar.thumbnails"))
  end else begin
    let view_h = max 40 height in
    let sizes = ensure_fixed_page_sizes () in
    let metrics = build_thumbnail_metrics ~width n sizes in
    let metrics = { metrics with tlm_view_h = view_h } in
    clear_thumbnail_state ();
    let row_w = metrics.tlm_item_w in
    let generate idx =
      let page1 = idx + 1 in
      let tw = metrics.tlm_tw.(idx) in
      let th = metrics.tlm_th.(idx) in
      let item_h = metrics.tlm_item_h.(idx) in
      let style = Style.of_bg (Style.opaque_bg panel_bg) in
      let widget = Widget.sdl_area ~w:row_w ~h:item_h ~style () in
      let area = Widget.get_sdl_area widget in
      let cached_path = ref "" in
      let ensure_path () =
        if !cached_path <> "" && Sys.file_exists !cached_path then !cached_path
        else begin
          let req_w = min 480 (max 64 (tw * 2)) in
          let req_h = min 640 (max 64 (th * 2)) in
          let p = thumbnail_render_request theme_mode theme page1 req_w req_h in
          cached_path := p;
          p
        end
      in
      let draw renderer =
        let is_current = !engine_cur_page = idx in
        let (bg_r, bg_g, bg_b) = if is_current then active_bg else panel_bg in
        ignore (Tsdl.Sdl.set_render_draw_blend_mode renderer
                  Tsdl.Sdl.Blend.mode_none);
        ignore (Tsdl.Sdl.set_render_draw_color renderer bg_r bg_g bg_b 255);
        ignore (Tsdl.Sdl.render_clear renderer);
        let dx = (row_w - tw) / 2 in
        let dy = metrics.tlm_top_pad in
        let fill_rect r g b x y w h =
          if w > 0 && h > 0 then begin
            ignore (Tsdl.Sdl.set_render_draw_color renderer r g b 255);
            let rect = Tsdl.Sdl.Rect.create ~x ~y ~w ~h in
            ignore (Tsdl.Sdl.render_fill_rect renderer (Some rect))
          end
        in
        if is_current then begin
          let (ar, ag, ab) = accent_rgb in
          let bx = dx - 3 and by = dy - 3 in
          let bw = tw + 6 and bh = th + 6 in
          fill_rect ar ag ab bx by bw 2;
          fill_rect ar ag ab bx (by + bh - 2) bw 2;
          fill_rect ar ag ab bx by 2 bh;
          fill_rect ar ag ab (bx + bw - 2) by 2 bh
        end;
        let path = ensure_path () in
        let drawn = ref false in
        if path <> "" then begin
          match Engine.get_thumb_texture renderer path with
          | Some (tex, sw, sh) ->
              let sw = max 1 sw and sh = max 1 sh in
              let sc = min (float tw /. float sw) (float th /. float sh) in
              let dw = max 1 (int_of_float (float sw *. sc +. 0.5)) in
              let dh = max 1 (int_of_float (float sh *. sc +. 0.5)) in
              let ix = dx + (tw - dw) / 2 in
              let iy = dy + (th - dh) / 2 in
              ignore (Tsdl.Sdl.set_render_draw_blend_mode renderer
                        Tsdl.Sdl.Blend.mode_blend);
              let dst = Tsdl.Sdl.Rect.create ~x:ix ~y:iy ~w:dw ~h:dh in
              ignore (Tsdl.Sdl.render_copy renderer tex ~dst);
              drawn := true
          | None -> ()
        end;
        if not !drawn then begin
          let (pr, pg, pb) = placeholder_bg in
          fill_rect pr pg pb dx dy tw th;
          let (sr, sg, sb) = sep_rgb in
          fill_rect sr sg sb dx dy tw 1;
          fill_rect sr sg sb dx (dy + th - 1) tw 1;
          fill_rect sr sg sb dx dy 1 th;
          fill_rect sr sg sb (dx + tw - 1) dy 1 th
        end;
        (match Lazy.force thumb_label_font with
         | Some f ->
             let (lr, lg, lb) = if is_current then accent_rgb else muted_rgb in
             let color = Tsdl.Sdl.Color.create ~r:lr ~g:lg ~b:lb ~a:255 in
             let ly =
               dy + th + metrics.tlm_gap
               + max 0 ((metrics.tlm_label_h - f.Engine.height) / 2)
             in
             draw_thumb_text renderer f ~color ~cx:(row_w / 2) ~y:ly
               (string_of_int page1)
         | None -> ());
        ignore (Tsdl.Sdl.set_render_draw_blend_mode renderer
                  Tsdl.Sdl.Blend.mode_blend)
      in
      Sdl_area.add area ~name:("thumb_" ^ string_of_int idx) draw;
      Sdl_area.update area;
      Widget.on_click
        ~click:(fun _ ->
          if !fixed_mode_ref && page1 >= 1 && page1 <= !fixed_page_count_ref then
            go_page_abs page1)
        widget;
      thumb_entries_ref := (idx, widget, area) :: !thumb_entries_ref;
      Layout.resident ~name:("thumb_item_" ^ string_of_int idx)
        ~w:row_w ~h:item_h widget
    in
    let cleanup layout =
      (try
         let w = Layout.widget layout in
         thumb_entries_ref :=
           List.filter (fun (_, w', _) -> w' != w) !thumb_entries_ref
       with _ -> ());
      (try Layout.iter_unload_textures layout with _ -> ())
    in
    let height_fn i =
      if i >= 0 && i < n then Some metrics.tlm_item_h.(i) else None
    in
    let ll =
      Long_list.create ~name:"thumbnails" ~w:width ~h:view_h ~length:n
        ~generate ~height_fn ~cleanup ()
    in
    thumb_long_list_ref := Some ll;
    thumb_metrics_ref := Some metrics;
    thumb_highlighted_page_ref := !engine_cur_page;
    let layout = Long_list.get_layout ll in
    Layout.set_background layout (Some (Layout.opaque_bg panel_bg));
    Layout.disable_resize layout;
    (* 打开页签或重建时把当前页滚动到可见区域中部 *)
    (try
       let total = metrics.tlm_total_h in
       let max_off = max 0 (total - view_h) in
       if max_off > 0 then begin
         let idx = max 0 (min (n - 1) !engine_cur_page) in
         let top = metrics.tlm_prefix.(idx) in
         let item_h = metrics.tlm_item_h.(idx) in
         let target_top = top - (view_h - item_h) / 2 in
         let off = max 0 (min max_off target_top) in
         Long_list.set_scroll ll (float off /. float max_off)
       end
     with _ -> ());
    layout
  end

(** 把缩略图列表滚动到当前页：仅当当前页不完全可见时才滚动，避免点击可见缩略图时跳动 *)
let scroll_thumbnails_to_current ?(force = false) () =
  match !thumb_long_list_ref, !thumb_metrics_ref with
  | Some ll, Some m ->
      let n = Array.length m.tlm_item_h in
      if n > 0 then begin
        let total = m.tlm_total_h in
        let view_h = m.tlm_view_h in
        let max_off = max 0 (total - view_h) in
        if max_off > 0 then begin
          let idx = max 0 (min (n - 1) !engine_cur_page) in
          let pct = try Bogue.Long_list.get_scroll ll with _ -> 0.0 in
          let cur_off = int_of_float (pct *. float max_off +. 0.5) in
          let top = m.tlm_prefix.(idx) in
          let bottom = m.tlm_prefix.(idx + 1) in
          let visible =
            top >= cur_off - 2 && bottom <= cur_off + view_h + 2
          in
          if force || not visible then begin
            let item_h = m.tlm_item_h.(idx) in
            let target_top =
              if force then top - (view_h - item_h) / 2
              else if top < cur_off then top - 4
              else bottom - view_h + 4
            in
            let off = max 0 (min max_off target_top) in
            (try
               Bogue.Long_list.set_scroll ll
                 (float off /. float max_off)
             with _ -> ())
          end
        end
      end
  | _ -> ()

let refresh_thumbnail_highlights () =
  if !fixed_mode_ref && !left_tab_ref = Left_tab_thumbnails then begin
    let cur = !engine_cur_page in
    let prev = !thumb_highlighted_page_ref in
    if cur <> prev then begin
      List.iter (fun (idx, widget, area) ->
        if idx = cur || idx = prev then begin
          (try Bogue.Sdl_area.update area with _ -> ());
          (try Bogue.Widget.update widget with _ -> ())
        end
      ) !thumb_entries_ref;
      thumb_highlighted_page_ref := cur
    end;
    if (not !fixed_continuous_ref) && !is_left_sidebar_visible_ref () then
      scroll_thumbnails_to_current ()
  end;
  if !left_tab_ref = Left_tab_bookmarks then
    (try !bookmarks_page_changed_ref () with _ -> ())

let () =
  thumbnails_page_changed_ref := refresh_thumbnail_highlights

(** 左栏顶部页签（目录 / 缩略图 / 书签；缩略图仅固定版式文档提供） *)
let build_left_tabs ~(width : int) ~(tabs : (left_panel_tab * string) list) () : Bogue.Layout.t =
  let open Bogue in
  let theme_mode = current_theme_mode () in
  let theme = Styles.get_theme theme_mode in
  let panel_bg =
    if theme_mode = `Light then (240, 240, 240)
    else theme.Styles.sidebar_bg
  in
  let text_rgb = theme.Styles.text_color in
  let accent_rgb = theme.Styles.accent_color in
  let muted_rgb =
    if theme_mode = `Dark then (160, 160, 160)
    else if theme_mode = `Paper then (120, 105, 85)
    else if theme_mode = `Ocean || theme_mode = `Forest || theme_mode = `Custom
    then rgb_mix text_rgb theme.Styles.sidebar_bg 0.45
    else (120, 120, 120)
  in
  let sep_rgb =
    if theme_mode = `Light then (215, 215, 215)
    else if theme_mode = `Dark then (54, 54, 54)
    else if theme_mode = `Paper then (205, 192, 168)
    else rgb_mix text_rgb theme.Styles.sidebar_bg 0.2
  in
  let active_bg = rgb_mix accent_rgb panel_bg 0.22 in
  let hover_bg = rgb_mix accent_rgb panel_bg 0.10 in
  let press_bg = rgb_mix accent_rgb panel_bg 0.30 in
  let n = max 1 (List.length tabs) in
  let tab_w = max 36 ((width - 8 - 4 * (n - 1)) / n) in
  let make_tab tab key =
    let active = !left_tab_ref = tab in
    let fg = if active then accent_rgb else muted_rgb in
    let bg = if active then active_bg else panel_bg in
    let lbl = Widget.label ~size:12 ~fg:(Draw.opaque fg) (Locale.tr key) in
    let btn =
      Widget.button ~kind:Button.Trigger
        ~label:(Widget.get_label lbl)
        ~bg_on:(Style.opaque_bg press_bg)
        ~bg_off:(Style.opaque_bg bg)
        ~bg_over:(Some (Style.opaque_bg hover_bg))
        ~border_color:(Draw.opaque sep_rgb)
        ~action:(fun _ ->
          if !left_tab_ref <> tab then begin
            left_tab_ref := tab;
            thumb_highlighted_page_ref := -1;
            !do_refresh_toc ();
            (try !do_refresh_menubar () with _ -> ())
          end)
        ""
    in
    Layout.resident ~name:("left_tab_" ^ key) ~w:tab_w ~h:26 btn
  in
  let row =
    Layout.flat ~name:"left_tabs" ~sep:4 ~hmargin:4 ~vmargin:3
      ~background:(Layout.opaque_bg panel_bg)
      (List.map (fun (tab, key) -> make_tab tab key) tabs)
  in
  Layout.disable_resize row;
  row

(* ── 左栏全文搜索（Search 静态功能插件的前端） ── *)

type search_result = {
  sres_chapter : int;
  sres_start : int;
  sres_end : int;
  sres_snippet : string;
}

let left_panel_width_ref : int ref = ref 200
let search_active_ref : bool ref = ref false
let search_sidebar_was_visible_ref : bool ref = ref true
let close_search_ref : (unit -> unit) ref = ref (fun () -> ())
let search_query_ref : string ref = ref ""
let search_results_ref : search_result array ref = ref [||]
let search_total_ref : int ref = ref 0
let search_current_ref : int ref = ref (-1)
let search_last_executed_ref : string ref = ref ""
let search_timeout_ref : Bogue.Timeout.t option ref = ref None
let search_generation_ref : int ref = ref 0
let search_input_ref : Input_field.t option ref = ref None
let search_count_label_ref : Bogue.Widget.t option ref = ref None
let search_content_ref : Bogue.Layout.t option ref = ref None
let search_content_y_ref : int ref = ref 0
let search_content_w_ref : int ref = ref 200
let search_content_h_ref : int ref = ref 400
let jump_search_result_ref : (int -> unit) ref = ref (fun _ -> ())

let cancel_search_timeout () =
  (match !search_timeout_ref with
   | Some t -> Bogue.Timeout.cancel t; search_timeout_ref := None
   | None -> ())

let hex_encode_string (s : string) : string =
  let hex = "0123456789abcdef" in
  let b = Buffer.create (String.length s * 2) in
  String.iter (fun c ->
    let code = Char.code c in
    Buffer.add_char b hex.[code lsr 4];
    Buffer.add_char b hex.[code land 0xF]
  ) s;
  Buffer.contents b

let search_fmt1 (key : string) (n : int) : string =
  try
    Printf.sprintf (Scanf.format_from_string (Locale.tr key) "%d") n
  with _ -> string_of_int n

let search_fmt2 (key : string) (a : int) (b : int) : string =
  try
    Printf.sprintf (Scanf.format_from_string (Locale.tr key) "%d %d") a b
  with _ -> Printf.sprintf "%d / %d" a b

let search_page_label (page : int) : string =
  search_fmt1 "search.page_fmt" page

let search_result_page (r : search_result) : int =
  if !fixed_mode_ref then r.sres_chapter + 1
  else begin
    let ch = r.sres_chapter in
    if ch >= 0 && ch < Array.length !ch_pages_cache
       && !ch_pages_cache.(ch) = None then
      (try layout_chapter ch with _ -> ());
    match page_of_anchor ch r.sres_start with
    | Some p -> p + 1
    | None -> 1
  end

let parse_search_response (json : string) : int * search_result array =
  try
    match Yojson.Basic.from_string json with
    | `Assoc fields ->
        let total =
          match List.assoc_opt "total" fields with
          | Some (`Int n) -> n
          | _ -> 0
        in
        let results =
          match List.assoc_opt "results" fields with
          | Some (`List items) ->
              items
              |> List.filter_map (function
                   | `Assoc f ->
                       let int_field k =
                         match List.assoc_opt k f with
                         | Some (`Int n) -> Some n
                         | _ -> None
                       in
                       let snippet =
                         match List.assoc_opt "snippet" f with
                         | Some (`String s) -> s
                         | _ -> ""
                       in
                       (match int_field "chapter", int_field "start",
                              int_field "end" with
                        | Some ch, Some s, Some e ->
                            Some { sres_chapter = ch; sres_start = s;
                                   sres_end = e; sres_snippet = snippet }
                        | _ -> None)
                   | _ -> None)
              |> Array.of_list
          | _ -> [||]
        in
        (total, results)
    | _ -> (0, [||])
  with _ -> (0, [||])

let search_result_font = lazy (
  try Engine.open_font ~size:12 Engine.default_font_path
  with _ -> Engine.open_font ~size:14 Engine.default_font_path)

let truncate_single_line (font : Engine.font) ~(max_w : int) (s : string) : string =
  if max_w <= 0 then ""
  else
    let ell = "…" in
    let ell_w = Engine.display_width font ~char_spacing:0 ell in
    let full_w = Engine.display_width font ~char_spacing:0 s in
    if full_w <= max_w then s
    else if max_w <= ell_w then ell
    else
      let rec loop end_pos =
        let sub = String.sub s 0 end_pos in
        if Engine.display_width font ~char_spacing:0 sub + ell_w <= max_w
        then sub ^ ell
        else if end_pos = 0 then ell
        else loop (prev_utf8_boundary s end_pos)
      in
      loop (String.length s)

(** ── 左栏「书签」页签内容 ── *)

let bookmark_fmt1 (key : string) (n : int) : string =
  try Printf.sprintf (Scanf.format_from_string (Locale.tr key) "%d") n
  with _ -> Printf.sprintf "Page %d" n

let bookmark_page_label (page : int) : string =
  bookmark_fmt1 "bookmarks.page" page

(** 书签锚点后的正文摘要（折叠空白，截取前一小段供列表单行显示）；
    旧版仅记录页码的书签按当前排版映射到页首再取摘要 *)
let bookmark_source_snippet (bm : Db.bookmark) : string =
  let ch_idx, off =
    if bm.Db.bm_chapter_index >= 0 then (bm.Db.bm_chapter_index, bm.Db.bm_char_offset)
    else if !fixed_mode_ref then (bm.Db.bm_page - 1, 0)
    else
      match anchor_of_page (max 0 (bm.Db.bm_page - 1)) with
      | Some (ch, o) -> (ch, o)
      | None -> (-1, -1)
  in
  if !fixed_mode_ref && ch_idx >= 0 then ignore (fixed_lazy_page_text ch_idx);
  if ch_idx >= 0 && ch_idx < Array.length !ch_texts_cache then begin
    let text = !ch_texts_cache.(ch_idx) in
    let n = String.length text in
    let start = max 0 (min n off) in
    let max_bytes = 240 in
    let end_pos =
      if start + max_bytes >= n then n
      else prev_utf8_boundary text (start + max_bytes)
    in
    let raw =
      if end_pos > start then String.sub text start (end_pos - start) else ""
    in
    let buf = Buffer.create (String.length raw) in
    let last_ws = ref true in
    String.iter (fun c ->
      match c with
      | ' ' | '\n' | '\r' | '\t' ->
          if not !last_ws then begin
            Buffer.add_char buf ' ';
            last_ws := true
          end
      | _ ->
          Buffer.add_char buf c;
          last_ws := false
    ) raw;
    String.trim (Buffer.contents buf)
  end else ""

let build_bookmark_content ~(width : int) ~(height : int) () : Bogue.Layout.t =
  let open Bogue in
  let theme_mode = current_theme_mode () in
  let theme = Styles.get_theme theme_mode in
  let panel_bg =
    if theme_mode = `Light then (240, 240, 240)
    else theme.Styles.sidebar_bg
  in
  let text_rgb = theme.Styles.text_color in
  let accent_rgb = theme.Styles.accent_color in
  let muted_rgb =
    if theme_mode = `Dark then (160, 160, 160)
    else if theme_mode = `Paper then (120, 105, 85)
    else if theme_mode = `Ocean || theme_mode = `Forest || theme_mode = `Custom
    then rgb_mix text_rgb theme.Styles.sidebar_bg 0.45
    else (120, 120, 120)
  in
  let active_bg = rgb_mix accent_rgb panel_bg 0.22 in
  let press_bg = rgb_mix accent_rgb panel_bg 0.30 in
  let hover_bg = rgb_mix accent_rgb panel_bg 0.10 in
  let book_id = current_book_id () in
  let bookmarks =
    match !db_ref with
    | Some db when book_id <> "" ->
        (try load_book_bookmarks db book_id with _ -> [])
    | _ -> []
  in
  if bookmarks = [] then
    Layout.resident ~name:"bookmark_placeholder"
      (Widget.label ~size:12 ~fg:(Draw.opaque muted_rgb) (Locale.tr "bookmarks.empty"))
  else begin
    let font = Lazy.force search_result_font in
    let row_w = max 60 (width - 16) in
    let delete_w = 24 in
    let main_w = max 40 (row_w - delete_w) in
    let cur_page = current_page_1 () in
    let rows =
      List.map (fun (bm : Db.bookmark) ->
        let page = bookmark_display_page bm in
        let snippet = bookmark_source_snippet bm in
        let page_label = bookmark_page_label page in
        let raw = if snippet = "" then page_label else page_label ^ "  " ^ snippet in
        let line = truncate_single_line font ~max_w:(max 20 (main_w - 10)) raw in
        let active = page = cur_page in
        let fg = if active then accent_rgb else text_rgb in
        let bg = if active then active_bg else panel_bg in
        let lbl =
          Widget.label ~size:12 ~align:Draw.Min ~fg:(Draw.opaque fg) line
        in
        let main_btn =
          Widget.button ~kind:Button.Trigger
            ~label:(Widget.get_label lbl)
            ~bg_on:(Style.opaque_bg press_bg)
            ~bg_off:(Style.opaque_bg bg)
            ~bg_over:(Some (Style.opaque_bg hover_bg))
            ~border_color:(Draw.opaque panel_bg)
            ~action:(fun _ -> !go_page_abs_ref page) ""
        in
        let main_room =
          Layout.resident ~name:("bookmark_item_" ^ string_of_int bm.Db.bm_id)
            ~w:main_w ~h:24 main_btn
        in
        let del_lbl =
          Widget.label ~size:12 ~fg:(Draw.opaque (190, 90, 90)) "×"
        in
        let del_btn =
          Widget.button ~kind:Button.Trigger
            ~label:(Widget.get_label del_lbl)
            ~bg_on:(Style.opaque_bg press_bg)
            ~bg_off:(Style.opaque_bg bg)
            ~bg_over:(Some (Style.opaque_bg hover_bg))
            ~border_color:(Draw.opaque panel_bg)
            ~action:(fun _ ->
              (match !db_ref with
               | Some db -> (try Db.delete_bookmark db bm.Db.bm_id with _ -> ())
               | None -> ());
              !do_refresh_toc ();
              (try !do_refresh_menubar () with _ -> ()))
            ""
        in
        let del_room =
          Layout.resident ~name:("bookmark_del_" ^ string_of_int bm.Db.bm_id)
            ~w:delete_w ~h:24 del_btn
        in
        Layout.flat ~name:("bookmark_row_" ^ string_of_int bm.Db.bm_id)
          ~sep:0 ~hmargin:0 ~vmargin:0 ~align:Draw.Center
          [ main_room; del_room ]
      ) bookmarks
    in
    let list = Layout.tower ~name:"bookmark_list" ~sep:2 ~margins:4
        ~background:(Layout.opaque_bg panel_bg) rows in
    let clip =
      Layout.make_clip ~w:width ~h:(max 40 height) ~scrollbar:true list
    in
    Layout.set_background clip (Some (Layout.opaque_bg panel_bg));
    clip
  end

let search_count_text () : string =
  let q = String.trim !search_query_ref in
  if q = "" then ""
  else if !search_total_ref <= 0 || Array.length !search_results_ref = 0 then
    Locale.tr "search.no_match"
  else if !search_current_ref >= 0 then
    search_fmt2 "search.position" (!search_current_ref + 1) !search_total_ref
  else
    search_fmt1 "search.count" !search_total_ref

let search_update_count_label () =
  match !search_count_label_ref with
  | None -> ()
  | Some w ->
      (try
         Bogue.Widget.set_text w (search_count_text ());
         Bogue.Widget.update w
       with _ -> ())

(** 搜索结果列表（左栏内容区）：页码 + 摘要，单行截断；当前项高亮 *)
let build_search_results ~(width : int) ~(height : int) () : Bogue.Layout.t =
  let open Bogue in
  let theme_mode = current_theme_mode () in
  let theme = Styles.get_theme theme_mode in
  let panel_bg =
    if theme_mode = `Light then (240, 240, 240)
    else theme.Styles.sidebar_bg
  in
  let text_rgb = theme.Styles.text_color in
  let accent_rgb = theme.Styles.accent_color in
  let muted_rgb =
    if theme_mode = `Dark then (160, 160, 160)
    else if theme_mode = `Paper then (120, 105, 85)
    else if theme_mode = `Ocean || theme_mode = `Forest || theme_mode = `Custom
    then rgb_mix text_rgb theme.Styles.sidebar_bg 0.45
    else (120, 120, 120)
  in
  let active_bg = rgb_mix accent_rgb panel_bg 0.22 in
  let press_bg = rgb_mix accent_rgb panel_bg 0.30 in
  let hover_bg = rgb_mix accent_rgb panel_bg 0.10 in
  let results = !search_results_ref in
  if Array.length results = 0 then
    Layout.resident ~name:"search_placeholder"
      (Widget.label ~size:12 ~fg:(Draw.opaque muted_rgb)
         (Locale.tr "search.no_match"))
  else begin
    let font = Lazy.force search_result_font in
    let max_w = max 30 (width - 30) in
    let row_w = max 40 (width - 16) in
    let rows =
      Array.to_list (Array.mapi (fun i (r : search_result) ->
        let page = search_result_page r in
        let text = search_page_label page ^ "  " ^ r.sres_snippet in
        let line = truncate_single_line font ~max_w text in
        let active = i = !search_current_ref in
        let fg = if active then accent_rgb else text_rgb in
        let bg = if active then active_bg else panel_bg in
        let lbl =
          Widget.label ~size:12 ~align:Draw.Min ~fg:(Draw.opaque fg) line
        in
        let btn =
          Widget.button ~kind:Button.Trigger
            ~label:(Widget.get_label lbl)
            ~bg_on:(Style.opaque_bg press_bg)
            ~bg_off:(Style.opaque_bg bg)
            ~bg_over:(Some (Style.opaque_bg hover_bg))
            ~border_color:(Draw.opaque panel_bg)
            ~action:(fun _ -> !jump_search_result_ref i) ""
        in
        Layout.resident ~name:("search_result_" ^ string_of_int i)
          ~w:row_w ~h:24 btn
      ) results)
    in
    let list = Layout.tower ~name:"search_results" ~sep:2 ~margins:4
        ~background:(Layout.opaque_bg panel_bg) rows in
    let clip =
      Layout.make_clip ~w:width ~h:(max 40 height) ~scrollbar:true list
    in
    Layout.set_background clip (Some (Layout.opaque_bg panel_bg));
    clip
  end

(** 仅替换左栏内容区（目录/搜索结果），不重建搜索输入框以保持输入焦点与 IME *)
let refresh_search_content_ui () =
  let width = !search_content_w_ref in
  let height = !search_content_h_ref in
  let content =
    if String.trim !search_query_ref = "" then
      build_toc_content ~width ~height ()
    else
      build_search_results ~width ~height ()
  in
  (match !search_content_ref with
   | Some old ->
       (try
          Bogue.Layout.disable_resize content;
          let ok = Bogue.Layout.replace_room ~by:content old in
          if ok then begin
            search_content_ref := Some content;
            Bogue.Layout.setx ~keep_resize:true content 0;
            Bogue.Layout.sety ~keep_resize:true content !search_content_y_ref;
            (try Bogue__B_layout.update_current_geom (Obj.magic content)
             with _ -> ());
            (match !toc_layout_ref with
             | Some r ->
                 (try Bogue__B_layout.update_current_geom (Obj.magic r)
                  with _ -> ())
             | None -> ());
            !relayout_ref ()
          end
        with _ -> ())
   | None -> ());
  search_update_count_label ()

let jump_to_search_result (idx : int) =
  if idx >= 0 && idx < Array.length !search_results_ref then begin
    let r = !search_results_ref.(idx) in
    let page = search_result_page r in
    search_current_ref := idx;
    !go_page_abs_ref page;
    if r.sres_end > r.sres_start then
      flash_text_range r.sres_chapter r.sres_start r.sres_end;
    refresh_search_content_ui ()
  end

let () = jump_search_result_ref := jump_to_search_result

let search_execute ?(jump_first = false) () =
  cancel_search_timeout ();
  let q = String.trim !search_query_ref in
  if q = "" then begin
    search_last_executed_ref := "";
    search_results_ref := [||];
    search_total_ref := 0;
    search_current_ref := -1
  end else begin
    let response =
      match !kernel_ref with
      | Some k -> Kernel.request k "Search" ("search:" ^ hex_encode_string q)
      | None -> None
    in
    let total, results =
      match response with
      | Some json -> parse_search_response json
      | None -> (0, [||])
    in
    search_last_executed_ref := q;
    search_results_ref := results;
    search_total_ref := total;
    search_current_ref := -1
  end;
  refresh_search_content_ui ();
  if jump_first && Array.length !search_results_ref > 0 then
    jump_to_search_result 0

let search_next () =
  let n = Array.length !search_results_ref in
  if n > 0 then begin
    let idx =
      if !search_current_ref < 0 then 0
      else (!search_current_ref + 1) mod n
    in
    jump_to_search_result idx
  end

let search_prev () =
  let n = Array.length !search_results_ref in
  if n > 0 then begin
    let idx =
      if !search_current_ref < 0 then n - 1
      else (!search_current_ref - 1 + n) mod n
    in
    jump_to_search_result idx
  end

let search_schedule () =
  cancel_search_timeout ();
  incr search_generation_ref;
  let gen = !search_generation_ref in
  search_timeout_ref :=
    Some (Bogue.Timeout.add 160 (fun () ->
      search_timeout_ref := None;
      if gen = !search_generation_ref then search_execute ()))

let on_search_input_change (inp : Input_field.t) =
  if !search_active_ref then begin
    search_query_ref := Input_field.get_text inp;
    if String.trim !search_query_ref = "" then
      search_execute ()
    else
      search_schedule ()
  end

let on_search_input_submit (inp : Input_field.t) =
  if !search_active_ref then begin
    search_query_ref := Input_field.get_text inp;
    let q = String.trim !search_query_ref in
    if q = "" then
      search_execute ()
    else if q = !search_last_executed_ref
            && Array.length !search_results_ref > 0 then begin
      cancel_search_timeout ();
      if !search_current_ref < 0 then jump_to_search_result 0
      else search_next ()
    end else
      search_execute ~jump_first:true ()
  end

let reset_search_state () =
  cancel_search_timeout ();
  incr search_generation_ref;
  search_active_ref := false;
  (try Input_field.clear_active () with _ -> ());
  search_query_ref := "";
  search_last_executed_ref := "";
  search_results_ref := [||];
  search_total_ref := 0;
  search_current_ref := -1;
  search_input_ref := None;
  search_count_label_ref := None;
  search_content_ref := None

(** 构建左侧栏：顶部搜索输入框 + 结果计数/上一个/下一个，下方为目录或搜索结果 *)
let build_left_panel () : Bogue.Layout.t =
  let open Bogue in
  let theme_mode = current_theme_mode () in
  let theme = Styles.get_theme theme_mode in
  let panel_bg =
    if theme_mode = `Light then (240, 240, 240)
    else theme.Styles.sidebar_bg
  in
  let text_rgb = theme.Styles.text_color in
  let accent_rgb = theme.Styles.accent_color in
  let muted_rgb =
    if theme_mode = `Dark then (160, 160, 160)
    else if theme_mode = `Paper then (120, 105, 85)
    else if theme_mode = `Ocean || theme_mode = `Forest || theme_mode = `Custom
    then rgb_mix text_rgb theme.Styles.sidebar_bg 0.45
    else (120, 120, 120)
  in
  let sep_rgb =
    if theme_mode = `Light then (215, 215, 215)
    else if theme_mode = `Dark then (54, 54, 54)
    else if theme_mode = `Paper then (205, 192, 168)
    else rgb_mix text_rgb theme.Styles.sidebar_bg 0.2
  in
  let input_bg =
    if theme_mode = `Light then (255, 255, 255)
    else if theme_mode = `Dark then (32, 32, 32)
    else if theme_mode = `Paper then (252, 247, 236)
    else rgb_mix theme.Styles.bg_color theme.Styles.sidebar_bg 0.8
  in
  let w = max 120 !left_panel_width_ref in
  let total_h = max 120 !toc_clip_height in
  if not !search_active_ref then begin
    search_input_ref := None;
    search_count_label_ref := None;
    search_content_ref := None;
    if current_book_id () <> "" then begin
      let has_thumbs = !fixed_mode_ref && !fixed_page_count_ref > 0 in
      if !left_tab_ref = Left_tab_thumbnails && not has_thumbs then
        left_tab_ref := Left_tab_toc;
      let tabs_spec =
        [(Left_tab_toc, "sidebar.toc")]
        @ (if has_thumbs then [(Left_tab_thumbnails, "sidebar.thumbnails")] else [])
        @ [(Left_tab_bookmarks, "sidebar.bookmarks")]
      in
      let tabs = build_left_tabs ~width:w ~tabs:tabs_spec () in
      let tab_h = Layout.height tabs in
      let content_h = max 60 (total_h - tab_h) in
      let content =
        match !left_tab_ref with
        | Left_tab_thumbnails ->
            build_thumbnail_content ~width:w ~height:content_h ()
        | Left_tab_bookmarks ->
            clear_thumbnail_state ();
            build_bookmark_content ~width:w ~height:content_h ()
        | Left_tab_toc ->
            clear_thumbnail_state ();
            build_toc_content ~width:w ~height:content_h ()
      in
      Layout.disable_resize tabs;
      Layout.disable_resize content;
      let panel =
        Layout.tower ~name:"left_tabs_panel" ~sep:0 ~margins:0
          ~resize:Layout.Resize.Disable
          ~background:(Layout.opaque_bg panel_bg)
          [ tabs; content ]
      in
      Layout.disable_resize panel;
      panel
    end else begin
      clear_thumbnail_state ();
      let content = build_toc_content ~width:w ~height:total_h () in
      Layout.disable_resize content;
      content
    end
  end else begin
  clear_thumbnail_state ();
  let input_w = max 60 (w - 10 - 24 - 4) in
  let input_h = 28 in
  let input =
    Input_field.create ~font_size:13
      ~prompt:(Locale.tr "search.placeholder")
      ~width:input_w ~height:input_h
      ~bg_rgb:input_bg ~fg_rgb:text_rgb ~prompt_rgb:muted_rgb
      ~border_rgb:sep_rgb
      ~on_change:on_search_input_change
      ~on_submit:on_search_input_submit
      !search_query_ref
  in
  search_input_ref := Some input;
  let input_room =
    match Input_field.layout input with
    | Some r -> r
    | None -> Layout.empty ~w:input_w ~h:input_h ()
  in
  let count_label =
    Widget.label ~size:11 ~align:Draw.Min ~fg:(Draw.opaque muted_rgb)
      (search_count_text ())
  in
  search_count_label_ref := Some count_label;
  let make_ctrl_btn text action =
    let lbl = Widget.label ~size:11 ~fg:(Draw.opaque accent_rgb) text in
    let btn =
      Widget.button ~kind:Button.Trigger
        ~label:(Widget.get_label lbl)
        ~bg_on:(Style.color_bg Draw.none)
        ~bg_off:(Style.color_bg Draw.none)
        ~bg_over:None
        ~action:(fun _ -> action ()) ""
    in
    Layout.resident ~w:46 ~h:22 btn
  in
  let prev_btn = make_ctrl_btn (Locale.tr "search.prev") search_prev in
  let next_btn = make_ctrl_btn (Locale.tr "search.next") search_next in
  let count_w = max 40 (w - 10 - 46 - 46 - 8) in
  let controls =
    Layout.flat ~sep:4 ~hmargin:0 ~vmargin:0 ~align:Draw.Center [
      Layout.resident ~w:count_w ~h:22 count_label;
      prev_btn;
      next_btn;
    ]
  in
  let close_lbl =
    Widget.label ~size:16 ~fg:(Draw.opaque muted_rgb) "×"
  in
  let close_btn =
    Widget.button ~kind:Button.Trigger
      ~label:(Widget.get_label close_lbl)
      ~bg_on:(Style.color_bg Draw.none)
      ~bg_off:(Style.color_bg Draw.none)
      ~bg_over:None
      ~action:(fun _ -> !close_search_ref ()) ""
  in
  let close_room = Layout.resident ~w:24 ~h:input_h close_btn in
  let input_row =
    Layout.flat ~sep:4 ~hmargin:0 ~vmargin:0 ~align:Draw.Center
      [ input_room; close_room ]
  in
  Layout.disable_resize input_room;
  Layout.disable_resize close_room;
  Layout.disable_resize input_row;
  Layout.disable_resize controls;
  let header =
    Layout.tower ~name:"search_header" ~sep:3 ~margins:4
      ~resize:Layout.Resize.Disable
      ~background:(Layout.opaque_bg panel_bg)
      [ input_row; controls ]
  in
  Layout.disable_resize header;
  let header_h = Layout.height header in
  let content_h = max 60 (total_h - header_h - 1) in
  let content =
    if String.trim !search_query_ref = "" then
      build_toc_content ~width:w ~height:content_h ()
    else
      build_search_results ~width:w ~height:content_h ()
  in
  let sep =
    Layout.resident ~w ~h:1
      (Widget.box ~w ~h:1 ~style:(Style.of_bg (Style.opaque_bg sep_rgb)) ())
  in
  Layout.disable_resize sep;
  Layout.disable_resize content;
  search_content_ref := Some content;
  search_content_y_ref := header_h + 1;
  search_content_w_ref := w;
  search_content_h_ref := content_h;
  let panel =
    Layout.tower ~name:"left_panel" ~sep:0 ~margins:0
      ~resize:Layout.Resize.Disable
      ~background:(Layout.opaque_bg panel_bg)
      [ header; sep; content ]
  in
  Layout.disable_resize panel;
  panel
  end

(** 刷新目录栏（打开新书后调用） *)
let refresh_toc () =
  let open Bogue in
  if not ((!is_left_sidebar_visible_ref) ()) then
    toc_dirty_ref := true
  else match !toc_layout_ref with
  | Some old_toc ->
      let new_toc = build_left_panel () in
      let _ = Layout.replace_room ~by:new_toc old_toc in
      toc_layout_ref := Some new_toc;
      toc_dirty_ref := false;
      (* replace_room 不会复制旧房间的尺寸，新目录按 build_toc 的默认宽高创建；
         立即按当前窗口布局重新套用一次，避免目录停留在旧尺寸/旧位置。 *)
      !relayout_ref ();
      (* 更新新房间的 current_geom：Bogue 的鼠标命中检测使用 current_geom，
         而它通常要等下一帧显示才刷新。折叠/展开目录后若立即再次点击，
         旧的几何位置会把点击落到其它行（例如点第 1 行却触发第 3 行）。 *)
      (try Bogue__B_layout.update_current_geom (Obj.magic new_toc) with _ -> ())
  | None -> ()

let () = do_refresh_toc := refresh_toc

let () =
  bookmarks_page_changed_ref := (fun () ->
    if !left_tab_ref = Left_tab_bookmarks && not !search_active_ref
       && current_book_id () <> "" then
      refresh_toc ())

(** 打开搜索：切换搜索模式、展开左栏并聚焦搜索框 *)
let open_search () =
  if !search_active_ref then begin
    !ensure_toc_visible_ref ();
    (match !search_input_ref with
     | Some inp -> (try Input_field.focus inp with _ -> ())
     | None -> ())
  end else begin
    search_sidebar_was_visible_ref := !is_left_sidebar_visible_ref ();
    search_active_ref := true;
    !ensure_toc_visible_ref ();
    refresh_toc ();
    (match !search_input_ref with
     | Some inp -> (try Input_field.focus inp with _ -> ())
     | None -> ())
  end

(** 关闭搜索 UI：清空搜索状态并恢复左侧目录栏；若左栏仅因搜索才自动展开则一并收起 *)
let close_search () =
  cancel_search_timeout ();
  incr search_generation_ref;
  let was_active = !search_active_ref in
  search_active_ref := false;
  (try Input_field.clear_active () with _ -> ());
  search_query_ref := "";
  search_last_executed_ref := "";
  search_results_ref := [||];
  search_total_ref := 0;
  search_current_ref := -1;
  search_input_ref := None;
  search_count_label_ref := None;
  search_content_ref := None;
  if was_active then begin
    refresh_toc ();
    if not !search_sidebar_was_visible_ref then
      !hide_toc_if_visible_ref ()
  end

let () = close_search_ref := close_search

(** ── 书签管理：添加/移除当前页书签 ── *)

let current_page_bookmarks () : Db.bookmark list =
  match !db_ref with
  | Some db when current_book_id () <> "" ->
      let page = current_page_1 () in
      (try
         load_book_bookmarks db (current_book_id ())
         |> List.filter (fun (bm : Db.bookmark) ->
              bookmark_display_page bm = page)
       with _ -> [])
  | _ -> []

let is_current_page_bookmarked () : bool =
  current_page_bookmarks () <> []

let toggle_bookmark_current_page () : unit =
  match !db_ref with
  | Some db when current_book_id () <> "" ->
      let book_id = current_book_id () in
      let page = current_page_1 () in
      let existing = current_page_bookmarks () in
      (match existing with
       | _ :: _ ->
           List.iter (fun (bm : Db.bookmark) ->
             (try Db.delete_bookmark db bm.Db.bm_id with _ -> ())
           ) existing
       | [] ->
           let ch_idx, off =
             if !fixed_mode_ref then (!engine_cur_page, 0)
             else match anchor_of_page !engine_cur_page with
                  | Some (ch, o) -> (ch, o)
                  | None -> (-1, -1)
           in
           (try Db.add_bookmark ~chapter_index:ch_idx ~char_offset:off
                  db book_id page ""
            with _ -> ()));
      if !left_tab_ref = Left_tab_bookmarks && not !search_active_ref then
        refresh_toc ();
      (try !do_refresh_menubar () with _ -> ())
  | _ -> ()

(** 设置主题（亮色 / 暗色 / 纸色）：更新 Bogue 配色、窗口清屏色、标题栏，
    并重建菜单/工具栏/目录/笔记栏 *)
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
      !relayout_ref ()

(* ── 右侧笔记栏 ── *)

(** 笔记锚点对应的当前页（1-based）；旧数据回退到原 page 字段 *)
let note_display_page (note : Db.note) : int =
  if note.Db.n_chapter_index >= 0 then
    if !fixed_mode_ref then note.Db.n_chapter_index + 1
    else
      match page_of_anchor note.Db.n_chapter_index note.Db.n_char_offset with
      | Some p -> p + 1
      | None -> max 1 note.Db.n_page
  else max 1 note.Db.n_page

(** 把 "第 %d 页" 这类本地化格式串应用到页码；
    格式串损坏时退回简单的 "P<page>"。 *)
let note_page_label (page : int) =
  try
    Printf.sprintf
      (Scanf.format_from_string (Locale.tr "notes.page") "%d") page
  with _ -> Printf.sprintf "P%d" page

(** 悬停笔记内容时显示手型光标 *)
let hand_cursor = lazy (
  match Tsdl.Sdl.create_system_cursor Tsdl.Sdl.System_cursor.hand with
  | Ok c -> Some c
  | Error _ -> None)

(** 判断一个 Unicode 码点是否按全角（宽字符）计宽 *)
let uchar_is_wide (u : Uchar.t) =
  let c = Uchar.to_int u in
  (c >= 0x1100 && c <= 0x115F)
  || (c >= 0x2E80 && c <= 0x303E)
  || (c >= 0x3041 && c <= 0x33FF)
  || (c >= 0x3400 && c <= 0x4DBF)
  || (c >= 0x4E00 && c <= 0x9FFF)
  || (c >= 0xA000 && c <= 0xA4CF)
  || (c >= 0xAC00 && c <= 0xD7A3)
  || (c >= 0xF900 && c <= 0xFAFF)
  || (c >= 0xFE30 && c <= 0xFE4F)
  || (c >= 0xFF00 && c <= 0xFF60)
  || (c >= 0xFFE0 && c <= 0xFFE6)
  || (c >= 0x20000 && c <= 0x3FFFD)

(** Bogue 的 Text_display 只在空格/换行处断行，连续中文会被裁掉。
    这里按半角宽度估算，在宽字符后插入换行；英文仍交给 Bogue 按空格换行。 *)
let wrap_cjk ~(max_units : int) (text : string) : string =
  let buf = Buffer.create (String.length text + (String.length text / 8)) in
  let units = ref 0 in
  let i = ref 0 in
  let n = String.length text in
  while !i < n do
    let dec = String.get_utf_8_uchar text !i in
    let u = Uchar.utf_decode_uchar dec in
    let len = Uchar.utf_decode_length dec in
    let ch = String.sub text !i len in
    if ch = "\n" then begin
      Buffer.add_char buf '\n';
      units := 0
    end else begin
      Buffer.add_string buf ch;
      let wide = uchar_is_wide u in
      units := !units + (if wide then 2 else 1);
      let next_is_newline =
        !i + len < n && text.[!i + len] = '\n' in
      if !units >= max_units
         && (wide || ch = " " || ch = "\t")
         && not next_is_newline
      then begin
        Buffer.add_char buf '\n';
        units := 0
      end
    end;
    i := !i + len
  done;
  Buffer.contents buf

(* ── 翻译文本字体回退：默认 UI 字体（如微软雅黑）不含韩文音节，
   翻译结果/历史等按字符选择后备字体（Arial Unicode / Malgun Gothic 等） ── *)

let fallback_path_key (p : string) : string =
  let b = Buffer.create (String.length p) in
  String.iter (fun ch ->
    Buffer.add_char b (if ch = '\\' then '/' else Char.lowercase_ascii ch)) p;
  Buffer.contents b

let fallback_font_paths : string list Lazy.t = lazy (
  let candidates = [
    (* Windows：Arial Unicode 同时覆盖简繁中文、日文、韩文与西里尔文 *)
    "C:/Windows/Fonts/ARIALUNI.ttf";
    "C:/Windows/Fonts/malgun.ttf";
    "C:/Windows/Fonts/malgunbd.ttf";
    "C:/Windows/Fonts/YuGothR.ttc";
    "C:/Windows/Fonts/msjh.ttc";
    "C:/Windows/Fonts/msgothic.ttc";
    (* macOS *)
    "/System/Library/Fonts/Supplemental/Arial Unicode.ttf";
    "/System/Library/Fonts/AppleSDGothicNeo.ttc";
    "/System/Library/Fonts/Supplemental/AppleGothic.ttf";
    "/System/Library/Fonts/Hiragino Sans GB.ttc";
    (* Linux *)
    "/usr/share/fonts/opentype/noto/NotoSansCJK-Regular.ttc";
    "/usr/share/fonts/truetype/noto/NotoSansCJK-Regular.ttc";
    "/usr/share/fonts/truetype/unfonts-core/UnDotum.ttf";
    "/usr/share/fonts/truetype/nanum/NanumGothic.ttf";
  ] in
  let primary = fallback_path_key Engine.default_font_path in
  let seen = Hashtbl.create 8 in
  List.filter (fun p ->
    if not (Sys.file_exists p) then false
    else
      let np = fallback_path_key p in
      if np = primary || Hashtbl.mem seen np then false
      else begin
        Hashtbl.add seen np ();
        true
      end
  ) candidates)

let fallback_font_cache : (string * int, Engine.font) Hashtbl.t =
  Hashtbl.create 16
let fallback_font_failed : (string * int, bool) Hashtbl.t =
  Hashtbl.create 16

let get_fallback_font (path : string) (size : int) : Engine.font option =
  match Hashtbl.find_opt fallback_font_cache (path, size) with
  | Some f -> Some f
  | None ->
      if Hashtbl.mem fallback_font_failed (path, size) then None
      else
        (try
           let f = Engine.open_font ~size path in
           Hashtbl.add fallback_font_cache (path, size) f;
           Some f
         with _ ->
           Hashtbl.add fallback_font_failed (path, size) true;
           None)

let fallback_primary_font (size : int) : Engine.font option =
  get_fallback_font Engine.default_font_path size

let translate_glyph_support_cache : (int * int, bool) Hashtbl.t =
  Hashtbl.create 4096

let font_has_glyph (f : Engine.font) (cp : int) : bool =
  if cp < 128 then true
  else
    match Hashtbl.find_opt translate_glyph_support_cache (f.Engine.id, cp) with
    | Some b -> b
    | None ->
        let b =
          try Tsdl_ttf.Ttf.glyph_is_provided f.Engine.ttf cp
          with _ -> true
        in
        Hashtbl.replace translate_glyph_support_cache (f.Engine.id, cp) b;
        b

let utf8_codepoint_list (s : string) : (int * string) list =
  let n = String.length s in
  let rec loop i acc =
    if i >= n then List.rev acc
    else begin
      let dec = String.get_utf_8_uchar s i in
      let len = max 1 (Uchar.utf_decode_length dec) in
      let len = min len (n - i) in
      let sub = String.sub s i len in
      let cp =
        if Uchar.utf_decode_is_valid dec
        then Uchar.to_int (Uchar.utf_decode_uchar dec)
        else 0xFFFD
      in
      loop (i + len) ((cp, sub) :: acc)
    end
  in
  loop 0 []

let fallback_display_fonts (size : int) : Engine.font option * Engine.font list =
  match fallback_primary_font size with
  | None -> (None, [])
  | Some primary ->
      let fallbacks =
        List.filter_map (fun path ->
          match get_fallback_font path size with
          | Some f when f.Engine.id <> primary.Engine.id -> Some f
          | _ -> None) (Lazy.force fallback_font_paths)
      in
      (Some primary, fallbacks)

(** 为单行 Bogue Label 选择能完整覆盖文本的后备字体；默认字体已覆盖时返回 None *)
let choose_label_font_for_text ~(size : int) (text : string)
    : Bogue.Label.font option =
  match fallback_display_fonts size with
  | None, _ -> None
  | Some primary, _fallbacks ->
      let cps =
        utf8_codepoint_list text |> List.map fst
        |> List.filter (fun cp -> cp >= 128)
      in
      if cps = [] || List.for_all (font_has_glyph primary) cps then None
      else begin
        let missing f =
          List.length (List.filter (fun cp -> not (font_has_glyph f cp)) cps)
        in
        let m_primary = missing primary in
        let cands =
          List.filter_map (fun path ->
            match get_fallback_font path size with
            | None -> None
            | Some f -> Some (missing f, path)) (Lazy.force fallback_font_paths)
        in
        let best =
          List.fold_left (fun acc (m, p) ->
            match acc with
            | None -> Some (m, p)
            | Some (bm, _) when m < bm -> Some (m, p)
            | _ -> acc) None cands
        in
        match best with
        | Some (m, path) when m < m_primary ->
            Some (Bogue.Label.font_from_file path)
        | _ -> None
      end

(** 为 Engine 字体（笔记编辑器等）选择能覆盖文本的后备字体 *)
let choose_engine_font_for_text ~(size : int) ~(primary_path : string)
    (text : string) : Engine.font =
  let primary =
    try Engine.open_font ~size primary_path
    with _ ->
      (try Engine.open_font ~size Engine.default_font_path
       with _ -> Engine.open_font ~size primary_path)
  in
  let cps =
    utf8_codepoint_list text |> List.map fst
    |> List.filter (fun cp -> cp >= 128)
  in
  if cps = [] || List.for_all (font_has_glyph primary) cps then primary
  else begin
    let missing f =
      List.length (List.filter (fun cp -> not (font_has_glyph f cp)) cps)
    in
    let m_primary = missing primary in
    let cands =
      List.filter_map (fun path ->
        match get_fallback_font path size with
        | None -> None
        | Some f -> Some (missing f, path)) (Lazy.force fallback_font_paths)
    in
    let best =
      List.fold_left (fun acc (m, p) ->
        match acc with
        | None -> Some (m, p)
        | Some (bm, _) when m < bm -> Some (m, p)
        | _ -> acc) None cands
    in
    match best with
    | Some (m, path) when m < m_primary ->
        (match get_fallback_font path size with
         | Some f -> f
         | None -> primary)
    | _ -> primary
  end

let make_fallback_label ?(align = Bogue.Draw.Center) ~size ~fg (text : string) =
  match choose_label_font_for_text ~size text with
  | Some font -> Bogue.Widget.label ~size ~align ~fg ~font text
  | None -> Bogue.Widget.label ~size ~align ~fg text

(** 在 Sdl_area 中按字符集混合后备字体绘制一行文字，用于翻译结果/历史正文 *)
let draw_fallback_text_line ?(x_off = 0) ?(y_off = 0)
    (renderer : Tsdl.Sdl.renderer)
    ~(size : int) ~(line_h : int) ~(fg : int * int * int) (text : string) : unit =
  match fallback_display_fonts size with
  | None, _ -> ()
  | Some primary, fallbacks ->
      let pick_font cp =
        if cp < 128 then primary
        else if font_has_glyph primary cp then primary
        else
          match List.find_opt (fun f -> font_has_glyph f cp) fallbacks with
          | Some f -> f
          | None -> primary
      in
      let runs = ref [] in
      let cur_font = ref None in
      let buf = Buffer.create 64 in
      let flush_run () =
        match !cur_font with
        | Some f when Buffer.length buf > 0 ->
            runs := (f, Buffer.contents buf) :: !runs;
            Buffer.clear buf
        | _ -> ()
      in
      List.iter (fun (cp, sub) ->
        let f = pick_font cp in
        (match !cur_font with
         | Some cf when cf.Engine.id = f.Engine.id -> ()
         | Some _ ->
             flush_run ();
             cur_font := Some f
         | None -> cur_font := Some f);
        Buffer.add_string buf sub) (utf8_codepoint_list text);
      flush_run ();
      let runs = List.rev !runs in
      let ascent f =
        try Tsdl_ttf.Ttf.font_ascent f.Engine.ttf with _ -> size
      in
      let font_height f =
        try Tsdl_ttf.Ttf.font_height f.Engine.ttf with _ -> line_h
      in
      let baseline = y_off + (line_h - font_height primary) / 2 + ascent primary in
      let (r, g, b) = fg in
      let color = Tsdl.Sdl.Color.create ~r ~g ~b ~a:255 in
      let x = ref x_off in
      List.iter (fun (f, s) ->
        match Tsdl_ttf.Ttf.render_utf8_blended f.Engine.ttf s color with
        | Ok surface ->
            (match Tsdl.Sdl.create_texture_from_surface renderer surface with
             | Ok tex ->
                 (match Tsdl.Sdl.query_texture tex with
                  | Ok (_, _, (tw, th)) ->
                      let y = baseline - ascent f in
                      let dst =
                        Tsdl.Sdl.Rect.create ~x:!x ~y ~w:tw ~h:th
                      in
                      ignore (Tsdl.Sdl.render_copy renderer tex ~dst);
                      x := !x + tw
                  | Error _ -> ());
                 Tsdl.Sdl.destroy_texture tex
             | Error _ -> ());
            Tsdl.Sdl.free_surface surface
        | Error _ -> ()) runs

(** 构建多行文本 Sdl_area 控件（卡片等需要点击连接而无法用单行 Label 的场景） *)
let build_fallback_text_widget ~(w : int) ~(h : int) ~(size : int)
    ~(line_h : int) ~(fg : int * int * int) ~(bg : int * int * int)
    (wrapped : string) : Bogue.Widget.t =
  let open Bogue in
  let widget =
    Widget.sdl_area ~w ~h ~style:(Style.of_bg (Style.opaque_bg bg)) ()
  in
  let area = Widget.get_sdl_area widget in
  Sdl_area.clear area;
  Sdl_area.add area ~name:"fallback_text" (fun renderer ->
    let lines = String.split_on_char '
' wrapped in
    List.iteri (fun i line ->
      if line <> "" then
        draw_fallback_text_line ~y_off:(i * line_h) renderer
          ~size ~line_h ~fg line) lines);
  Sdl_area.update area;
  widget

(** 与 wrapped_label_rooms 相同的换行方式，但每行用支持字符回退的 Sdl_area 绘制 *)
let wrapped_fallback_label_rooms ~(w : int) ~(size : int) ~(line_h : int)
    ~(fg : int * int * int) ~(bg : int * int * int) (text : string)
    : Bogue.Layout.t list =
  let open Bogue in
  let max_units = max 16 (w / 8) in
  let wrapped = wrap_cjk ~max_units text in
  let lines =
    String.split_on_char '\n' wrapped |> List.filter (fun l -> l <> "")
  in
  List.map (fun line ->
    let widget =
      Widget.sdl_area ~w ~h:line_h
        ~style:(Style.of_bg (Style.opaque_bg bg)) ()
    in
    let area = Widget.get_sdl_area widget in
    Sdl_area.clear area;
    Sdl_area.add area ~name:"fallback_text" (fun renderer ->
      draw_fallback_text_line renderer ~size ~line_h ~fg line);
    Sdl_area.update area;
    Layout.resident ~w ~h:line_h widget
  ) lines

(** 把笔记正文转成带颜色的简单 HTML：Bogue 的 text_display 不支持文字颜色，
    用 html 控件的 <font color> 保证暗色主题下仍可读。 *)
let note_html ~(text_rgb : int * int * int) (text : string) =
  let (r, g, b) = text_rgb in
  let buf = Buffer.create (String.length text + 32) in
  String.iter (fun c ->
    match c with
    | '<' -> Buffer.add_string buf "&lt;"
    | '>' -> Buffer.add_string buf "&gt;"
    | '&' -> Buffer.add_string buf "&amp;"
    | '\n' -> Buffer.add_string buf "<br>"
    | c -> Buffer.add_char buf c
  ) text;
  Printf.sprintf {|<font color="#%02X%02X%02X">%s</font>|}
    r g b (Buffer.contents buf)

(** Bogue 的 html 控件未指定高度时默认使用 128px，导致卡片大面积留白；
    按 wrap_cjk 预先折好的行数计算实际文本高度，使笔记/高亮卡片贴合内容。 *)
let card_text_line_skip = lazy (
  try
    let f = Engine.open_font ~size:14 Engine.default_font_path in
    max 1 f.Engine.line_skip
  with _ -> 20)

let card_html_height ~(wrapped : string) : int =
  let lines =
    1 + String.fold_left (fun n c -> if c = '\n' then n + 1 else n) 0 wrapped
  in
  lines * Lazy.force card_text_line_skip + 2

(** 保存/取消编辑笔记（多行编辑器提供文本） *)
let save_note_text (note_id : int) (raw : string) =
  let text = String.trim raw in
  (try Tsdl.Sdl.stop_text_input () with _ -> ());
  if text <> "" then begin
    (match !db_ref with
     | Some db -> (try Db.update_note db note_id text with _ -> ())
     | None -> ());
    if !new_note_editing_id = Some note_id then new_note_editing_id := None;
    editing_note_id := None;
    Note_editor.clear_active_editor ();
    note_edit_draft := None;
    refresh_page_notes ();
    render_underlines_only ();
    !refresh_notes_ref ()
  end

let cancel_note_edit () =
  (try Tsdl.Sdl.stop_text_input () with _ -> ());
  cleanup_new_note ();
  editing_note_id := None;
  Note_editor.clear_active_editor ();
  note_edit_draft := None;
  new_note_editing_id := None;
  refresh_page_notes ();
  render_underlines_only ();
  !refresh_notes_ref ()

(** 同一页点击笔记/高亮卡片时：只在需要时清理选区/编辑状态，
    只刷新闪烁图层，不重绘整页、不重建笔记栏，避免闪烁和列表跳回顶部 *)
let prepare_same_page_card_click () =
  if !editing_note_id <> None then begin
    reset_selection ();
    render_underlines_only ();
    !refresh_notes_ref ()
  end else if selection_range () <> None then begin
    reset_selection ();
    render_marks_only ();
    !refresh_notes_ref ()
  end

(** 单击笔记：跳到所在页并短暂高亮对应原文；快速双击进入编辑 *)
let handle_note_click (note : Db.note) =
  let now = Unix.gettimeofday () in
  match !last_note_click with
  | Some (id, t) when id = note.Db.n_id && now -. t < 0.5 ->
      last_note_click := None;
      cleanup_new_note ();
      Hashtbl.remove collapsed_note_ids note.Db.n_id;
      editing_note_id := Some note.Db.n_id;
      new_note_editing_id := None;
      note_edit_draft := None;
      !refresh_notes_ref ()
  | _ ->
      last_note_click := Some (note.Db.n_id, now);
      let display_page = note_display_page note in
      if display_page = current_page_1 () then
        prepare_same_page_card_click ()
      else
        !go_page_abs_ref display_page;
      if note.Db.n_chapter_index >= 0
         && note.Db.n_char_end_offset > note.Db.n_char_offset then
        flash_text_range note.Db.n_chapter_index
          note.Db.n_char_offset note.Db.n_char_end_offset

(** 单击高亮卡片：跳到所在页并短暂高亮对应原文 *)
let handle_highlight_click (h : Db.highlight) =
  let display_page = highlight_display_page h in
  if display_page = current_page_1 () then
    prepare_same_page_card_click ()
  else
    !go_page_abs_ref display_page;
  if h.Db.h_chapter_index >= 0 && h.Db.h_end_offset > h.Db.h_start_offset then
    flash_text_range h.Db.h_chapter_index h.Db.h_start_offset h.Db.h_end_offset

(** 折叠/展开笔记或高亮卡片（只显示标题行） *)
let toggle_note_collapsed (note_id : int) =
  if Hashtbl.mem collapsed_note_ids note_id then
    Hashtbl.remove collapsed_note_ids note_id
  else
    Hashtbl.add collapsed_note_ids note_id ();
  !refresh_notes_ref ()

let toggle_highlight_collapsed (highlight_id : int) =
  if Hashtbl.mem collapsed_highlight_ids highlight_id then
    Hashtbl.remove collapsed_highlight_ids highlight_id
  else
    Hashtbl.add collapsed_highlight_ids highlight_id ();
  !refresh_notes_ref ()

(** 卡片标题：取内容前几个字符（折叠展开标题），去掉换行等空白 *)
let title_snippet ?(max_chars = 8) (text : string) : string =
  let buf = Buffer.create 32 in
  let n = String.length text in
  let count = ref 0 in
  let last_space = ref true in
  let i = ref 0 in
  let stop = ref false in
  while !i < n && not !stop do
    if !count >= max_chars then stop := true
    else begin
      let dec = String.get_utf_8_uchar text !i in
      let u = Uchar.utf_decode_uchar dec in
      let len = Uchar.utf_decode_length dec in
      let c = Uchar.to_int u in
      if c = 0x0A || c = 0x0D || c = 0x09 || c = 0x20 then begin
        if !count > 0 && not !last_space then begin
          Buffer.add_char buf ' ';
          incr count;
          last_space := true
        end
      end else begin
        Buffer.add_substring buf text !i len;
        incr count;
        last_space := false
      end;
      i := !i + len
    end
  done;
  let s = String.trim (Buffer.contents buf) in
  if !i < n && s <> "" then s ^ "…" else s

(** 卡片标题 = 内容前几个字 + 页码；正文为空时只显示页码 *)
let card_title (content : string) (page : int) : string =
  let snippet = title_snippet content in
  if snippet = "" then note_page_label page
  else snippet ^ " · " ^ note_page_label page

(** 笔记引用的原文：优先按选区/锚点从当前文本缓存取出，
    旧笔记锚点无效时回退到关联高亮的文本 *)
let note_quote_source_text (note : Db.note) : string =
  let raw =
    if note.Db.n_chapter_index >= 0
       && note.Db.n_char_end_offset > note.Db.n_char_offset then
      selected_text note.Db.n_chapter_index note.Db.n_char_offset
        note.Db.n_char_end_offset
    else ""
  in
  if raw <> "" then raw
  else
    match note.Db.n_highlight_id with
    | Some hid ->
        (match List.find_opt (fun (h : Db.highlight) -> h.Db.h_id = hid)
                 !all_highlights_ref with
         | Some h -> h.Db.h_text
         | None -> "")
    | None -> ""

(** 折叠引用文本中的换行/连续空白为单个空格，保持单行显示 *)
let normalize_quote_text (s : string) : string =
  let buf = Buffer.create (String.length s) in
  let last_space = ref true in
  String.iter (fun c ->
    match c with
    | ' ' | '\n' | '\r' | '\t' ->
        if not !last_space then begin
          Buffer.add_char buf ' ';
          last_space := true
        end
    | _ ->
        Buffer.add_char buf c;
        last_space := false
  ) s;
  String.trim (Buffer.contents buf)

let card_quote_font = lazy (
  try Engine.open_font ~size:11 Engine.default_font_path
  with _ -> Engine.open_font ~size:14 Engine.default_font_path)

(** 引用小字单行显示：完整放得下时加中文引号，放不下时截断并加省略号 *)
let fit_quote_line (font : Engine.font) ~(max_w : int) (text : string) : string =
  if text = "" then ""
  else begin
    let open_q = "“" and close_q = "”" and ell = "…" in
    let width s = Engine.display_width font ~char_spacing:0 s in
    let ow = width open_q and cw = width close_q and ew = width ell in
    let max_inner = max_w - ow - cw in
    let full_w = width text in
    if max_w <= ew && max_w < full_w then ""
    else if full_w + ow + cw <= max_w then open_q ^ text ^ close_q
    else if max_inner <= ew then
      if ew <= max_w then ell else ""
    else
      let rec loop end_pos =
        let sub = String.sub text 0 end_pos in
        if width sub + ew <= max_inner then open_q ^ sub ^ ell ^ close_q
        else if end_pos = 0 then open_q ^ ell ^ close_q
        else loop (prev_utf8_boundary text end_pos)
      in
      loop (String.length text)
  end

(** 单条笔记卡片：折叠按钮 + 页码（点击跳转）+ 删除按钮 + 引用小字 + 自动换行的正文 *)
let build_note_card ~(width : int) ~(card_rgb : int * int * int)
    ~(text_rgb : int * int * int) ~(accent_rgb : int * int * int)
    ~(muted_rgb : int * int * int)
    (note : Db.note) : Bogue.Layout.t =
  let open Bogue in
  let display_page = note_display_page note in
  let accent = Draw.opaque accent_rgb in
  let title_text =
    if note_is_region note then begin
      let base =
        Locale.tr "notes.region_prefix" ^ " · " ^ note_page_label display_page
      in
      let snippet = title_snippet note.Db.n_content in
      if snippet = "" then base else snippet ^ " · " ^ base
    end else card_title note.Db.n_content display_page
  in
  let page_label =
    make_fallback_label ~size:11 ~fg:accent title_text in
  let page_btn = Widget.button ~kind:Button.Trigger
      ~label:(Widget.get_label page_label)
      ~bg_on:(Style.color_bg Draw.none)
      ~bg_off:(Style.color_bg Draw.none)
      ~bg_over:None
      ~action:(fun _ -> !go_page_abs_ref display_page) "" in
  let delete_label =
    Widget.label ~size:12 ~fg:(Draw.opaque (190, 90, 90)) "×" in
  let delete_btn = Widget.button ~kind:Button.Trigger
      ~label:(Widget.get_label delete_label)
      ~bg_on:(Style.color_bg Draw.none)
      ~bg_off:(Style.color_bg Draw.none)
      ~bg_over:None
      ~action:(fun _ -> delete_note_by_id note.Db.n_id) "" in
  let is_editing =
    match !editing_note_id with
    | Some id -> id = note.Db.n_id
    | None -> false
  in
  let collapsed =
    (not is_editing) && Hashtbl.mem collapsed_note_ids note.Db.n_id in
  let toggle_label =
    Widget.label ~size:14 ~fg:accent (if collapsed then "+" else "-") in
  let toggle_btn = Widget.button ~kind:Button.Trigger
      ~label:(Widget.get_label toggle_label)
      ~bg_on:(Style.color_bg Draw.none)
      ~bg_off:(Style.color_bg Draw.none)
      ~bg_over:None
      ~action:(fun _ ->
        if not is_editing then toggle_note_collapsed note.Db.n_id) "" in
  let header = Layout.flat ~sep:2 ~hmargin:2 ~vmargin:0 ~align:Draw.Center [
      Layout.resident toggle_btn;
      Layout.resident page_btn;
      Layout.resident delete_btn;
    ] in
  let content_w = max 80 (width - 22) in
  let quote_row =
    let raw = normalize_quote_text (note_quote_source_text note) in
    if raw = "" then []
    else
      let line =
        try fit_quote_line (Lazy.force card_quote_font)
              ~max_w:(max 20 (content_w - 8)) raw
        with _ -> raw
      in
      if line = "" then []
      else
        [ Layout.resident ~w:content_w
            (make_fallback_label ~size:11 ~align:Draw.Min
               ~fg:(Draw.opaque muted_rgb) line) ]
  in
  match !editing_note_id with
  | Some id when id = note.Db.n_id ->
      (* 双击进入编辑：卡片位置显示多行编辑器（回车换行）+ 保存/取消 *)
      let editor_bg =
        match current_theme_mode () with
        | `Dark -> (36, 36, 36)
        | `Paper -> (252, 247, 236)
        | `Ocean | `Forest | `Custom -> (Styles.get_theme (current_theme_mode ())).Styles.bg_color
        | `Light -> (255, 255, 255)
      in
      (* 编辑框背景独立于卡片高亮背景，文字颜色按编辑框背景取深/浅色，
         避免卡片背景为深色时白字落在浅色编辑框上看不见 *)
      let editor_fg = readable_text_rgb editor_bg in
      let initial_text, cursor_pos, scroll =
        match !note_edit_draft with
        | Some (id, txt, cur, scr) when id = note.Db.n_id -> (txt, cur, scr)
        | _ -> (note.Db.n_content, -1, 0)
      in
      let editor_font =
        let primary_path =
          try
            let p = reader_font_path () in
            if Sys.file_exists p then p else Engine.default_font_path
          with _ -> Engine.default_font_path
        in
        choose_engine_font_for_text ~size:14 ~primary_path initial_text
      in
      let editor =
        Note_editor.create ~width:(content_w - 2) ~initial:initial_text
          ~font:editor_font ~bg_rgb:editor_bg ~fg_rgb:editor_fg
          ~on_cancel:(fun () -> cancel_note_edit ())
          ~cursor_pos ~scroll
          ~on_change:(fun ed ->
            note_edit_draft :=
              Some (note.Db.n_id, Note_editor.get_text ed,
                    Note_editor.get_cursor ed, Note_editor.get_scroll ed))
          ~on_height_change:(fun _ ->
            Sync.push (fun () ->
              if !editing_note_id = Some note.Db.n_id then
                !refresh_notes_ref ()))
          () in
      let editor_room =
        match Note_editor.layout editor with
        | Some r -> r
        | None -> Layout.empty ~w:(content_w - 2) ~h:(Note_editor.height editor) ()
      in
      let editor_box =
        Layout.flat ~margins:1 ~background:(input_box_background ()) [editor_room] in
      let save () = save_note_text note.Db.n_id (Note_editor.get_text editor) in
      let save_btn = Widget.button ~kind:Button.Trigger
          (Locale.tr "notes.save") ~action:(fun _ -> save ()) in
      let cancel_btn = Widget.button ~kind:Button.Trigger
          (Locale.tr "notes.cancel") ~action:(fun _ -> cancel_note_edit ()) in
      Layout.tower ~sep:4 ~margins:3
        ~background:(Layout.opaque_bg card_rgb)
        (header :: (quote_row @ [
          editor_box;
          Layout.flat ~sep:6 ~hmargin:2 ~vmargin:0 ~align:Draw.Min [
            Layout.resident ~w:72 ~h:26 save_btn;
            Layout.resident ~w:72 ~h:26 cancel_btn;
          ];
        ]))
  | _ ->
      if collapsed then
        Layout.tower ~sep:2 ~margins:3
          ~background:(Layout.opaque_bg card_rgb) [header]
      else begin
        (* Bogue 的换行按空格切分，中文长句需要预先按显示宽度插入换行 *)
        let wrapped = wrap_cjk ~max_units:(max 16 (content_w / 8)) note.Db.n_content in
        let content =
          build_fallback_text_widget ~w:content_w
            ~h:(card_html_height ~wrapped) ~size:14
            ~line_h:(Lazy.force card_text_line_skip)
            ~fg:text_rgb ~bg:card_rgb wrapped in
        (* 单击显示对应段落；双击编辑笔记 *)
        Widget.add_connection content
          (Widget.connect_main content content
             (fun _ _ _ -> handle_note_click note)
             Trigger.buttons_down);
        (match Lazy.force hand_cursor with
         | Some c -> Widget.set_cursor content (Some c)
         | None -> ());
        Layout.tower ~sep:2 ~margins:3
          ~background:(Layout.opaque_bg card_rgb)
          (header :: (quote_row @ [
            Layout.resident ~w:content_w content;
          ]))
      end

(** 单条高亮卡片：页码（点击跳转）+ 删除按钮 + 高亮原文 *)
let build_highlight_card ~(width : int) ~(card_rgb : int * int * int)
    ~(text_rgb : int * int * int) ~(accent_rgb : int * int * int)
    (h : Db.highlight) : Bogue.Layout.t =
  let open Bogue in
  let display_page = highlight_display_page h in
  let accent = Draw.opaque accent_rgb in
  let page_label =
    make_fallback_label ~size:11 ~fg:accent
      (card_title h.Db.h_text display_page) in
  let page_btn = Widget.button ~kind:Button.Trigger
      ~label:(Widget.get_label page_label)
      ~bg_on:(Style.color_bg Draw.none)
      ~bg_off:(Style.color_bg Draw.none)
      ~bg_over:None
      ~action:(fun _ -> !go_page_abs_ref display_page) "" in
  let delete_label =
    Widget.label ~size:12 ~fg:(Draw.opaque (190, 90, 90)) "×" in
  let delete_btn = Widget.button ~kind:Button.Trigger
      ~label:(Widget.get_label delete_label)
      ~bg_on:(Style.color_bg Draw.none)
      ~bg_off:(Style.color_bg Draw.none)
      ~bg_over:None
      ~action:(fun _ -> delete_highlight_by_id h.Db.h_id) "" in
  let collapsed = Hashtbl.mem collapsed_highlight_ids h.Db.h_id in
  let toggle_label =
    Widget.label ~size:14 ~fg:accent (if collapsed then "+" else "-") in
  let toggle_btn = Widget.button ~kind:Button.Trigger
      ~label:(Widget.get_label toggle_label)
      ~bg_on:(Style.color_bg Draw.none)
      ~bg_off:(Style.color_bg Draw.none)
      ~bg_over:None
      ~action:(fun _ -> toggle_highlight_collapsed h.Db.h_id) "" in
  let hl_rgb = highlight_rgb h in
  let swatch_widget =
    Widget.box ~w:10 ~h:10
      ~style:(Style.of_bg (Style.opaque_bg hl_rgb)) ()
  in
  let swatch_room = Layout.resident ~w:12 ~h:12 swatch_widget in
  let header = Layout.flat ~sep:2 ~hmargin:2 ~vmargin:0 ~align:Draw.Center [
      Layout.resident toggle_btn;
      swatch_room;
      Layout.resident page_btn;
      Layout.resident delete_btn;
    ] in
  let content_w = max 80 (width - 22) in
  if collapsed then
    Layout.tower ~sep:2 ~margins:3
      ~background:(Layout.opaque_bg card_rgb) [header]
  else begin
    let wrapped = wrap_cjk ~max_units:(max 16 (content_w / 8)) h.Db.h_text in
    let content =
      build_fallback_text_widget ~w:content_w
        ~h:(card_html_height ~wrapped) ~size:14
        ~line_h:(Lazy.force card_text_line_skip)
        ~fg:text_rgb ~bg:card_rgb wrapped in
    Widget.add_connection content
      (Widget.connect_main content content
         (fun _ _ _ -> handle_highlight_click h)
         Trigger.buttons_down);
    (match Lazy.force hand_cursor with
     | Some c -> Widget.set_cursor content (Some c)
     | None -> ());
    Layout.tower ~sep:2 ~margins:3
      ~background:(Layout.opaque_bg card_rgb) [
        header;
        Layout.resident ~w:content_w content;
      ]
  end

(** 构建右侧笔记栏：标题/页码 + 可滚动笔记列表 + 添加输入框 *)
let build_notes_panel () : Bogue.Layout.t =
  let open Bogue in
  let theme_mode = current_theme_mode () in
  let theme = Styles.get_theme theme_mode in
  let is_dark = theme_mode = `Dark in
  let is_paper = theme_mode = `Paper in
  let is_derived =
    theme_mode = `Custom || theme_mode = `Ocean || theme_mode = `Forest
  in
  let (sr, sg, sb) = theme.Styles.sidebar_bg in
  let (tr, tg, tb) = theme.Styles.text_color in
  let accent_rgb = theme.Styles.accent_color in
  let text_rgb = (tr, tg, tb) in
  let muted_rgb =
    if is_dark then (160, 160, 160)
    else if is_paper then (120, 105, 85)
    else if is_derived then rgb_mix text_rgb theme.Styles.sidebar_bg 0.45
    else (120, 120, 120)
  in
  let line_rgb =
    if is_dark then (54, 54, 54)
    else if is_paper then (205, 192, 168)
    else if is_derived then rgb_mix text_rgb theme.Styles.sidebar_bg 0.2
    else (215, 215, 215)
  in
  let w = max 120 !notes_width_ref in
  let h = max 240 !notes_panel_height in
  let book_id = current_book_id () in
  let all_notes = !all_notes_ref in
  let all_highlights = !all_highlights_ref in
  let filter = !notes_filter_ref in
  let notes =
    List.filter (fun (n : Db.note) ->
      match filter with
      | Notes_filter_all -> true
      | Notes_filter_highlights -> false
      | Notes_filter_notes -> not (note_is_region n)
      | Notes_filter_regions -> note_is_region n
    ) all_notes
  in
  let highlights =
    match filter with
    | Notes_filter_all | Notes_filter_highlights -> all_highlights
    | Notes_filter_notes | Notes_filter_regions -> []
  in
  let sel = selection_range () in
  let title =
    Widget.label ~size:16 ~align:Draw.Min ~fg:(Draw.opaque text_rgb)
      (Locale.tr "notes.title") in
  let subtitle =
    if book_id = "" then
      Widget.label ~size:11 ~align:Draw.Min ~fg:(Draw.opaque muted_rgb)
        (Locale.tr "notes.no_book")
    else
      let count =
        try Printf.sprintf
              (Scanf.format_from_string (Locale.tr "notes.count") "%d")
              (List.length all_notes)
        with _ -> string_of_int (List.length all_notes)
      in
      let highlight_count =
        if all_highlights = [] then ""
        else
          try
            " · " ^ Printf.sprintf
              (Scanf.format_from_string (Locale.tr "highlight.count") "%d")
              (List.length all_highlights)
          with _ -> " · " ^ string_of_int (List.length all_highlights)
      in
      Widget.label ~size:11 ~align:Draw.Min ~fg:(Draw.opaque accent_rgb)
        (count ^ highlight_count)
  in
  let header = Layout.tower ~sep:1 ~hmargin:8 ~vmargin:6 ~align:Draw.Min [
      Layout.resident ~w:(w - 16) title;
      Layout.resident ~w:(w - 16) subtitle;
    ] in
  let separator =
    Layout.resident ~w ~h:1
      (Widget.box ~w ~h:1
         ~style:(Style.of_bg (Style.opaque_bg line_rgb)) ())
  in
  (* 筛选按钮：全部 / 高亮 / 普通笔记 / 区域批注 *)
  let panel_bg = (sr, sg, sb) in
  let active_bg = rgb_mix accent_rgb panel_bg 0.22 in
  let hover_bg = rgb_mix accent_rgb panel_bg 0.10 in
  let press_bg = rgb_mix accent_rgb panel_bg 0.30 in
  let make_filter_btn (f : notes_filter) (key : string) =
    let active = filter = f in
    let fg = if active then accent_rgb else muted_rgb in
    let bg = if active then active_bg else panel_bg in
    let lbl = Widget.label ~size:11 ~fg:(Draw.opaque fg) (Locale.tr key) in
    let btn =
      Widget.button ~kind:Button.Trigger
        ~label:(Widget.get_label lbl)
        ~bg_on:(Style.opaque_bg press_bg)
        ~bg_off:(Style.opaque_bg bg)
        ~bg_over:(Some (Style.opaque_bg hover_bg))
        ~border_color:(Draw.opaque line_rgb)
        ~action:(fun _ ->
          if !notes_filter_ref <> f then begin
            notes_filter_ref := f;
            !refresh_notes_ref ()
          end)
        ""
    in
    Layout.resident ~name:("notes_filter_" ^ key) ~h:24 btn
  in
  let filter_row =
    Layout.flat ~name:"notes_filter_row" ~sep:4 ~hmargin:6 ~vmargin:2
      ~align:Draw.Min ~background:(Layout.opaque_bg panel_bg)
      [ make_filter_btn Notes_filter_all "notes.filter_all";
        make_filter_btn Notes_filter_highlights "notes.filter_highlights";
        make_filter_btn Notes_filter_notes "notes.filter_notes";
        make_filter_btn Notes_filter_regions "notes.filter_regions" ]
  in
  let card_w = max 90 (w - 12) in
  (* 笔记/高亮卡片背景使用对应高亮颜色，文字颜色按背景亮度自动取黑/白；
     focused 卡片在同色系上稍微加深/提亮以区分 *)
  let card_colors_for (base : int * int * int) (focused : bool) =
    let dark_bg = rgb_luminance base < 150.0 in
    let bg =
      if focused then
        if dark_bg then rgb_mix base (255, 255, 255) 0.84
        else rgb_mix base (0, 0, 0) 0.88
      else base
    in
    let txt = readable_text_rgb bg in
    let muted = rgb_mix txt bg 0.68 in
    let accent =
      if rgb_luminance bg < 150.0 then (225, 236, 255)
      else rgb_mix accent_rgb bg 0.85
    in
    (bg, txt, muted, accent)
  in
  let highlight_by_id (id : int) : Db.highlight option =
    List.find_opt (fun (h : Db.highlight) -> h.Db.h_id = id) highlights
  in
  let note_base_rgb (n : Db.note) : int * int * int =
    if note_is_region n then note_region_rgb n
    else begin
      let linked =
        match n.Db.n_highlight_id with
        | Some hid -> highlight_by_id hid
        | None ->
            if n.Db.n_char_end_offset > n.Db.n_char_offset then
              List.find_opt (fun (h : Db.highlight) ->
                h.Db.h_chapter_index = n.Db.n_chapter_index
                && h.Db.h_start_offset = n.Db.n_char_offset
                && h.Db.h_end_offset = n.Db.n_char_end_offset
              ) highlights
            else None
      in
      match linked with
      | Some h -> highlight_rgb h
      | None -> current_highlight_rgb ()
    end
  in
  let is_focused_note (n : Db.note) =
    !focused_note_id = Some n.Db.n_id in
  let is_focused_highlight (h : Db.highlight) =
    !focused_highlight_id = Some h.Db.h_id in
  (* 保持原顺序：高亮卡片在前、笔记卡片在后；focused 卡片仅改变底色，
     不再移到列表第一 *)
  let highlight_cards =
    List.map (fun (h : Db.highlight) ->
      let focused = is_focused_highlight h in
      let (bg, txt, _muted, accent) =
        card_colors_for (highlight_rgb h) focused
      in
      (build_highlight_card ~width:card_w ~card_rgb:bg ~text_rgb:txt
         ~accent_rgb:accent h,
       focused)) highlights in
  let note_cards =
    List.map (fun (n : Db.note) ->
      let focused = is_focused_note n in
      let (bg, txt, muted, accent) =
        card_colors_for (note_base_rgb n) focused
      in
      (build_note_card ~width:card_w ~card_rgb:bg ~text_rgb:txt
         ~accent_rgb:accent ~muted_rgb:muted n,
       focused)) notes in
  let tagged_cards = highlight_cards @ note_cards in
  let cards = List.map fst tagged_cards in
  (* 计算 focused 卡片在列表内容中的纵向范围，用于滚动定位 *)
  let focused_card_info =
    let y = ref 6 in
    let info = ref None in
    List.iter (fun (card, focused) ->
      let ch = Layout.height card in
      if focused then info := Some (!y, ch);
      y := !y + ch + 6) tagged_cards;
    !info
  in
  let list_content =
    if book_id = "" then
      Layout.resident
        (Widget.label ~size:12 ~fg:(Draw.opaque muted_rgb)
           (Locale.tr "notes.no_book"))
    else if cards = [] then
      Layout.resident
        (Widget.label ~size:12 ~fg:(Draw.opaque muted_rgb)
           (Locale.tr
              (if filter = Notes_filter_all then "notes.empty"
               else "notes.filter_empty")))
    else
      Layout.tower ~sep:6 ~margins:6 cards
  in
  let selection_row =
    match sel with
    | Some _ ->
        (* Bogue Label 按文字估算的宽度在高 DPI 下可能少 1 个字，这里给足
           整行宽度并左对齐，避免“已选中文字，点右键操作”末尾被裁剪 *)
        Layout.flat ~hmargin:8 ~vmargin:3 ~align:Draw.Min [
            Layout.resident ~w:(max 80 (w - 16)) ~h:18
              (Widget.label ~size:11 ~align:Draw.Min ~fg:(Draw.opaque accent_rgb)
                 (Locale.tr "selection.hint"));
          ]
    | None -> Layout.empty ~name:"selection_empty" ~w ~h:0 ()
  in
  let list_h =
    let used =
      Layout.height header + Layout.height separator
      + Layout.height filter_row + Layout.height selection_row + 2
    in
    max 60 (h - used)
  in
  let clip =
    Layout.make_clip ~w ~h:list_h ~scrollbar:true
      ~on_scroll:(fun vo -> notes_scroll_ref := vo)
      list_content
  in
  (* 重建笔记栏（编辑/保存/删除/主题切换等）时恢复滚动位置；
     点击下划线/新建笔记时滚动到对应卡片，但不改变它在列表中的顺序 *)
  (try
     match Layout.get_rooms clip with
     | _container :: bar :: _ ->
         let content_h = Layout.height list_content in
         let dh = max 0 (content_h - list_h) in
         let base_vo = max (-dh) (min 0 !notes_scroll_ref) in
         let vo =
           if !scroll_to_focused_ref then
             match focused_card_info with
             | Some (cy, ch) ->
                 let top = -base_vo in
                 let bottom = top + list_h in
                 if cy < top then -(max 0 (cy - 6))
                 else if cy + ch > bottom then
                   -(min dh (max 0 (cy + ch - list_h + 6)))
                 else base_vo
             | None -> base_vo
           else base_vo
         in
         let vo = max (-dh) (min 0 vo) in
         notes_scroll_ref := vo;
         if dh > 0 && vo <> 0 then begin
           let slider = Widget.get_slider (Layout.widget bar) in
           Slider.set slider (dh + vo)
         end
     | _ -> ()
   with _ -> ());
  scroll_to_focused_ref := false;
  Layout.tower ~name:"notes_panel" ~sep:0
    ~background:(Layout.opaque_bg (sr, sg, sb)) [
      header;
      separator;
      filter_row;
      selection_row;
      clip;
    ]

(** 重建并替换右侧笔记栏（页码变化、增删笔记、换书、换语言/主题时调用） *)
let refresh_notes_panel () =
  match !notes_room with
  | Some old_panel ->
      let new_panel = build_notes_panel () in
      let _ = Bogue.Layout.replace_room ~by:new_panel old_panel in
      notes_room := Some new_panel;
      (* 替换后新房间按默认尺寸创建，立即按当前窗口重新定位 *)
      !relayout_ref ()
  | None -> ()

let () = refresh_notes_ref := refresh_notes_panel

(* ── 弹窗（帮助 / 关于 / 字体选择）通用管理 ── *)

(* 与 packaging/store-identity.env 中的 STORE_VERSION 保持一致 *)
let app_version = "1.1.2.0"

let modal_popup_ref : Bogue.Layout.t option ref = ref None
let modal_screen_ref : Bogue.Layout.t option ref = ref None
let modal_bounds_ref : (int * int * int * int) option ref = ref None
let modal_poll_ref : Bogue.Timeout.t option ref = ref None
let modal_armed_ref = ref false
let modal_on_close_ref : (unit -> unit) ref = ref (fun () -> ())

let stop_modal_poll () =
  (match !modal_poll_ref with
   | Some t -> Bogue.Timeout.cancel t
   | None -> ());
  modal_poll_ref := None;
  modal_bounds_ref := None;
  modal_armed_ref := false

(** 关闭当前模态弹窗（字体/帮助/关于），并执行打开时注册的清理回调 *)
let close_modal () =
  stop_modal_poll ();
  (match !modal_popup_ref with
   | Some popup ->
       Bogue.Layout.hide ~duration:0 popup;
       modal_popup_ref := None
   | None -> ());
  (match !modal_screen_ref with
   | Some screen ->
       Bogue.Layout.hide ~duration:0 screen;
       modal_screen_ref := None
   | None -> ());
  Input_field.clear_active ();
  let on_close = !modal_on_close_ref in
  modal_on_close_ref := (fun () -> ());
  on_close ()

let rec poll_modal () =
  match !modal_bounds_ref with
  | None -> ()
  | Some (bx, by, bw, bh) ->
      let mask, _ = Tsdl.Sdl.get_mouse_state () in
      let pressed = Int32.logand mask 7l <> 0l in
      if not !modal_armed_ref then begin
        if not pressed then modal_armed_ref := true
      end else if pressed then begin
        let x, y = Bogue.Mouse.pos () in
        if x < bx || x > bx + bw || y < by || y > by + bh then
          close_modal ()
      end;
      if !modal_bounds_ref <> None then
        modal_poll_ref := Some (Bogue.Timeout.add 15 poll_modal)

(** 把弹窗挂到主窗口顶层并居中显示；点击弹窗外部或按 Esc 关闭 *)
let show_modal ?(on_close : unit -> unit = fun () -> ()) (popup : Bogue.Layout.t) : unit =
  match !root_layout_ref with
  | None -> ()
  | Some root ->
      close_selection_menu ();
      close_modal ();
      let dark = theme_uses_dark_colors () in
      let screen_bg =
        Bogue.Draw.set_alpha (if dark then 150 else 95) Bogue.Draw.black
      in
      let screen = Bogue.Popup.attach ~bg:screen_bg ~show:false root popup in
      Bogue.Layout.disable_resize popup;
      Bogue.Layout.show ~duration:0 screen;
      Bogue.Layout.show ~duration:0 popup;
      let rw = Bogue.Layout.width root in
      let rh = Bogue.Layout.height root in
      let pw = Bogue.Layout.width popup in
      let ph = Bogue.Layout.height popup in
      let px = max 8 ((rw - pw) / 2) in
      let py = max 8 ((rh - ph) / 2) in
      Bogue.Layout.setx popup px;
      Bogue.Layout.sety popup py;
      modal_popup_ref := Some popup;
      modal_screen_ref := Some screen;
      modal_on_close_ref := on_close;
      modal_bounds_ref := Some (px, py, pw, ph);
      modal_armed_ref := false;
      modal_poll_ref := Some (Bogue.Timeout.add 15 poll_modal)

type dialog_colors = {
  dc_dark : bool;
  dc_card : int * int * int;
  dc_text : int * int * int;
  dc_muted : int * int * int;
  dc_accent : int * int * int;
  dc_line : int * int * int;
  dc_hover : int * int * int;
  dc_press : int * int * int;
  dc_selected : int * int * int;
  dc_selected_hover : int * int * int;
  dc_btn : int * int * int;
  dc_btn_hover : int * int * int;
  dc_btn_press : int * int * int;
  dc_input_bg : int * int * int;
  dc_input_border : int * int * int;
}

let dialog_colors () : dialog_colors =
  let theme_mode = current_theme_mode () in
  let theme = Styles.get_theme theme_mode in
  let text_rgb = theme.Styles.text_color in
  let accent_rgb = theme.Styles.accent_color in
  match theme_mode with
  | `Dark ->
      { dc_dark = true;
        dc_card = (32, 32, 32); dc_text = text_rgb; dc_muted = (165, 165, 165);
        dc_accent = accent_rgb; dc_line = (68, 68, 68);
        dc_hover = (46, 46, 46); dc_press = (62, 62, 62);
        dc_selected = (38, 68, 98); dc_selected_hover = (48, 82, 116);
        dc_btn = (48, 48, 48); dc_btn_hover = (62, 62, 62);
        dc_btn_press = (76, 76, 76);
        dc_input_bg = (38, 38, 38); dc_input_border = (105, 105, 105) }
  | `Paper ->
      { dc_dark = false;
        dc_card = (250, 244, 230); dc_text = text_rgb; dc_muted = (125, 108, 86);
        dc_accent = accent_rgb; dc_line = (205, 190, 162);
        dc_hover = (242, 233, 214); dc_press = (231, 220, 197);
        dc_selected = (230, 213, 178); dc_selected_hover = (221, 201, 163);
        dc_btn = (238, 227, 205); dc_btn_hover = (229, 216, 190);
        dc_btn_press = (217, 202, 173);
        dc_input_bg = (255, 250, 240); dc_input_border = (175, 155, 125) }
  | `Custom | `Ocean | `Forest ->
      let (sr, sg, sb) = theme.Styles.sidebar_bg in
      let sidebar = (sr, sg, sb) in
      let page = theme.Styles.bg_color in
      let dark_ui = rgb_is_dark (sr, sg, sb) in
      let card = rgb_mix page sidebar 0.72 in
      let line = rgb_mix text_rgb sidebar 0.22 in
      let btn = rgb_shift sidebar (if dark_ui then 14 else -10) in
      let btn_hover = rgb_shift btn (if dark_ui then 12 else -10) in
      let btn_press = rgb_shift btn (if dark_ui then 24 else -22) in
      let hover = rgb_mix accent_rgb page 0.2 in
      let press = rgb_mix accent_rgb page 0.35 in
      let selected = rgb_mix accent_rgb page 0.3 in
      let selected_hover = rgb_mix accent_rgb page 0.42 in
      { dc_dark = dark_ui;
        dc_card = card; dc_text = text_rgb;
        dc_muted = rgb_mix text_rgb sidebar 0.5;
        dc_accent = accent_rgb; dc_line = line;
        dc_hover = hover; dc_press = press;
        dc_selected = selected; dc_selected_hover = selected_hover;
        dc_btn = btn; dc_btn_hover = btn_hover; dc_btn_press = btn_press;
        dc_input_bg = page; dc_input_border = line }
  | `Light ->
      { dc_dark = false;
        dc_card = (252, 252, 252); dc_text = text_rgb; dc_muted = (115, 115, 115);
        dc_accent = accent_rgb; dc_line = (214, 214, 214);
        dc_hover = (238, 238, 238); dc_press = (222, 222, 222);
        dc_selected = (219, 234, 254); dc_selected_hover = (205, 225, 250);
        dc_btn = (238, 238, 238); dc_btn_hover = (225, 225, 225);
        dc_btn_press = (210, 210, 210);
        dc_input_bg = (255, 255, 255); dc_input_border = (165, 165, 165) }

let dialog_card_background (c : dialog_colors) =
  let style =
    Bogue.Style.create
      ~background:(Bogue.Style.Solid (Bogue.Draw.opaque c.dc_card))
      ~border:(Bogue.Style.mk_border
                 (Bogue.Style.mk_line
                    ~color:(Bogue.Draw.opaque c.dc_line) ~width:1 ()))
      ()
  in
  Bogue.Layout.style_bg style

let dialog_separator ~(w : int) ~(color : int * int * int) : Bogue.Layout.t =
  let open Bogue in
  Layout.resident ~w ~h:1
    (Widget.box ~w ~h:1 ~style:(Style.of_bg (Style.opaque_bg color)) ())

let make_dialog_button ~(w : int) ~(h : int) ~(text : string) ~(primary : bool)
    ~(action : unit -> unit) : Bogue.Layout.t =
  let open Bogue in
  let c = dialog_colors () in
  let (bg, hover, press, fg) =
    if primary then
      let (r, g, b) = c.dc_accent in
      let clamp v = max 0 (min 255 v) in
      ((r, g, b), (clamp (r - 18), clamp (g - 18), clamp (b - 18)),
       (clamp (r - 32), clamp (g - 32), clamp (b - 32)), (255, 255, 255))
    else
      (c.dc_btn, c.dc_btn_hover, c.dc_btn_press, c.dc_text)
  in
  let btn =
    Widget.button ~kind:Button.Trigger
      ~label:(Label.create ~size:14 ~align:Draw.Center ~fg:(Draw.opaque fg) text)
      ~bg_off:(Style.opaque_bg bg)
      ~bg_on:(Style.opaque_bg press)
      ~bg_over:(Some (Style.opaque_bg hover))
      ~border_color:(Draw.opaque c.dc_line)
      ~action:(fun _ -> action ())
      text
  in
  Layout.resident ~w ~h btn

(** 把一段文字按像素宽度预折行，每行一个 Label（Bogue Label 只支持单行） *)
let wrapped_label_rooms ~(w : int) ~(size : int) ~(line_h : int)
    ~(fg : int * int * int) (text : string) : Bogue.Layout.t list =
  let open Bogue in
  let max_units = max 16 (w / 8) in
  let wrapped = wrap_cjk ~max_units text in
  let lines =
    String.split_on_char '\n' wrapped |> List.filter (fun l -> l <> "")
  in
  List.map (fun line ->
    Layout.resident ~w ~h:line_h
      (Widget.label ~size ~align:Draw.Min ~fg:(Draw.opaque fg) line)
  ) lines

(** 应用字体：更新阅读区与状态栏字体，保存设置并重排 *)
let apply_font path =
  match !kernel_ref, !db_ref with
  | Some _kernel, Some db ->
      (try
         let new_font = Engine.open_font ~size:!Menubar.font_size_ref path in
         engine_font := Some new_font;
         (match !status_font_ref with
          | Some _ ->
              (try status_font_ref := Some (Engine.open_font ~size:14 path)
               with _ -> ())
          | None -> ());
         Db.save_setting db "font_path" path;
         do_full_layout ();
         render_cur ();
         refresh_statusbar ();
         refresh_toc ();
         !refresh_notes_ref ()
       with e ->
         Printf.eprintf "[font] Failed to apply font %s: %s\n%!"
           path (Printexc.to_string e))
  | _ -> ()

(* ── 字体名称映射与列表构建 ── *)

type font_category = Font_cjk | Font_latin | Font_other

type font_choice = {
  fc_name : string;
  fc_path : string;
  fc_group : int;   (* 0 推荐，1 中文字体，2 常用西文，3 其他系统字体 *)
  fc_search : string;
  fc_rank : int;
}

let font_file_base (path : string) : string =
  let base = Filename.basename path in
  try Filename.chop_extension base with Invalid_argument _ -> base

let norm_font_path (p : string) : string =
  let b = Buffer.create (String.length p) in
  String.iter (fun ch ->
    Buffer.add_char b (if ch = '\\' then '/' else Char.lowercase_ascii ch)) p;
  Buffer.contents b

let contains_sub_ci (haystack : string) (needle : string) : bool =
  let hl = String.length haystack and nl = String.length needle in
  if nl = 0 then true
  else
    let rec loop i =
      if i + nl > hl then false
      else if String.sub haystack i nl = needle then true
      else loop (i + 1)
    in
    loop 0

let font_name_table : (string, string * string * font_category) Hashtbl.t =
  Hashtbl.create 128
let font_rank_table : (string, int) Hashtbl.t = Hashtbl.create 128

let () =
  let add rank (base, zh, en, cat) =
    Hashtbl.replace font_name_table base (zh, en, cat);
    Hashtbl.replace font_rank_table base rank
  in
  let add_all start entries =
    List.iteri (fun i e -> add (start + i) e) entries
  in
  add_all 0 [
    (* 中文字体：常用字体排在前面 *)
    ("msyh", "微软雅黑", "Microsoft YaHei", Font_cjk);
    ("msyhl", "微软雅黑 Light", "Microsoft YaHei Light", Font_cjk);
    ("msyhbd", "微软雅黑 Bold", "Microsoft YaHei Bold", Font_cjk);
    ("simsun", "宋体", "SimSun", Font_cjk);
    ("simsunb", "宋体-ExtB", "SimSun-ExtB", Font_cjk);
    ("simsunextg", "宋体-ExtG", "SimSun-ExtG", Font_cjk);
    ("simhei", "黑体", "SimHei", Font_cjk);
    ("simkai", "楷体", "KaiTi", Font_cjk);
    ("simfang", "仿宋", "FangSong", Font_cjk);
    ("deng", "等线", "DengXian", Font_cjk);
    ("dengl", "等线 Light", "DengXian Light", Font_cjk);
    ("dengb", "等线 Bold", "DengXian Bold", Font_cjk);
    ("simyou", "幼圆", "YouYuan", Font_cjk);
    ("simli", "隶书", "LiSu", Font_cjk);
    ("stxihei", "华文细黑", "STXihei", Font_cjk);
    ("stkaiti", "华文楷体", "STKaiti", Font_cjk);
    ("stsong", "华文宋体", "STSong", Font_cjk);
    ("stfangsong", "华文仿宋", "STFangsong", Font_cjk);
    ("stzhongs", "华文中宋", "STZhongsong", Font_cjk);
    ("sthupo", "华文琥珀", "STHupo", Font_cjk);
    ("stcaiyun", "华文彩云", "STCaiyun", Font_cjk);
    ("stliti", "华文隶书", "STLiti", Font_cjk);
    ("stxingkai", "华文行楷", "STXingkai", Font_cjk);
    ("stxinwei", "华文新魏", "STXinwei", Font_cjk);
    ("fzstk", "方正舒体", "FZShuTi", Font_cjk);
    ("fzytk", "方正姚体", "FZYaoTi", Font_cjk);
    ("msjh", "微软正黑体", "Microsoft JhengHei", Font_cjk);
    ("msjhl", "微软正黑体 Light", "Microsoft JhengHei Light", Font_cjk);
    ("msjhbd", "微软正黑体 Bold", "Microsoft JhengHei Bold", Font_cjk);
    ("mingliu", "细明体", "MingLiU", Font_cjk);
    ("mingliub", "细明体-ExtB", "MingLiU-ExtB", Font_cjk);
    ("msgothic", "MS Gothic", "MS Gothic", Font_cjk);
    ("msmincho", "MS Mincho", "MS Mincho", Font_cjk);
    ("yugothr", "Yu Gothic Regular", "Yu Gothic Regular", Font_cjk);
    ("yugothb", "Yu Gothic Bold", "Yu Gothic Bold", Font_cjk);
    ("yugothl", "Yu Gothic Light", "Yu Gothic Light", Font_cjk);
    ("yugothm", "Yu Gothic Medium", "Yu Gothic Medium", Font_cjk);
    ("yumincho", "Yu Mincho", "Yu Mincho", Font_cjk);
    ("malgun", "Malgun Gothic", "Malgun Gothic", Font_cjk);
    ("malgunbd", "Malgun Gothic Bold", "Malgun Gothic Bold", Font_cjk);
    ("malgunsl", "Malgun Gothic Semilight", "Malgun Gothic Semilight", Font_cjk);
    ("arialuni", "Arial Unicode MS", "Arial Unicode MS", Font_cjk);
  ];
  add_all 0 [
    (* 常用西文字体 *)
    ("arial", "Arial", "Arial", Font_latin);
    ("arialbd", "Arial Bold", "Arial Bold", Font_latin);
    ("ariali", "Arial Italic", "Arial Italic", Font_latin);
    ("arialbi", "Arial Bold Italic", "Arial Bold Italic", Font_latin);
    ("arialn", "Arial Narrow", "Arial Narrow", Font_latin);
    ("times", "Times New Roman", "Times New Roman", Font_latin);
    ("timesbd", "Times New Roman Bold", "Times New Roman Bold", Font_latin);
    ("timesi", "Times New Roman Italic", "Times New Roman Italic", Font_latin);
    ("timesbi", "Times New Roman Bold Italic", "Times New Roman Bold Italic", Font_latin);
    ("calibri", "Calibri", "Calibri", Font_latin);
    ("calibrib", "Calibri Bold", "Calibri Bold", Font_latin);
    ("calibrii", "Calibri Italic", "Calibri Italic", Font_latin);
    ("calibriz", "Calibri Bold Italic", "Calibri Bold Italic", Font_latin);
    ("cambria", "Cambria", "Cambria", Font_latin);
    ("cambriab", "Cambria Bold", "Cambria Bold", Font_latin);
    ("cambriai", "Cambria Italic", "Cambria Italic", Font_latin);
    ("cambriaz", "Cambria Bold Italic", "Cambria Bold Italic", Font_latin);
    ("georgia", "Georgia", "Georgia", Font_latin);
    ("georgiab", "Georgia Bold", "Georgia Bold", Font_latin);
    ("georgiai", "Georgia Italic", "Georgia Italic", Font_latin);
    ("georgiaz", "Georgia Bold Italic", "Georgia Bold Italic", Font_latin);
    ("consola", "Consolas", "Consolas", Font_latin);
    ("consolab", "Consolas Bold", "Consolas Bold", Font_latin);
    ("consolai", "Consolas Italic", "Consolas Italic", Font_latin);
    ("consolaz", "Consolas Bold Italic", "Consolas Bold Italic", Font_latin);
    ("cour", "Courier New", "Courier New", Font_latin);
    ("courbd", "Courier New Bold", "Courier New Bold", Font_latin);
    ("couri", "Courier New Italic", "Courier New Italic", Font_latin);
    ("courbi", "Courier New Bold Italic", "Courier New Bold Italic", Font_latin);
    ("verdana", "Verdana", "Verdana", Font_latin);
    ("verdanab", "Verdana Bold", "Verdana Bold", Font_latin);
    ("verdanai", "Verdana Italic", "Verdana Italic", Font_latin);
    ("verdanaz", "Verdana Bold Italic", "Verdana Bold Italic", Font_latin);
    ("tahoma", "Tahoma", "Tahoma", Font_latin);
    ("tahomabd", "Tahoma Bold", "Tahoma Bold", Font_latin);
    ("segoeui", "Segoe UI", "Segoe UI", Font_latin);
    ("segoeuib", "Segoe UI Bold", "Segoe UI Bold", Font_latin);
    ("segoeuii", "Segoe UI Italic", "Segoe UI Italic", Font_latin);
    ("segoeuiz", "Segoe UI Bold Italic", "Segoe UI Bold Italic", Font_latin);
    ("segoeuil", "Segoe UI Light", "Segoe UI Light", Font_latin);
    ("segoeuisl", "Segoe UI Semilight", "Segoe UI Semilight", Font_latin);
    ("trebuc", "Trebuchet MS", "Trebuchet MS", Font_latin);
    ("trebucbd", "Trebuchet MS Bold", "Trebuchet MS Bold", Font_latin);
    ("trebucit", "Trebuchet MS Italic", "Trebuchet MS Italic", Font_latin);
    ("trebucbi", "Trebuchet MS Bold Italic", "Trebuchet MS Bold Italic", Font_latin);
    ("candara", "Candara", "Candara", Font_latin);
    ("corbel", "Corbel", "Corbel", Font_latin);
    ("constan", "Constantia", "Constantia", Font_latin);
    ("pala", "Palatino Linotype", "Palatino Linotype", Font_latin);
    ("palab", "Palatino Linotype Bold", "Palatino Linotype Bold", Font_latin);
    ("palai", "Palatino Linotype Italic", "Palatino Linotype Italic", Font_latin);
    ("palabi", "Palatino Linotype Bold Italic", "Palatino Linotype Bold Italic", Font_latin);
    ("bookos", "Book Antiqua", "Book Antiqua", Font_latin);
    ("gothic", "Century Gothic", "Century Gothic", Font_latin);
    ("comic", "Comic Sans MS", "Comic Sans MS", Font_latin);
    ("comicbd", "Comic Sans MS Bold", "Comic Sans MS Bold", Font_latin);
    ("gara", "Garamond", "Garamond", Font_latin);
    ("cascadiacode", "Cascadia Code", "Cascadia Code", Font_latin);
    ("cascadiamono", "Cascadia Mono", "Cascadia Mono", Font_latin);
  ]

let font_builtin_display_name (base : string) : (string * string) option =
  match String.lowercase_ascii base with
  | "lxgwwenkai-regular" -> Some ("霞鹜文楷", "LXGW WenKai")
  | _ -> None

(** 当前字体路径对应的友好名称 *)
let font_display_name_for_path (path : string) : string =
  let lang = Locale.get_lang () in
  let base = String.lowercase_ascii (font_file_base path) in
  if norm_font_path path = norm_font_path Engine.default_font_path then begin
    let mapped = Hashtbl.find_opt font_name_table base in
    let default_name = Locale.tr "font.system_default" in
    match mapped with
    | Some (zh, en, _) ->
        let n = match lang with Locale.Zh -> zh | Locale.En -> en in
        if lang = Locale.Zh then default_name ^ "（" ^ n ^ "）"
        else default_name ^ " (" ^ n ^ ")"
    | None -> default_name
  end else
    match font_builtin_display_name (font_file_base path) with
    | Some (zh, en) ->
        let n = match lang with Locale.Zh -> zh | Locale.En -> en in
        let builtin = Locale.tr "font.builtin" in
        if lang = Locale.Zh then n ^ "（" ^ builtin ^ "）"
        else n ^ " (" ^ builtin ^ ")"
    | None ->
        (match Hashtbl.find_opt font_name_table base with
         | Some (zh, en, _) ->
             (match lang with Locale.Zh -> zh | Locale.En -> en)
         | None -> font_file_base path)

let build_font_choices () : font_choice list =
  let lang = Locale.get_lang () in
  let seen = Hashtbl.create 512 in
  let entries = ref [] in
  let add ~(name : string) ~(path : string) ~(group : int) ~(rank : int) =
    if Sys.file_exists path then begin
      let key = norm_font_path path in
      if not (Hashtbl.mem seen key) then begin
        Hashtbl.add seen key ();
        let base = String.lowercase_ascii (font_file_base path) in
        let extra =
          match Hashtbl.find_opt font_name_table base with
          | Some (zh, en, _) ->
              " " ^ String.lowercase_ascii zh ^ " " ^ String.lowercase_ascii en
          | None -> ""
        in
        let search =
          String.lowercase_ascii (base ^ " " ^ name ^ extra)
        in
        entries := { fc_name = name; fc_path = path; fc_group = group;
                     fc_search = search; fc_rank = rank } :: !entries
      end
    end
  in
  (* 推荐：系统默认 *)
  add ~name:(font_display_name_for_path Engine.default_font_path)
    ~path:Engine.default_font_path ~group:0 ~rank:0;
  (* 推荐：数据目录中已复制/安装的内置字体 *)
  let fonts_dir = Filename.concat (Engine.get_data_dir ()) "fonts" in
  if Sys.file_exists fonts_dir && Sys.is_directory fonts_dir then begin
    try
      let files =
        Sys.readdir fonts_dir |> Array.to_list
        |> List.filter (fun f ->
             let lower = String.lowercase_ascii f in
             Filename.check_suffix lower ".ttf"
             || Filename.check_suffix lower ".ttc"
             || Filename.check_suffix lower ".otf")
        |> List.sort String.compare
      in
      List.iteri (fun i f ->
        let path = Filename.concat fonts_dir f in
        let base = font_file_base path in
        match font_builtin_display_name base with
        | Some (zh, en) ->
            let n = match lang with Locale.Zh -> zh | Locale.En -> en in
            let builtin = Locale.tr "font.builtin" in
            let name =
              if lang = Locale.Zh then n ^ "（" ^ builtin ^ "）"
              else n ^ " (" ^ builtin ^ ")"
            in
            add ~name ~path ~group:0 ~rank:(1 + i)
        | None ->
            (* 仅推荐明确支持的内置字体，忽略数据目录中历史残留/其它字体 *)
            ()
      ) files
    with Sys_error _ -> ()
  end;
  (* 系统字体：已映射的按友好名称显示并归入中文/常用西文分组，其余仅用于搜索 *)
  Engine.list_system_fonts () |> List.iter (fun (base, path) ->
    let lower = String.lowercase_ascii base in
    match Hashtbl.find_opt font_name_table lower with
    | Some (zh, en, cat) ->
        let name = match lang with Locale.Zh -> zh | Locale.En -> en in
        let group =
          match cat with
          | Font_cjk -> 1
          | Font_latin -> 2
          | Font_other -> 3
        in
        let rank =
          match Hashtbl.find_opt font_rank_table lower with
          | Some r -> r
          | None -> 1000
        in
        add ~name ~path ~group ~rank
    | None -> add ~name:base ~path ~group:3 ~rank:10000
  );
  List.sort (fun a b ->
    let c = compare a.fc_group b.fc_group in
    if c <> 0 then c
    else
      let c = compare a.fc_rank b.fc_rank in
      if c <> 0 then c else String.compare a.fc_name b.fc_name
  ) !entries

(** 在预览画布上以指定字体渲染一行示例文字 *)
let render_font_preview (canvas : Engine.canvas) ~(path : string) ~(text : string)
    ~(text_rgb : int * int * int) ~(bg_rgb : int * int * int) : unit =
  let (br, bg, bb) = bg_rgb in
  let (tr, tg, tb) = text_rgb in
  Engine.set_canvas_bg canvas br bg bb;
  let font =
    try Engine.open_font ~size:20 path
    with _ -> Engine.open_font ~size:20 Engine.default_font_path
  in
  let max_w = max 60 (canvas.Engine.width - 24) in
  let vp_h = max 24 (canvas.Engine.height - 12) in
  let lines = Engine.layout_text font ~max_width:max_w text in
  let lines =
    match Engine.paginate ~lines ~viewport_height:vp_h with
    | p :: _ -> p.Engine.lines
    | [] -> []
  in
  let page = { Engine.lines; total_height = 0 } in
  Engine.render_page ~x0:12 ~y0:6 canvas font page
    (Tsdl.Sdl.Color.create ~r:tr ~g:tg ~b:tb ~a:255)

(** 显示字体选择弹窗：搜索框 + 实时预览 + 分组字体列表 + 当前字体标记 *)
let show_font_chooser () =
  let open Bogue in
  let c = dialog_colors () in
  let choices = build_font_choices () in
  if choices = [] then
    File.select_file "C:/Windows/Fonts" (fun path -> apply_font path)
  else begin
    let theme_mode =
      match !kernel_ref with
      | Some k -> (Kernel.get_ctx k).Plugin_intf.theme
      | None -> `Light
    in
    let theme = Styles.get_theme theme_mode in
    let preview_bg = theme.Styles.bg_color in
    let preview_fg = theme.Styles.text_color in
    let current_path = reader_font_path () in
    let current_norm = norm_font_path current_path in
    let content_w = 440 in
    let row_w = 420 in
    let preview_h = 62 in
    let list_h = 286 in
    let active = ref true in
    let search_timeout : Timeout.t option ref = ref None in
    let cancel_search () =
      (match !search_timeout with
       | Some t -> Timeout.cancel t
       | None -> ());
      search_timeout := None
    in
    (* 实时预览：鼠标移到字体项上时更新 *)
    let preview_canvas =
      Engine.create_canvas ~width:content_w ~height:preview_h ()
    in
    let update_preview path =
      if !active then
        try
          render_font_preview preview_canvas ~path
            ~text:(Locale.tr "font.preview")
            ~text_rgb:preview_fg ~bg_rgb:preview_bg
        with _ -> ()
    in
    update_preview current_path;
    (* 字体列表项：当前字体用圆点与高亮底色标记，悬停更新预览 *)
    let make_row (e : font_choice) : Layout.t =
      let is_current = norm_font_path e.fc_path = current_norm in
      let display = (if is_current then "● " else "  ") ^ e.fc_name in
      let fg = if is_current then c.dc_accent else c.dc_text in
      let bg_off = if is_current then c.dc_selected else c.dc_card in
      let bg_over =
        if is_current then c.dc_selected_hover else c.dc_hover
      in
      let btn =
        Widget.button ~kind:Button.Trigger
          ~label:(Label.create ~size:14 ~align:Draw.Min
                    ~fg:(Draw.opaque fg) display)
          ~bg_off:(Style.opaque_bg bg_off)
          ~bg_on:(Style.opaque_bg c.dc_press)
          ~bg_over:(Some (Style.opaque_bg bg_over))
          ~border_color:(Draw.opaque c.dc_line)
          ~action:(fun _ ->
            close_modal ();
            apply_font e.fc_path)
          e.fc_name
      in
      Widget.add_connection btn
        (Widget.connect_main btn btn
           (fun _ _ _ -> update_preview e.fc_path)
           [Trigger.mouse_enter]);
      Layout.resident ~w:row_w ~h:28 btn
    in
    let make_section key =
      Layout.resident ~w:row_w ~h:24
        (Widget.label ~size:12 ~align:Draw.Min
           ~fg:(Draw.opaque c.dc_muted) (Locale.tr key))
    in
    let make_spacer h = Layout.empty ~w:row_w ~h () in
    let make_clip (query : string) : Layout.t =
      let q = String.lowercase_ascii (String.trim query) in
      let rows =
        if q <> "" then begin
          let matched =
            List.filter (fun e -> contains_sub_ci e.fc_search q) choices
          in
          if matched = [] then
            [ Layout.resident ~w:row_w ~h:44
                (Widget.label ~size:13 ~align:Draw.Min
                   ~fg:(Draw.opaque c.dc_muted)
                   (Locale.tr "font.no_match")) ]
          else
            make_section "font.group_search" :: List.map make_row matched
        end else begin
          let group_items g key =
            let es = List.filter (fun e -> e.fc_group = g) choices in
            if es = [] then []
            else make_section key :: List.map make_row es
          in
          let rec join = function
            | [] -> []
            | [x] -> x
            | x :: rest -> x @ (make_spacer 4 :: join rest)
          in
          let groups =
            [ group_items 0 "font.group_recommended";
              group_items 1 "font.group_cjk";
              group_items 2 "font.group_latin" ]
            |> List.filter (fun l -> l <> [])
          in
          join groups
        end
      in
      let content = Layout.tower ~name:"font_list" ~sep:2 ~margins:4 rows in
      Layout.make_clip ~w:content_w ~h:list_h ~scrollbar:true content
    in
    let search_changed : (unit -> unit) ref = ref (fun () -> ()) in
    let search_input =
      Input_field.create ~font_size:14 ~width:content_w ~height:30
        ~prompt:(Locale.tr "font.search_placeholder")
        ~bg_rgb:c.dc_input_bg ~fg_rgb:c.dc_text ~prompt_rgb:c.dc_muted
        ~border_rgb:c.dc_input_border ~max_chars:40
        ~on_change:(fun _ -> !search_changed ())
        ""
    in
    let host = Layout.tower ~name:"font_list_host" ~sep:0 ~hmargin:0 ~vmargin:0
        [ make_clip "" ] in
    Layout.disable_resize host;
    let current_clip = ref (List.hd (Layout.get_rooms host)) in
    let refresh_list () =
      if !active then
        try
          let query = Input_field.get_text search_input in
          let new_clip = make_clip query in
          if Layout.replace_room ~by:new_clip !current_clip then
            current_clip := new_clip
        with _ -> ()
    in
    search_changed := (fun () ->
      if !active then begin
        cancel_search ();
        search_timeout := Some (Timeout.add 80 (fun () ->
          search_timeout := None;
          refresh_list ()))
      end);
    let title =
      Layout.resident ~w:content_w ~h:26
        (Widget.label ~size:18 ~align:Draw.Min
           ~fg:(Draw.opaque c.dc_text) (Locale.tr "font.select"))
    in
    let current_label =
      Layout.resident ~w:content_w ~h:18
        (Widget.label ~size:12 ~align:Draw.Min
           ~fg:(Draw.opaque c.dc_muted)
           (Locale.tr "font.current" ^ font_display_name_for_path current_path))
    in
    let search_room =
      match Input_field.layout search_input with
      | Some r -> r
      | None -> Layout.empty ~w:content_w ~h:30 ()
    in
    let preview_room =
      Layout.resident ~w:content_w ~h:preview_h (Engine.widget preview_canvas)
    in
    let cancel_btn =
      make_dialog_button ~w:96 ~h:30 ~text:(Locale.tr "font.cancel")
        ~primary:false ~action:(fun () -> close_modal ())
    in
    let footer =
      Layout.flat ~name:"font_footer" ~sep:0 ~margins:0 [
        Layout.empty ~w:(content_w - 96) ~h:30 ();
        cancel_btn;
      ]
    in
    let popup =
      Layout.tower ~name:"font_popup" ~sep:8 ~hmargin:16 ~vmargin:14
        ~align:Draw.Min ~background:(dialog_card_background c) [
        title;
        current_label;
        dialog_separator ~w:content_w ~color:c.dc_line;
        preview_room;
        search_room;
        host;
        footer;
      ]
    in
    show_modal
      ~on_close:(fun () -> active := false; cancel_search ())
      popup
  end

(* ── 帮助 / 关于弹窗 ── *)

let show_help_dialog () =
  let open Bogue in
  let c = dialog_colors () in
  let content_w = 500 in
  let label_w = content_w - 24 in
  let entries : [ `H of string | `L of string ] list = [
    `H "help.section_read";
    `L "help.line_open";
    `L "help.line_page";
    `L "help.line_sidebar";
    `L "help.line_window";
    `H "help.section_note";
    `L "help.line_select";
    `L "help.line_highlight";
    `L "help.line_note";
    `L "help.line_card";
    `H "help.section_settings";
    `L "help.line_toolbar";
    `L "help.line_font";
    `L "help.line_theme";
    `L "help.line_shortcut";
  ] in
  let items =
    List.concat_map (function
      | `H key ->
          [ Layout.resident ~w:label_w ~h:26
              (Widget.label ~size:15 ~align:Draw.Min
                 ~fg:(Draw.opaque c.dc_accent) (Locale.tr key)) ]
      | `L key ->
          wrapped_label_rooms ~w:label_w ~size:13 ~line_h:21
            ~fg:c.dc_text (Locale.tr key)
    ) entries
  in
  let content = Layout.tower ~name:"help_content" ~sep:2 ~margins:4 items in
  let list_h = 392 in
  let clip = Layout.make_clip ~w:content_w ~h:list_h ~scrollbar:true content in
  let title =
    Layout.resident ~w:content_w ~h:28
      (Widget.label ~size:18 ~align:Draw.Min
         ~fg:(Draw.opaque c.dc_text) (Locale.tr "help.title"))
  in
  let close_btn =
    make_dialog_button ~w:96 ~h:30 ~text:(Locale.tr "help.close")
      ~primary:true ~action:(fun () -> close_modal ())
  in
  let footer =
    Layout.flat ~name:"help_footer" ~sep:0 ~margins:0 [
      Layout.empty ~w:(content_w - 96) ~h:30 ();
      close_btn;
    ]
  in
  let popup =
    Layout.tower ~name:"help_popup" ~sep:10 ~hmargin:20 ~vmargin:16
      ~align:Draw.Min ~background:(dialog_card_background c) [
      title;
      dialog_separator ~w:content_w ~color:c.dc_line;
      clip;
      footer;
    ]
  in
  show_modal popup

let show_about_dialog () =
  let open Bogue in
  let c = dialog_colors () in
  let content_w = 480 in
  let label_w = content_w - 24 in
  let title =
    Layout.resident ~w:label_w ~h:34
      (Widget.label ~size:22 ~align:Draw.Min
         ~fg:(Draw.opaque c.dc_accent) "Learning A Book")
  in
  let version =
    Layout.resident ~w:label_w ~h:20
      (Widget.label ~size:13 ~align:Draw.Min
         ~fg:(Draw.opaque c.dc_muted)
         (Locale.tr "about.version_label" ^ "  " ^ app_version))
  in
  let tagline =
    wrapped_label_rooms ~w:label_w ~size:14 ~line_h:22
      ~fg:c.dc_text (Locale.tr "about.tagline")
  in
  let desc =
    wrapped_label_rooms ~w:label_w ~size:13 ~line_h:21
      ~fg:c.dc_text (Locale.tr "about.desc")
  in
  let tech =
    wrapped_label_rooms ~w:label_w ~size:12 ~line_h:19
      ~fg:c.dc_muted (Locale.tr "about.tech")
  in
  let font_note =
    wrapped_label_rooms ~w:label_w ~size:12 ~line_h:19
      ~fg:c.dc_muted (Locale.tr "about.font")
  in
  let close_btn =
    make_dialog_button ~w:96 ~h:30 ~text:(Locale.tr "about.close")
      ~primary:true ~action:(fun () -> close_modal ())
  in
  let footer =
    Layout.flat ~name:"about_footer" ~sep:0 ~margins:0 [
      Layout.empty ~w:(label_w - 96) ~h:30 ();
      close_btn;
    ]
  in
  let body =
    Layout.tower ~name:"about_body" ~sep:4 ~margins:0
      (tagline @ [ Layout.empty ~w:label_w ~h:4 () ] @ desc
       @ [ Layout.empty ~w:label_w ~h:4 () ] @ tech @ font_note)
  in
  let popup =
    Layout.tower ~name:"about_popup" ~sep:10 ~hmargin:24 ~vmargin:20
      ~align:Draw.Min ~background:(dialog_card_background c) [
      title;
      version;
      dialog_separator ~w:label_w ~color:c.dc_line;
      body;
      footer;
    ]
  in
  show_modal popup

(** 课堂模式尚未实现，点击模式菜单中的「课堂」时弹出提示 *)
let show_classroom_pending_dialog () =
  let open Bogue in
  let c = dialog_colors () in
  let w = 320 in
  let title =
    Layout.resident ~w ~h:28
      (Widget.label ~size:18 ~align:Draw.Center
         ~fg:(Draw.opaque c.dc_text) (Locale.tr "classroom.title"))
  in
  let msg =
    Layout.resident ~w ~h:28
      (Widget.label ~size:15 ~align:Draw.Center
         ~fg:(Draw.opaque c.dc_muted) (Locale.tr "classroom.pending"))
  in
  let close_btn =
    make_dialog_button ~w:96 ~h:30 ~text:(Locale.tr "classroom.close")
      ~primary:true ~action:(fun () -> close_modal ())
  in
  let side = (w - 96) / 2 in
  let footer =
    Layout.flat ~name:"classroom_footer" ~sep:0 ~margins:0 [
      Layout.empty ~w:side ~h:30 ();
      close_btn;
      Layout.empty ~w:(w - 96 - side) ~h:30 ();
    ]
  in
  let popup =
    Layout.tower ~name:"classroom_pending_popup" ~sep:10 ~hmargin:20 ~vmargin:18
      ~align:Draw.Center ~background:(dialog_card_background c) [
      title;
      dialog_separator ~w ~color:c.dc_line;
      msg;
      footer;
    ]
  in
  show_modal popup

(** 自定义主题弹窗：编辑页面背景、文字、侧栏/界面背景与强调色（#RRGGBB） *)
type custom_color_target = Custom_bg | Custom_text | Custom_sidebar | Custom_accent

let show_info_dialog (message : string) =
  let open Bogue in
  let c = dialog_colors () in
  let w = 380 in
  let lines =
    wrapped_label_rooms ~w:(w - 20) ~size:13 ~line_h:20
      ~fg:c.dc_text message
  in
  let msg =
    Layout.tower ~name:"info_msg" ~sep:2 ~margins:0
      ~align:Draw.Min
      (if lines = [] then
         [Layout.resident ~w:(w - 20) ~h:20
            (Widget.label ~size:13 ~fg:(Draw.opaque c.dc_text) " ")]
       else lines)
  in
  let close_btn =
    make_dialog_button ~w:96 ~h:30 ~text:(Locale.tr "font.close")
      ~primary:true ~action:(fun () -> close_modal ())
  in
  let footer =
    Layout.flat ~name:"info_footer" ~sep:0 ~margins:0 [
      Layout.empty ~w:(w - 96) ~h:30 ();
      close_btn;
    ]
  in
  let popup =
    Layout.tower ~name:"info_popup" ~sep:10 ~hmargin:20 ~vmargin:16
      ~align:Draw.Center ~background:(dialog_card_background c) [msg; footer]
  in
  show_modal popup

(** ── 在线翻译：设置、加载与结果弹窗 ── *)

let translate_language_label (code : string) : string =
  Translate.language_label code

let translate_preset_targets =
  ["auto"; "zh-CN"; "zh-TW"; "en"; "ja"; "ko"; "fr"; "de"; "es"; "ru"]

let translate_target_options () : (string * string) list =
  List.map (fun code -> (code, translate_language_label code))
    translate_preset_targets

(** 结果弹窗单行目标语言按钮的短标签 *)
let translate_target_short_label (code : string) : string =
  match code with
  | "auto" -> Locale.tr "translate.target_short_auto"
  | "zh-CN" -> Locale.tr "translate.target_short_zh_cn"
  | "zh-TW" -> Locale.tr "translate.target_short_zh_tw"
  | "en" -> "EN"
  | "ja" -> "JA"
  | "ko" -> "KO"
  | "fr" -> "FR"
  | "de" -> "DE"
  | "es" -> "ES"
  | "ru" -> "RU"
  | other -> other

let translate_trim (s : string) : string = String.trim s

let translate_config_error_localized (cfg : Translate.provider_config) : string option =
  match Translate.config_error cfg with
  | None -> None
  | Some err ->
      Some
        (match err with
         | "DeepL API key is not configured" ->
             Locale.tr "translate.error_deepl_key"
         | "OpenAI API key is not configured" ->
             Locale.tr "translate.error_openai_key"
         | "OpenAI-compatible base URL is not configured"
         | "OpenAI-compatible base URL must start with http:// or https://" ->
             Locale.tr "translate.error_openai_base"
         | "OpenAI-compatible model is not configured" ->
             Locale.tr "translate.error_openai_model"
         | other -> other)

type translate_dialog_draft = {
  td_provider : string;
  td_deepl_key : string;
  td_openai_key : string;
  td_openai_base : string;
  td_openai_model : string;
}

(** 目标语言选择面板（类似高亮色盘逻辑）：网格选择常用/内置语言，或输入自定义语言代码，
    点击「应用」生效；取消、Esc 或点击弹窗外不生效。 *)
let show_translate_language_palette ~(current : string) ~(title : string)
    ~(hint : string) ~(on_cancel : unit -> unit)
    ~(on_pick : string -> unit) : unit =
  let open Bogue in
  let c = dialog_colors () in
  let w = 560 in
  let content_w = w - 40 in
  let palette_codes =
    "auto" :: List.map (fun (l : Translate.language_option) -> l.Translate.lo_code)
      Translate.language_registry
  in
  let cols = 4 in
  let gap = 3 in
  let cell_h = 24 in
  let cell_w = (content_w - (cols - 1) * gap) / cols in
  let code_array = Array.of_list palette_codes in
  let total = Array.length code_array in
  let rows = (total + cols - 1) / cols in
  let grid_h = rows * cell_h + max 0 (rows - 1) * gap in
  let resolved = ref false in
  let selected_idx = ref None in
  let find_idx code =
    let norm =
      match Translate.normalize_target_code_input code with
      | Some x -> x
      | None -> code
    in
    let rec loop i =
      if i >= total then None
      else if code_array.(i) = norm then Some i
      else loop (i + 1)
    in
    loop 0
  in
  selected_idx := find_idx current;
  let update_grid_selection : (unit -> unit) ref = ref (fun () -> ()) in
  let finish code =
    resolved := true;
    Input_field.clear_active ();
    close_modal ();
    on_pick code
  in
  let error_label =
    Widget.label ~size:12 ~align:Draw.Min
      ~fg:(Draw.opaque (if rgb_is_dark c.dc_card then (255, 140, 130)
                         else (190, 60, 50))) ""
  in
  let clear_error () =
    Widget.set_text error_label "";
    Widget.update error_label
  in
  let preview_label =
    Widget.label ~size:12 ~align:Draw.Min ~fg:(Draw.opaque c.dc_accent) ""
  in
  let set_preview code =
    let text =
      match Translate.normalize_target_code_input code with
      | Some norm ->
          Locale.tr "translate.palette_current"
          ^ translate_language_label norm ^ " (" ^ norm ^ ")"
      | None -> Locale.tr "translate.palette_current" ^ code
    in
    Widget.set_text preview_label text;
    Widget.update preview_label
  in
  let input_ref : Input_field.t option ref = ref None in
  let submit () =
    match !input_ref with
    | None -> ()
    | Some inp ->
        (match Translate.normalize_target_code_input
                 (Input_field.get_text inp) with
         | Some code ->
             clear_error ();
             finish code
         | None ->
             Widget.set_text error_label
               (Locale.tr "translate.palette_error");
             Widget.update error_label)
  in
  let initial_input =
    match !selected_idx with
    | Some i -> code_array.(i)
    | None -> current
  in
  set_preview initial_input;
  let input_label_w = 100 in
  let input_w = content_w - input_label_w - 8 in
  let input =
    Input_field.create ~font_size:13 ~width:input_w ~height:30
      ~prompt:(Locale.tr "translate.palette_prompt") ~max_chars:24
      ~bg_rgb:c.dc_input_bg ~fg_rgb:c.dc_text ~prompt_rgb:c.dc_muted
      ~border_rgb:c.dc_input_border
      ~on_change:(fun i ->
        match Translate.normalize_target_code_input
                (Input_field.get_text i) with
        | Some code ->
            clear_error ();
            set_preview code;
            selected_idx := find_idx code;
            !update_grid_selection ()
        | None -> ())
      initial_input
  in
  input_ref := Some input;
  let input_widget = Input_field.widget input in
  Widget.add_connection input_widget
    (Widget.connect_main input_widget input_widget
       (fun _ _ ev ->
         if Trigger.event_kind ev = `Key_down then begin
           let key = Tsdl.Sdl.Event.get ev Tsdl.Sdl.Event.keyboard_keycode in
           if key = Tsdl.Sdl.K.return || key = Tsdl.Sdl.K.kp_enter then submit ()
         end)
       [Trigger.key_down]);
  let input_room =
    match Input_field.layout input with
    | Some r -> r
    | None -> Layout.empty ~w:input_w ~h:30 ()
  in
  let input_label =
    Layout.resident ~w:input_label_w ~h:30
      (Widget.label ~size:12 ~align:Draw.Min
         ~fg:(Draw.opaque c.dc_text) (Locale.tr "translate.palette_custom"))
  in
  let custom_row =
    Layout.flat ~name:"translate_palette_custom_row" ~sep:8 ~margins:0 [
      input_label; input_room;
    ]
  in
  let grid_widget =
    Widget.sdl_area ~w:content_w ~h:grid_h
      ~style:(Style.of_bg (Style.opaque_bg c.dc_card)) ()
  in
  let grid_area = Widget.get_sdl_area grid_widget in
  update_grid_selection := (fun () -> Sdl_area.update grid_area);
  let grid_room = Layout.resident ~w:content_w ~h:grid_h grid_widget in
  Sdl_area.clear grid_area;
  Sdl_area.add grid_area ~name:"translate_language_palette" (fun renderer ->
      Array.iteri (fun i code ->
          let col = i mod cols and row = i / cols in
          let x = col * (cell_w + gap) and y = row * (cell_h + gap) in
          let selected = !selected_idx = Some i in
          let (fr, fg, fb) =
            if selected then c.dc_selected else c.dc_card
          in
          let rect =
            Tsdl.Sdl.Rect.create ~x ~y ~w:cell_w ~h:cell_h
          in
          ignore (Tsdl.Sdl.set_render_draw_color renderer fr fg fb 255);
          ignore (Tsdl.Sdl.render_fill_rect renderer (Some rect));
          let (br, bg, bb) =
            if selected then c.dc_accent else c.dc_line
          in
          ignore (Tsdl.Sdl.set_render_draw_color renderer br bg bb 255);
          ignore (Tsdl.Sdl.render_draw_rect renderer (Some rect));
          let label =
            if code = "auto" then
              Locale.tr "translate.target_short_auto"
            else translate_language_label code
          in
          let label =
            let max_chars = 22 in
            let n = String.length label in
            let pos = ref 0 and count = ref 0 in
            while !pos < n && !count < max_chars do
              pos := Engine.utf8_next_pos label !pos;
              incr count
            done;
            if !pos >= n then label else String.sub label 0 !pos ^ "…"
          in
          let (tr, tg, tb) =
            if selected then c.dc_accent else c.dc_text
          in
          draw_fallback_text_line ~x_off:(x + 6) ~y_off:y renderer
            ~size:11 ~line_h:cell_h ~fg:(tr, tg, tb) label
        ) code_array);
  Sdl_area.update grid_area;
  Widget.add_connection grid_widget
    (Widget.connect_main grid_widget grid_widget
       (fun _ _ ev ->
         let kind = Trigger.event_kind ev in
         let button =
           if kind = `Mouse_button_down
           then Tsdl.Sdl.Event.get ev Tsdl.Sdl.Event.mouse_button_button
           else 0
         in
         if kind = `Finger_down || button = 1 then begin
           let mx, my = Mouse.pointer_pos ev in
           let x = mx - Layout.xpos grid_room in
           let y = my - Layout.ypos grid_room in
           let col = x / (cell_w + gap) in
           let row = y / (cell_h + gap) in
           let rx = x - col * (cell_w + gap) in
           let ry = y - row * (cell_h + gap) in
           if col >= 0 && col < cols && row >= 0 && row < rows
              && rx >= 0 && rx < cell_w && ry >= 0 && ry < cell_h
           then begin
             let idx = row * cols + col in
             if idx < total then begin
               let code = code_array.(idx) in
               selected_idx := Some idx;
               clear_error ();
               set_preview code;
               (match !input_ref with
                | Some inp when Input_field.get_text inp <> code ->
                    Input_field.set_text inp code
                | _ -> ());
               Sdl_area.update grid_area
             end
           end
         end)
       Trigger.buttons_down);
  let title_room =
    Layout.resident ~w:content_w ~h:26
      (Widget.label ~size:17 ~align:Draw.Min
         ~fg:(Draw.opaque c.dc_text) title)
  in
  let hint_rooms =
    wrapped_label_rooms ~w:content_w ~size:12 ~line_h:18
      ~fg:c.dc_muted hint
  in
  let preview_room =
    Layout.resident ~w:content_w ~h:20 preview_label
  in
  let error_room =
    Layout.resident ~w:content_w ~h:18 error_label
  in
  let cancel_btn =
    make_dialog_button ~w:88 ~h:30 ~text:(Locale.tr "translate.cancel")
      ~primary:false ~action:(fun () -> close_modal ())
  in
  let apply_btn =
    make_dialog_button ~w:88 ~h:30
      ~text:(Locale.tr "translate.palette_apply") ~primary:true
      ~action:(fun () -> submit ())
  in
  let footer =
    Layout.flat ~name:"translate_palette_footer" ~sep:8 ~margins:0 [
      Layout.empty ~w:(content_w - 88 - 8 - 88) ~h:30 ();
      cancel_btn;
      apply_btn;
    ]
  in
  let popup =
    Layout.tower ~name:"translate_palette_popup" ~sep:8 ~hmargin:20
      ~vmargin:14 ~align:Draw.Min ~background:(dialog_card_background c)
      (title_room :: hint_rooms
       @ [dialog_separator ~w:content_w ~color:c.dc_line;
          grid_room;
          custom_row;
          preview_room;
          error_room;
          footer])
  in
  show_modal ~on_close:(fun () -> if not !resolved then on_cancel ()) popup;
  Sync.push (fun () -> (try Input_field.focus input with _ -> ()))

(** 翻译设置弹窗：选择翻译服务（Google / DeepL / OpenAI 兼容），配置 API Key /
    Base URL / 模型，以及选择目标语言（auto 表示中↔英自动互译） *)
let rec show_translate_settings_dialog ?(draft = None)
    () =
  let open Bogue in
  let c = dialog_colors () in
  let w = 520 in
  let content_w = w - 40 in
  let initial =
    match draft with
    | Some d -> d
    | None ->
        { td_provider = !translate_provider_ref;
          td_deepl_key = !translate_deepl_key_ref;
          td_openai_key = !translate_openai_key_ref;
          td_openai_base = !translate_openai_base_ref;
          td_openai_model = !translate_openai_model_ref }
  in
  let provider_ref = ref (Translate.normalize_provider initial.td_provider) in
  let deepl_key_ref = ref initial.td_deepl_key in
  let openai_key_ref = ref initial.td_openai_key in
  let openai_base_ref = ref initial.td_openai_base in
  let openai_model_ref = ref initial.td_openai_model in
  let deepl_input_ref : Input_field.t option ref = ref None in
  let openai_key_input_ref : Input_field.t option ref = ref None in
  let openai_base_input_ref : Input_field.t option ref = ref None in
  let openai_model_input_ref : Input_field.t option ref = ref None in
  let read_inputs () =
    (match !deepl_input_ref with
     | Some inp -> deepl_key_ref := Input_field.get_text inp
     | None -> ());
    (match !openai_key_input_ref with
     | Some inp -> openai_key_ref := Input_field.get_text inp
     | None -> ());
    (match !openai_base_input_ref with
     | Some inp -> openai_base_ref := Input_field.get_text inp
     | None -> ());
    (match !openai_model_input_ref with
     | Some inp -> openai_model_ref := Input_field.get_text inp
     | None -> ())
  in
  let make_draft provider =
    { td_provider = provider;
      td_deepl_key = !deepl_key_ref;
      td_openai_key = !openai_key_ref;
      td_openai_base = !openai_base_ref;
      td_openai_model = !openai_model_ref }
  in
  let title =
    Layout.resident ~w:content_w ~h:26
      (Widget.label ~size:16 ~align:Draw.Min
         ~fg:(Draw.opaque c.dc_text) (Locale.tr "translate.settings_title"))
  in
  let provider_hint =
    match !provider_ref with
    | "deepl" -> Locale.tr "translate.deepl_hint"
    | "openai" -> Locale.tr "translate.openai_hint"
    | _ -> ""
  in
  let hint_text =
    if provider_hint = "" then Locale.tr "translate.settings_hint"
    else Locale.tr "translate.settings_hint" ^ "\n" ^ provider_hint
  in
  let hint_lines =
    wrapped_label_rooms ~w:content_w ~size:11 ~line_h:17
      ~fg:c.dc_muted hint_text
  in
  let hint =
    Layout.tower ~name:"translate_settings_hint" ~sep:2 ~margins:0
      ~align:Draw.Min hint_lines
  in
  let provider_label =
    Layout.resident ~w:content_w ~h:20
      (Widget.label ~size:12 ~align:Draw.Min
         ~fg:(Draw.opaque c.dc_accent) (Locale.tr "translate.provider_label"))
  in
  let provider_w = (content_w - 8) / 3 in
  let make_provider_button code label =
    let selected = !provider_ref = code in
    let text = (if selected then "● " else "○ ") ^ label in
    let fg = if selected then c.dc_accent else c.dc_text in
    let bg = if selected then c.dc_selected else c.dc_card in
    let lbl =
      Widget.label ~size:12 ~align:Draw.Center ~fg:(Draw.opaque fg) text
    in
    let btn =
      Widget.button ~kind:Button.Trigger
        ~label:(Widget.get_label lbl)
        ~bg_on:(Style.opaque_bg c.dc_btn_press)
        ~bg_off:(Style.opaque_bg bg)
        ~bg_over:(Some (Style.opaque_bg
                          (if selected then c.dc_selected_hover
                           else c.dc_hover)))
        ~border_color:(Draw.opaque c.dc_line)
        ~action:(fun _ ->
          if !provider_ref <> code then begin
            read_inputs ();
            let d = make_draft code in
            close_modal ();
            show_translate_settings_dialog ~draft:(Some d) ()
          end)
        text
    in
    Layout.resident ~w:provider_w ~h:28 btn
  in
  let provider_row =
    Layout.flat ~name:"translate_provider_row" ~sep:4 ~margins:0 [
      make_provider_button "google" (Locale.tr "translate.provider_google");
      make_provider_button "deepl" (Locale.tr "translate.provider_deepl");
      make_provider_button "openai" (Locale.tr "translate.provider_openai");
    ]
  in
  let make_input_row ~(label_text : string) ~(prompt : string)
      ~(initial : string) ~(field : string ref) ~(max_chars : int)
      ~(input_slot : Input_field.t option ref) : Layout.t =
    let label_w = 96 in
    let input_w = content_w - label_w - 8 in
    let label_room =
      Layout.resident ~w:label_w ~h:30
        (Widget.label ~size:12 ~align:Draw.Min
           ~fg:(Draw.opaque c.dc_text) label_text)
    in
    let input =
      Input_field.create ~font_size:13 ~width:input_w ~height:30
        ~prompt ~max_chars
        ~filter:(fun s ->
          not (String.contains s '\n' || String.contains s '\r'))
        ~bg_rgb:c.dc_input_bg ~fg_rgb:c.dc_text ~prompt_rgb:c.dc_muted
        ~border_rgb:c.dc_input_border
        ~on_change:(fun t -> field := Input_field.get_text t)
        ~on_submit:(fun _ -> ()) initial
    in
    input_slot := Some input;
    let input_room =
      match Input_field.layout input with
      | Some r -> r
      | None -> Layout.empty ~w:input_w ~h:30 ()
    in
    Layout.flat ~name:"translate_field_row" ~sep:8 ~margins:0
      [label_room; input_room]
  in
  let field_rows =
    match !provider_ref with
    | "deepl" ->
        [ make_input_row ~label_text:(Locale.tr "translate.deepl_key_label")
            ~prompt:"xxxxxxxx-xxxx-xxxx-xxxx-xxxxxxxxxxxx:fx"
            ~initial:!deepl_key_ref ~field:deepl_key_ref ~max_chars:512
            ~input_slot:deepl_input_ref ]
    | "openai" ->
        [ make_input_row ~label_text:(Locale.tr "translate.openai_base_label")
            ~prompt:"https://api.openai.com/v1"
            ~initial:!openai_base_ref ~field:openai_base_ref ~max_chars:512
            ~input_slot:openai_base_input_ref;
          make_input_row ~label_text:(Locale.tr "translate.openai_model_label")
            ~prompt:"gpt-4o-mini"
            ~initial:!openai_model_ref ~field:openai_model_ref ~max_chars:128
            ~input_slot:openai_model_input_ref;
          make_input_row ~label_text:(Locale.tr "translate.openai_key_label")
            ~prompt:"sk-..."
            ~initial:!openai_key_ref ~field:openai_key_ref ~max_chars:512
            ~input_slot:openai_key_input_ref ]
    | _ -> []
  in
  let fields =
    Layout.tower ~name:"translate_fields" ~sep:4 ~margins:0
      ~align:Draw.Min field_rows
  in
  let target_label =
    Layout.resident ~w:content_w ~h:20
      (Widget.label ~size:12 ~align:Draw.Min
         ~fg:(Draw.opaque c.dc_accent) (Locale.tr "translate.target_label"))
  in
  let target_btn_w = (content_w - 4) / 2 in
  let make_target_option (code, label) =
    let selected = !translate_target_ref = code in
    let text = (if selected then "● " else "○ ") ^ label in
    let fg = if selected then c.dc_accent else c.dc_text in
    let bg = if selected then c.dc_selected else c.dc_card in
    let lbl = Widget.label ~size:12 ~align:Draw.Min ~fg:(Draw.opaque fg) text in
    let btn =
      Widget.button ~kind:Button.Trigger
        ~label:(Widget.get_label lbl)
        ~bg_on:(Style.opaque_bg c.dc_btn_press)
        ~bg_off:(Style.opaque_bg bg)
        ~bg_over:(Some (Style.opaque_bg
                          (if selected then c.dc_selected_hover
                           else c.dc_hover)))
        ~border_color:(Draw.opaque c.dc_line)
        ~action:(fun _ ->
          translate_target_ref := code;
          (match !db_ref with
           | Some db ->
               (try Db.save_setting db "translate_target" code with _ -> ())
           | None -> ());
          read_inputs ();
          let d = make_draft !provider_ref in
          close_modal ();
          show_translate_settings_dialog ~draft:(Some d) ())
        text
    in
    Layout.resident ~w:target_btn_w ~h:28 btn
  in
  let options = translate_target_options () in
  let rec pair_options = function
    | a :: b :: rest -> [a; b] :: pair_options rest
    | [a] -> [[a]]
    | [] -> []
  in
  let target_rows =
    List.map (fun pair ->
      Layout.flat ~name:"translate_target_row" ~sep:4 ~margins:0
        (List.map make_target_option pair)
    ) (pair_options options)
  in
  let target_grid =
    Layout.tower ~name:"translate_target_grid" ~sep:4 ~margins:0
      ~align:Draw.Min target_rows
  in
  let preset_target_selected = List.mem_assoc !translate_target_ref options in
  let custom_target_selected =
    (not preset_target_selected)
    && !translate_target_ref = !translate_custom_target_ref
  in
  let custom_target_label =
    let base = Locale.tr "translate.custom_target" in
    (if custom_target_selected then "● " else "○ ")
    ^ base ^ "：" ^ translate_language_label !translate_custom_target_ref
  in
  let custom_click_pending = ref false in
  let custom_click_last = ref 0.0 in
  let custom_click_gen = ref 0 in
  let custom_click_timeout : Timeout.t option ref = ref None in
  let cancel_custom_click () =
    incr custom_click_gen;
    (match !custom_click_timeout with
     | Some t -> Timeout.cancel t; custom_click_timeout := None
     | None -> ());
    custom_click_pending := false
  in
  let custom_draft () =
    read_inputs ();
    make_draft !provider_ref
  in
  let select_custom_target () =
    let d = custom_draft () in
    let code = !translate_custom_target_ref in
    translate_target_ref := code;
    (match !db_ref with
     | Some db ->
         (try Db.save_setting db "translate_target" code with _ -> ())
     | None -> ());
    close_modal ();
    show_translate_settings_dialog ~draft:(Some d) ()
  in
  let open_custom_palette () =
    let d = custom_draft () in
    close_modal ();
    show_translate_language_palette ~current:!translate_custom_target_ref
      ~title:(Locale.tr "translate.palette_title")
      ~hint:(Locale.tr "translate.palette_hint")
      ~on_cancel:(fun () ->
        show_translate_settings_dialog ~draft:(Some d) ())
      ~on_pick:(fun code ->
        translate_target_ref := code;
        translate_custom_target_ref := code;
        (match !db_ref with
         | Some db ->
             (try
                Db.save_setting db "translate_target" code;
                Db.save_setting db "translate_custom_target" code
              with _ -> ())
         | None -> ());
        show_translate_settings_dialog ~draft:(Some d) ())
  in
  let on_custom_click () =
    let now = Unix.gettimeofday () in
    if !custom_click_pending && now -. !custom_click_last <= 0.35 then begin
      cancel_custom_click ();
      open_custom_palette ()
    end else begin
      cancel_custom_click ();
      custom_click_last := now;
      custom_click_pending := true;
      let gen = !custom_click_gen in
      custom_click_timeout :=
        Some (Timeout.add 360 (fun () ->
          if gen = !custom_click_gen && !custom_click_pending then begin
            custom_click_pending := false;
            custom_click_timeout := None;
            select_custom_target ()
          end))
    end
  in
  let custom_target_btn =
    let fg =
      if custom_target_selected then c.dc_accent else c.dc_text
    in
    let bg =
      if custom_target_selected then c.dc_selected else c.dc_card
    in
    let lbl =
      Widget.label ~size:12 ~align:Draw.Center ~fg:(Draw.opaque fg)
        custom_target_label
    in
    let btn =
      Widget.button ~kind:Button.Trigger
        ~label:(Widget.get_label lbl)
        ~bg_on:(Style.opaque_bg c.dc_btn_press)
        ~bg_off:(Style.opaque_bg bg)
        ~bg_over:(Some (Style.opaque_bg
                          (if custom_target_selected
                           then c.dc_selected_hover else c.dc_hover)))
        ~border_color:(Draw.opaque
                         (if custom_target_selected then c.dc_accent
                          else c.dc_line))
        ~action:(fun _ -> on_custom_click ())
        custom_target_label
    in
    Layout.resident ~w:content_w ~h:28 btn
  in
  let error_label =
    Widget.label ~size:12 ~align:Draw.Min
      ~fg:(Draw.opaque
             (if rgb_is_dark c.dc_card then (255, 140, 130)
              else (190, 60, 50)))
      ""
  in
  let error_room = Layout.resident ~w:content_w ~h:18 error_label in
  let cancel_btn =
    make_dialog_button ~w:88 ~h:30 ~text:(Locale.tr "translate.cancel")
      ~primary:false ~action:(fun () -> close_modal ())
  in
  let save_btn =
    make_dialog_button ~w:88 ~h:30 ~text:(Locale.tr "translate.save")
      ~primary:true
      ~action:(fun () ->
        read_inputs ();
        let p = !provider_ref in
        let d_key = translate_trim !deepl_key_ref in
        let o_key = translate_trim !openai_key_ref in
        let o_base = translate_trim !openai_base_ref in
        let o_model = translate_trim !openai_model_ref in
        let valid_url s =
          String.length s >= 7
          && (String.sub s 0 7 = "http://"
              || (String.length s >= 8 && String.sub s 0 8 = "https://"))
        in
        let err =
          match p with
          | "deepl" ->
              if d_key = "" then Some (Locale.tr "translate.error_deepl_key")
              else None
          | "openai" ->
              if o_key = "" then Some (Locale.tr "translate.error_openai_key")
              else if not (valid_url o_base) then
                Some (Locale.tr "translate.error_openai_base")
              else if o_model = "" then
                Some (Locale.tr "translate.error_openai_model")
              else None
          | _ -> None
        in
        match err with
        | Some msg ->
            Widget.set_text error_label msg;
            Widget.update error_label
        | None ->
            translate_provider_ref := p;
            translate_deepl_key_ref := d_key;
            translate_openai_key_ref := o_key;
            translate_openai_base_ref :=
              (if o_base = "" then Translate.default_config.base_url else o_base);
            translate_openai_model_ref :=
              (if o_model = "" then Translate.default_config.model else o_model);
            (match !db_ref with
             | Some db ->
                 (try
                    Db.save_setting db "translate_provider"
                      !translate_provider_ref;
                    Db.save_setting db "translate_deepl_key"
                      !translate_deepl_key_ref;
                    Db.save_setting db "translate_openai_key"
                      !translate_openai_key_ref;
                    Db.save_setting db "translate_openai_base"
                      !translate_openai_base_ref;
                    Db.save_setting db "translate_openai_model"
                      !translate_openai_model_ref
                  with _ -> ())
             | None -> ());
            close_modal ())
  in
  let footer =
    Layout.flat ~name:"translate_settings_footer" ~sep:8 ~margins:0 [
      Layout.empty ~w:(max 0 (content_w - 88 - 8 - 88)) ~h:30 ();
      cancel_btn;
      save_btn;
    ]
  in
  let popup =
    Layout.tower ~name:"translate_settings_popup" ~sep:6 ~hmargin:20 ~vmargin:14
      ~align:Draw.Min ~background:(dialog_card_background c)
      ([title;
        dialog_separator ~w:content_w ~color:c.dc_line;
        hint;
        provider_label;
        provider_row]
       @ (if field_rows = [] then [] else [fields])
       @ [target_label;
          target_grid;
          custom_target_btn;
          error_room;
          footer])
  in
  show_modal ~on_close:(fun () -> cancel_custom_click ()) popup

let show_translation_loading_dialog ~(on_close : unit -> unit) () =
  let open Bogue in
  let c = dialog_colors () in
  let w = 340 in
  let content_w = w - 36 in
  let title =
    Layout.resident ~w:content_w ~h:24
      (Widget.label ~size:16 ~align:Draw.Min
         ~fg:(Draw.opaque c.dc_text) (Locale.tr "translate.loading"))
  in
  let msg_lines =
    wrapped_label_rooms ~w:content_w ~size:12 ~line_h:19
      ~fg:c.dc_muted (Locale.tr "translate.loading_hint")
  in
  let msg =
    Layout.tower ~name:"translate_loading_msg" ~sep:2 ~margins:0
      ~align:Draw.Min msg_lines
  in
  let popup =
    Layout.tower ~name:"translate_loading_popup" ~sep:8 ~hmargin:18 ~vmargin:14
      ~align:Draw.Min ~background:(dialog_card_background c) [
      title;
      dialog_separator ~w:content_w ~color:c.dc_line;
      msg;
    ]
  in
  show_modal ~on_close popup

let show_translation_error_dialog (msg : string) =
  let msg =
    if msg = "DeepL does not support the selected target language" then
      Locale.tr "translate.error_deepl_lang"
    else msg
  in
  show_info_dialog (Locale.tr "translate.failed" ^ "\n" ^ msg)

(** 把译文保存为与选区锚定的笔记；已有同范围笔记时追加译文 *)
let save_translation_note ~(range : int * int * int)
    ~(highlight : Db.highlight option) (translated : string) : bool =
  match !db_ref with
  | Some db when current_book_id () <> "" ->
      let ch, s, e = range in
      let highlight_id =
        Option.map (fun (h : Db.highlight) -> h.Db.h_id) highlight
      in
      let existing = find_note_for_range ?highlight_id ch s e in
      let ok = ref false in
      (match existing with
       | Some (n : Db.note) ->
           let old = String.trim n.Db.n_content in
           let content =
             if old = "" then translated
             else if old = translated then old
             else old ^ "\n\n" ^ translated
           in
           (try
              Db.update_note db n.Db.n_id content;
              ok := true
            with _ -> ());
           if !ok then begin
             Hashtbl.remove collapsed_note_ids n.Db.n_id;
             focused_note_id := Some n.Db.n_id;
             focused_highlight_id := None;
             scroll_to_focused_ref := true
           end
       | None ->
           (try
              let nid =
                Db.add_note ~chapter_index:ch ~char_offset:s
                  ~char_end_offset:e db (current_book_id ())
                  (current_page_1 ()) highlight_id translated
              in
              if nid >= 0 then begin
                ok := true;
                Hashtbl.remove collapsed_note_ids nid;
                focused_note_id := Some nid;
                focused_highlight_id := None;
                scroll_to_focused_ref := true
              end
            with _ -> ()));
      if !ok then begin
        !ensure_notes_visible_ref ();
        refresh_page_notes ();
        render_underlines_only ();
        !refresh_notes_ref ()
      end;
      !ok
  | _ -> false

(** 记录一次成功的翻译到翻译历史（仅保留最近 200 条） *)
let record_translation_history (r : Translate.translation) : unit =
  match !db_ref with
  | Some db ->
      let book_id = try current_book_id () with _ -> "" in
      (try
         ignore
           (Db.add_translation_history db ~book_id
              ~source_text:r.Translate.source_text
              ~translated_text:r.Translate.translated_text
              ~detected_lang:r.Translate.detected_lang
              ~target_lang:r.Translate.target_lang
              ~provider:r.Translate.provider ())
       with _ -> ())
  | None -> ()

type translate_result_view =
  | Translate_done of Translate.translation
  | Translate_pending of {
      pv_source : string;
      pv_detected : string;
      pv_provider : string;
      pv_truncated : bool;
      pv_keep_h : int;
      pv_request_gen : int;
    }

(** 翻译结果弹窗：显示原文/译文与翻译服务，可直接点击目标语言按钮重新翻译；
    重新翻译时留在当前弹窗内，把译文清为 "..." 进度并在结果返回后原位更新 *)
let rec show_translation_result_dialog ~(on_save : string -> bool)
    ~(target_pref : string) (view : translate_result_view) =
  let open Bogue in
  let c = dialog_colors () in
  let w = 520 in
  let content_w = w - 40 in
  let (source_text, detected_lang, provider_name, truncated_flag) =
    match view with
    | Translate_done r ->
        (r.Translate.source_text, r.Translate.detected_lang,
         r.Translate.provider, r.Translate.truncated)
    | Translate_pending p ->
        (p.pv_source, p.pv_detected, p.pv_provider, p.pv_truncated)
  in
  let target_lang_code =
    match view with
    | Translate_done r -> r.Translate.target_lang
    | Translate_pending _ -> target_pref
  in
  let title =
    Layout.resident ~w:content_w ~h:26
      (Widget.label ~size:18 ~align:Draw.Min
         ~fg:(Draw.opaque c.dc_text) (Locale.tr "translate.title"))
  in
  let subtitle_text =
    let s =
      Printf.sprintf "%s → %s  ·  %s"
        (translate_language_label detected_lang)
        (translate_language_label target_lang_code)
        provider_name
    in
    if String.length s > 120 then String.sub s 0 120 else s
  in
  let subtitle =
    Layout.resident ~w:content_w ~h:18
      (Widget.label ~size:11 ~align:Draw.Min
         ~fg:(Draw.opaque c.dc_muted) subtitle_text)
  in
  let heading key =
    Layout.resident ~w:content_w ~h:20
      (Widget.label ~size:12 ~align:Draw.Min
         ~fg:(Draw.opaque c.dc_accent) (Locale.tr key))
  in
  let source_lines =
    wrapped_fallback_label_rooms ~w:content_w ~size:12 ~line_h:19
      ~fg:c.dc_muted ~bg:c.dc_card source_text
  in
  let pending_dots_label =
    match view with
    | Translate_done _ -> None
    | Translate_pending _ ->
        Some
          (Widget.label ~size:14 ~align:Draw.Min
             ~fg:(Draw.opaque c.dc_text) ".")
  in
  let result_lines =
    match view with
    | Translate_done r ->
        wrapped_fallback_label_rooms ~w:content_w ~size:14 ~line_h:22
          ~fg:c.dc_text ~bg:c.dc_card r.Translate.translated_text
    | Translate_pending _ ->
        (match pending_dots_label with
         | Some lbl -> [Layout.resident ~w:content_w ~h:22 lbl]
         | None -> [])
  in
  let trunc_note =
    if truncated_flag then
      let fmt =
        try Scanf.format_from_string (Locale.tr "translate.truncated") "%d"
        with _ -> "Only the first %d characters were translated."
      in
      wrapped_label_rooms ~w:content_w ~size:11 ~line_h:17
        ~fg:c.dc_muted (Printf.sprintf fmt Translate.max_chars)
    else []
  in
  let items =
    [heading "translate.source_label"]
    @ source_lines
    @ [heading "translate.result_label"]
    @ result_lines
    @ trunc_note
  in
  let total_h =
    List.fold_left (fun acc l -> acc + Layout.height l + 4) 0 items
  in
  let clip_h =
    match view with
    | Translate_done _ -> max 60 (min 280 total_h)
    | Translate_pending p -> max 60 (min 280 p.pv_keep_h)
  in
  let content =
    Layout.tower ~name:"translate_result_content" ~sep:4 ~margins:2
      ~align:Draw.Min items
  in
  let clip =
    Layout.make_clip ~w:content_w ~h:clip_h ~scrollbar:(total_h > clip_h)
      content
  in
  Layout.set_background clip (Some (Layout.opaque_bg c.dc_card));
  let retranslate_label =
    Layout.resident ~w:content_w ~h:18
      (Widget.label ~size:11 ~align:Draw.Min
         ~fg:(Draw.opaque c.dc_muted) (Locale.tr "translate.retranslate_label"))
  in
  let retranslate_to ?(update_custom = false) (new_target : string) =
    translate_target_ref := new_target;
    if update_custom then translate_custom_target_ref := new_target;
    let cfg = current_translate_config () in
    match translate_config_error_localized cfg with
    | Some msg -> show_info_dialog msg
    | None ->
        (match !db_ref with
         | Some db ->
             (try
                Db.save_setting db "translate_target" new_target;
                if update_custom then
                  Db.save_setting db "translate_custom_target" new_target
              with _ -> ())
         | None -> ());
        incr translate_request_gen;
        let gen = !translate_request_gen in
        translate_result_stash_ref := None;
        let pending_view =
          Translate_pending {
            pv_source = source_text;
            pv_detected = detected_lang;
            pv_provider = provider_name;
            pv_truncated = truncated_flag;
            pv_keep_h = clip_h;
            pv_request_gen = gen;
          }
        in
        show_translation_result_dialog ~on_save ~target_pref:new_target
          pending_view;
        ignore (Thread.create (fun () ->
          let result =
            try
              Translate.translate ~config:cfg ~target_pref:new_target
                ~text:source_text
            with exn -> Error (Printexc.to_string exn)
          in
          (try
             Sync.push (fun () ->
               if gen = !translate_request_gen then
                 match result with
                 | Ok r ->
                     let r =
                       { r with Translate.truncated = truncated_flag }
                     in
                     record_translation_history r;
                     if !translate_result_active_ref then
                       show_translation_result_dialog ~on_save
                         ~target_pref:new_target (Translate_done r)
                     else
                       translate_result_stash_ref :=
                         Some (gen, new_target, r)
                 | Error msg -> show_translation_error_dialog msg)
           with _ -> ())) ())
  in
  let options = translate_target_options () in
  let preset_codes = List.map fst options in
  let custom_target_selected = not (List.mem target_pref preset_codes) in
  let count = List.length options in
  let sep = 4 in
  let target_btn_w = (content_w - (count - 1) * sep) / count in
  let make_target_button (code, _label) =
    let selected = target_pref = code in
    let text = translate_target_short_label code in
    let fg = if selected then c.dc_accent else c.dc_text in
    let bg = if selected then c.dc_selected else c.dc_btn in
    let lbl = Widget.label ~size:11 ~align:Draw.Center ~fg:(Draw.opaque fg) text in
    let btn =
      Widget.button ~kind:Button.Trigger
        ~label:(Widget.get_label lbl)
        ~bg_on:(Style.opaque_bg c.dc_btn_press)
        ~bg_off:(Style.opaque_bg bg)
        ~bg_over:(Some (Style.opaque_bg
                          (if selected then c.dc_selected_hover
                           else c.dc_btn_hover)))
        ~border_color:(Draw.opaque (if selected then c.dc_accent else c.dc_line))
        ~action:(fun _ ->
          if code <> target_pref then retranslate_to code)
        text
    in
    Layout.resident ~w:target_btn_w ~h:26 btn
  in
  let target_row =
    Layout.flat ~name:"translate_target_selector" ~sep ~hmargin:0 ~vmargin:0
      (List.map make_target_button options)
  in
  let custom_click_pending = ref false in
  let custom_click_last = ref 0.0 in
  let custom_click_gen = ref 0 in
  let custom_click_timeout : Timeout.t option ref = ref None in
  let cancel_custom_click () =
    incr custom_click_gen;
    (match !custom_click_timeout with
     | Some t -> Timeout.cancel t; custom_click_timeout := None
     | None -> ());
    custom_click_pending := false
  in
  let restore_result_view () =
    match view with
    | Translate_done _ ->
        show_translation_result_dialog ~on_save ~target_pref view
    | Translate_pending p ->
        (match !translate_result_stash_ref with
         | Some (g, tp, r) when g = p.pv_request_gen ->
             translate_result_stash_ref := None;
             show_translation_result_dialog ~on_save ~target_pref:tp
               (Translate_done r)
         | _ ->
             show_translation_result_dialog ~on_save ~target_pref view)
  in
  let select_custom_target () =
    let code = !translate_custom_target_ref in
    if code <> target_pref then retranslate_to code
  in
  let open_custom_palette () =
    translate_result_switching_ref := true;
    translate_result_active_ref := false;
    close_modal ();
    translate_result_switching_ref := false;
    show_translate_language_palette ~current:!translate_custom_target_ref
      ~title:(Locale.tr "translate.palette_title")
      ~hint:(Locale.tr "translate.palette_hint")
      ~on_cancel:restore_result_view
      ~on_pick:(fun code ->
        translate_custom_target_ref := code;
        if code <> target_pref then
          retranslate_to ~update_custom:true code
        else begin
          translate_target_ref := code;
          (match !db_ref with
           | Some db ->
               (try
                  Db.save_setting db "translate_target" code;
                  Db.save_setting db "translate_custom_target" code
                with _ -> ())
           | None -> ());
          restore_result_view ()
        end)
  in
  let on_custom_click () =
    let now = Unix.gettimeofday () in
    if !custom_click_pending && now -. !custom_click_last <= 0.35 then begin
      cancel_custom_click ();
      open_custom_palette ()
    end else begin
      cancel_custom_click ();
      custom_click_last := now;
      custom_click_pending := true;
      let gen = !custom_click_gen in
      custom_click_timeout :=
        Some (Timeout.add 360 (fun () ->
          if gen = !custom_click_gen && !custom_click_pending then begin
            custom_click_pending := false;
            custom_click_timeout := None;
            select_custom_target ()
          end))
    end
  in
  let custom_target_text =
    (if custom_target_selected then "● " else "○ ")
    ^ "... " ^ translate_language_label !translate_custom_target_ref
  in
  let custom_target_row =
    let fg = if custom_target_selected then c.dc_accent else c.dc_text in
    let bg = if custom_target_selected then c.dc_selected else c.dc_card in
    let lbl =
      Widget.label ~size:12 ~align:Draw.Center ~fg:(Draw.opaque fg)
        custom_target_text
    in
    let btn =
      Widget.button ~kind:Button.Trigger
        ~label:(Widget.get_label lbl)
        ~bg_on:(Style.opaque_bg c.dc_btn_press)
        ~bg_off:(Style.opaque_bg bg)
        ~bg_over:(Some (Style.opaque_bg
                          (if custom_target_selected
                           then c.dc_selected_hover else c.dc_hover)))
        ~border_color:(Draw.opaque
                         (if custom_target_selected then c.dc_accent
                          else c.dc_line))
        ~action:(fun _ -> on_custom_click ())
        custom_target_text
    in
    Layout.resident ~w:content_w ~h:26 btn
  in
  let translated_text_opt =
    match view with
    | Translate_done r -> Some r.Translate.translated_text
    | Translate_pending _ -> None
  in
  let copy_btn =
    make_dialog_button ~w:92 ~h:30 ~text:(Locale.tr "translate.copy")
      ~primary:false
      ~action:(fun () ->
        match translated_text_opt with
        | Some text ->
            (try ignore (Tsdl.Sdl.set_clipboard_text text) with _ -> ());
            close_modal ()
        | None -> ())
  in
  let save_btn =
    make_dialog_button ~w:104 ~h:30 ~text:(Locale.tr "translate.save_note")
      ~primary:(translated_text_opt <> None)
      ~action:(fun () ->
        match translated_text_opt with
        | Some text ->
            close_modal ();
            let saved = on_save text in
            if not saved then
              show_info_dialog (Locale.tr "translate.save_failed")
        | None -> ())
  in
  let close_btn =
    make_dialog_button ~w:84 ~h:30 ~text:(Locale.tr "translate.close")
      ~primary:false ~action:(fun () -> close_modal ())
  in
  let buttons_w = 92 + 104 + 84 + 16 in
  let footer =
    Layout.flat ~name:"translate_result_footer" ~sep:8 ~margins:0 [
      Layout.empty ~w:(max 0 (content_w - buttons_w)) ~h:30 ();
      copy_btn;
      save_btn;
      close_btn;
    ]
  in
  let popup =
    Layout.tower ~name:"translate_result_popup" ~sep:9 ~hmargin:20 ~vmargin:14
      ~align:Draw.Min ~background:(dialog_card_background c) [
      title;
      subtitle;
      dialog_separator ~w:content_w ~color:c.dc_line;
      clip;
      retranslate_label;
      target_row;
      custom_target_row;
      footer;
    ]
  in
  let dots_timeout : Timeout.t option ref = ref None in
  let dots_gen = ref 0 in
  let stop_dots () =
    incr dots_gen;
    (match !dots_timeout with
     | Some t -> Timeout.cancel t; dots_timeout := None
     | None -> ())
  in
  let start_dots () =
    match pending_dots_label with
    | None -> ()
    | Some lbl ->
        stop_dots ();
        let gen = !dots_gen in
        let count = ref 1 in
        let rec tick () =
          if gen = !dots_gen then begin
            Widget.set_text lbl (String.make !count '.');
            Widget.update lbl;
            count := if !count >= 3 then 1 else !count + 1;
            dots_timeout :=
              Some (Timeout.add 420 (fun () ->
                dots_timeout := None;
                tick ()))
          end
        in
        tick ()
  in
  let handle_close () =
    cancel_custom_click ();
    stop_dots ();
    if not !translate_result_switching_ref then begin
      translate_result_active_ref := false;
      incr translate_request_gen;
      translate_result_stash_ref := None
    end
  in
  translate_result_switching_ref := true;
  show_modal ~on_close:handle_close popup;
  translate_result_switching_ref := false;
  translate_result_active_ref := true;
  start_dots ()

let translate_single_line (s : string) : string =
  let b = Buffer.create (String.length s) in
  String.iter (fun ch ->
    match ch with
    | '\n' | '\r' | '\t' -> Buffer.add_char b ' '
    | _ -> Buffer.add_char b ch) s;
  String.trim (Buffer.contents b)

let translate_truncate_text (s : string) (max_chars : int) : string =
  let n = String.length s in
  let pos = ref 0 and count = ref 0 in
  while !pos < n && !count < max_chars do
    pos := Engine.utf8_next_pos s !pos;
    incr count
  done;
  if !pos >= n then s else String.sub s 0 !pos ^ "…"

(** 把历史中的译文保存为当前页普通笔记（不带选区锚点） *)
let save_history_as_plain_note (h : Db.translation_history) : bool =
  match !db_ref with
  | Some db when current_book_id () <> "" ->
      (try
         let nid =
           Db.add_note db (current_book_id ()) (current_page_1 ()) None
             h.Db.th_translated_text
         in
         if nid >= 0 then begin
           Hashtbl.remove collapsed_note_ids nid;
           focused_note_id := Some nid;
           focused_highlight_id := None;
           scroll_to_focused_ref := true;
           !ensure_notes_visible_ref ();
           refresh_page_notes ();
           render_underlines_only ();
           !refresh_notes_ref ();
           true
         end else false
       with _ -> false)
  | _ -> false

(** 翻译历史列表与详情弹窗 *)
let rec show_translate_history_dialog () =
  let entries =
    match !db_ref with
    | Some db -> (try Db.get_translation_history db ~limit:100 () with _ -> [])
    | None -> []
  in
  if entries = [] then
    show_info_dialog (Locale.tr "translate.history_empty")
  else begin
    let open Bogue in
    let c = dialog_colors () in
    let w = 560 in
    let content_w = w - 40 in
    let title =
      Layout.resident ~w:content_w ~h:26
        (Widget.label ~size:18 ~align:Draw.Min
           ~fg:(Draw.opaque c.dc_text) (Locale.tr "translate.history_title"))
    in
    let row_text (h : Db.translation_history) =
      let time =
        let t = String.trim h.Db.th_created_at in
        if String.length t >= 16 then String.sub t 0 16 else t
      in
      let pair =
        Printf.sprintf "%s → %s"
          (translate_language_label h.Db.th_detected_lang)
          (translate_language_label h.Db.th_target_lang)
      in
      let summary =
        Printf.sprintf "%s  [%s]  %s  →  %s"
          time pair
          (translate_single_line h.Db.th_source_text)
          (translate_single_line h.Db.th_translated_text)
      in
      translate_truncate_text summary 82
    in
    let make_entry (h : Db.translation_history) =
      let text = row_text h in
      let lbl =
        make_fallback_label ~size:12 ~align:Draw.Min
          ~fg:(Draw.opaque c.dc_text) text
      in
      let btn =
        Widget.button ~kind:Button.Trigger
          ~label:(Widget.get_label lbl)
          ~bg_on:(Style.opaque_bg c.dc_btn_press)
          ~bg_off:(Style.opaque_bg c.dc_card)
          ~bg_over:(Some (Style.opaque_bg c.dc_hover))
          ~border_color:(Draw.opaque c.dc_line)
          ~action:(fun _ ->
            close_modal ();
            show_translation_history_detail h)
          text
      in
      let row_btn = Layout.resident ~w:(content_w - 40) ~h:30 btn in
      let del_lbl =
        Widget.label ~size:12 ~align:Draw.Center
          ~fg:(Draw.opaque c.dc_text) "×"
      in
      let del_btn =
        Widget.button ~kind:Button.Trigger
          ~label:(Widget.get_label del_lbl)
          ~bg_on:(Style.opaque_bg c.dc_btn_press)
          ~bg_off:(Style.opaque_bg c.dc_btn)
          ~bg_over:(Some (Style.opaque_bg c.dc_btn_hover))
          ~border_color:(Draw.opaque c.dc_line)
          ~action:(fun _ ->
            (match !db_ref with
             | Some db ->
                 (try Db.delete_translation_history db h.Db.th_id with _ -> ())
             | None -> ());
            close_modal ();
            show_translate_history_dialog ())
          "×"
      in
      Layout.flat ~name:"translate_history_row" ~sep:4 ~margins:0
        [row_btn; Layout.resident ~w:32 ~h:30 del_btn]
    in
    let rows = List.map make_entry entries in
    let content =
      Layout.tower ~name:"translate_history_list" ~sep:4 ~margins:2 rows
    in
    let total_h = List.length rows * 34 + 4 in
    let clip_h = max 60 (min 320 total_h) in
    let clip =
      Layout.make_clip ~w:content_w ~h:clip_h ~scrollbar:(total_h > clip_h)
        content
    in
    Layout.set_background clip (Some (Layout.opaque_bg c.dc_card));
    let clear_btn =
      make_dialog_button ~w:108 ~h:30 ~text:(Locale.tr "translate.history_clear")
        ~primary:false
        ~action:(fun () ->
          (match !db_ref with
           | Some db -> (try Db.clear_translation_history db with _ -> ())
           | None -> ());
          close_modal ();
          show_info_dialog (Locale.tr "translate.history_cleared"))
    in
    let close_btn =
      make_dialog_button ~w:84 ~h:30 ~text:(Locale.tr "translate.close")
        ~primary:true ~action:(fun () -> close_modal ())
    in
    let footer =
      Layout.flat ~name:"translate_history_footer" ~sep:8 ~margins:0 [
        clear_btn;
        Layout.empty ~w:(max 0 (content_w - 108 - 8 - 84)) ~h:30 ();
        close_btn;
      ]
    in
    let popup =
      Layout.tower ~name:"translate_history_popup" ~sep:8 ~hmargin:20 ~vmargin:14
        ~align:Draw.Min ~background:(dialog_card_background c) [
        title;
        dialog_separator ~w:content_w ~color:c.dc_line;
        clip;
        footer;
      ]
    in
    show_modal popup
  end

and show_translation_history_detail (h : Db.translation_history) =
  let open Bogue in
  let c = dialog_colors () in
  let w = 560 in
  let content_w = w - 40 in
  let title =
    Layout.resident ~w:content_w ~h:26
      (Widget.label ~size:18 ~align:Draw.Min
         ~fg:(Draw.opaque c.dc_text)
         (Locale.tr "translate.history_detail_title"))
  in
  let subtitle_text =
    let s =
      Printf.sprintf "%s  ·  %s → %s  ·  %s"
        (String.trim h.Db.th_created_at)
        (translate_language_label h.Db.th_detected_lang)
        (translate_language_label h.Db.th_target_lang)
        h.Db.th_provider
    in
    translate_truncate_text s 76
  in
  let subtitle =
    Layout.resident ~w:content_w ~h:18
      (Widget.label ~size:11 ~align:Draw.Min
         ~fg:(Draw.opaque c.dc_muted) subtitle_text)
  in
  let heading key =
    Layout.resident ~w:content_w ~h:20
      (Widget.label ~size:12 ~align:Draw.Min
         ~fg:(Draw.opaque c.dc_accent) (Locale.tr key))
  in
  let source_lines =
    wrapped_fallback_label_rooms ~w:content_w ~size:12 ~line_h:19
      ~fg:c.dc_muted ~bg:c.dc_card h.Db.th_source_text
  in
  let result_lines =
    wrapped_fallback_label_rooms ~w:content_w ~size:14 ~line_h:22
      ~fg:c.dc_text ~bg:c.dc_card h.Db.th_translated_text
  in
  let items =
    [heading "translate.source_label"] @ source_lines
    @ [heading "translate.result_label"] @ result_lines
  in
  let total_h =
    List.fold_left (fun acc l -> acc + Layout.height l + 4) 0 items
  in
  let clip_h = max 60 (min 300 total_h) in
  let content =
    Layout.tower ~name:"translate_history_detail_content" ~sep:4 ~margins:2
      ~align:Draw.Min items
  in
  let clip =
    Layout.make_clip ~w:content_w ~h:clip_h ~scrollbar:(total_h > clip_h)
      content
  in
  Layout.set_background clip (Some (Layout.opaque_bg c.dc_card));
  let copy_btn =
    make_dialog_button ~w:92 ~h:30 ~text:(Locale.tr "translate.copy")
      ~primary:false
      ~action:(fun () ->
        (try ignore (Tsdl.Sdl.set_clipboard_text h.Db.th_translated_text)
         with _ -> ());
        close_modal ())
  in
  let save_btn =
    make_dialog_button ~w:104 ~h:30 ~text:(Locale.tr "translate.history_save_note")
      ~primary:true
      ~action:(fun () ->
        if save_history_as_plain_note h then begin
          close_modal ();
          show_info_dialog (Locale.tr "translate.history_saved_note")
        end else
          show_info_dialog (Locale.tr "translate.history_save_failed"))
  in
  let delete_btn =
    make_dialog_button ~w:76 ~h:30 ~text:(Locale.tr "translate.history_delete")
      ~primary:false
      ~action:(fun () ->
        (match !db_ref with
         | Some db ->
             (try Db.delete_translation_history db h.Db.th_id with _ -> ())
         | None -> ());
        close_modal ();
        show_translate_history_dialog ())
  in
  let close_btn =
    make_dialog_button ~w:84 ~h:30 ~text:(Locale.tr "translate.close")
      ~primary:false ~action:(fun () -> close_modal ())
  in
  let buttons_w = 92 + 104 + 76 + 84 + 24 in
  let footer =
    Layout.flat ~name:"translate_history_detail_footer" ~sep:8 ~margins:0 [
      Layout.empty ~w:(max 0 (content_w - buttons_w)) ~h:30 ();
      copy_btn;
      save_btn;
      delete_btn;
      close_btn;
    ]
  in
  let popup =
    Layout.tower ~name:"translate_history_detail_popup" ~sep:8 ~hmargin:20
      ~vmargin:14 ~align:Draw.Min ~background:(dialog_card_background c) [
      title;
      subtitle;
      dialog_separator ~w:content_w ~color:c.dc_line;
      clip;
      footer;
    ]
  in
  show_modal popup

(** 通用在线翻译入口：显示加载弹窗，后台线程请求，完成后显示结果；
    on_save 决定「保存为笔记」如何落库（文本选区笔记或固定页区域笔记） *)
let start_translation_text_impl ~(target_override : string option)
    ~(text : string) ~(on_save : string -> bool) =
  if String.trim text = "" then
    show_info_dialog (Locale.tr "translate.empty")
  else begin
    let target_pref =
      match target_override with
      | Some t ->
          translate_target_ref := t;
          (match !db_ref with
           | Some db ->
               (try Db.save_setting db "translate_target" t with _ -> ())
           | None -> ());
          t
      | None -> !translate_target_ref
    in
    let cfg = current_translate_config () in
    match translate_config_error_localized cfg with
    | Some msg -> show_info_dialog msg
    | None ->
        incr translate_request_gen;
        let gen = !translate_request_gen in
        show_translation_loading_dialog
          ~on_close:(fun () ->
            if gen = !translate_request_gen then incr translate_request_gen)
          ();
        ignore (Thread.create (fun () ->
          let result =
            try Translate.translate ~config:cfg ~target_pref ~text
            with exn -> Error (Printexc.to_string exn)
          in
          (try
             Bogue.Sync.push (fun () ->
               if gen = !translate_request_gen then
                 match result with
                 | Ok r ->
                     record_translation_history r;
                     show_translation_result_dialog ~on_save ~target_pref
                       (Translate_done r)
                 | Error msg -> show_translation_error_dialog msg)
           with _ -> ())) ())
  end

let start_translation_text ~(text : string) ~(on_save : string -> bool) =
  start_translation_text_impl ~target_override:None ~text ~on_save

(** 右键「翻译」入口：选区文字 -> 译文可保存为选区笔记 *)
let start_translation (ch, s, e) =
  let text = selected_text ch s e in
  let range = (ch, s, e) in
  let highlight = find_highlight_for_range ch s e in
  start_translation_text ~text
    ~on_save:(fun translated ->
      save_translation_note ~range ~highlight translated)

let () = start_translation_ref := start_translation


(** ── 固定版式区域框选批注：区域笔记创建、区域文本翻译与操作弹窗 ── *)

let normalize_region (x0, y0, x1, y1) =
  let cl v = max 0.0 (min 1.0 v) in
  (cl (min x0 x1), cl (min y0 y1), cl (max x0 x1), cl (max y0 y1))

let fixed_region_text_request (page_idx : int) (x0 : float) (y0 : float)
    (x1 : float) (y1 : float) : string =
  match !kernel_ref with
  | Some kernel ->
      let req =
        Printf.sprintf "get_fixed_region_text:%d:%.6f:%.6f:%.6f:%.6f"
          (page_idx + 1) x0 y0 x1 y1
      in
      (match Kernel.request kernel "Reader" req with
       | Some s -> String.trim s
       | None -> "")
  | None -> ""

let create_blank_region_note ~page_idx ~x0 ~y0 ~x1 ~y1 ~color : bool =
  let x0, y0, x1, y1 = normalize_region (x0, y0, x1, y1) in
  match !db_ref with
  | Some db when current_book_id () <> "" ->
      if x1 -. x0 < 0.005 || y1 -. y0 < 0.005 then false
      else
        (try
           let nid =
             Db.add_region_note db (current_book_id ()) (page_idx + 1)
               page_idx x0 y0 x1 y1 color ""
           in
           if nid < 0 then false
           else begin
             reset_selection ();
             Hashtbl.remove collapsed_note_ids nid;
             refresh_page_notes ();
             editing_note_id := Some nid;
             new_note_editing_id := Some nid;
             note_edit_draft := None;
             focused_note_id := Some nid;
             focused_highlight_id := None;
             scroll_to_focused_ref := true;
             !ensure_notes_visible_ref ();
             render_underlines_only ();
             !refresh_notes_ref ();
             true
           end
         with _ -> false)
  | _ -> false

let save_region_translation_note ~page_idx ~x0 ~y0 ~x1 ~y1 ~color
    ~(existing_id : int option) (translated : string) : bool =
  let x0, y0, x1, y1 = normalize_region (x0, y0, x1, y1) in
  match !db_ref with
  | Some db when current_book_id () <> "" ->
      let ok = ref false in
      (match existing_id with
       | Some nid ->
           (try
              let existing =
                List.find_opt (fun (n : Db.note) -> n.Db.n_id = nid)
                  !all_notes_ref
              in
              let old_content =
                match existing with
                | Some n -> String.trim n.Db.n_content
                | None -> ""
              in
              let content =
                if old_content = "" then translated
                else if old_content = translated then old_content
                else old_content ^ "\n\n" ^ translated
              in
              Db.update_note db nid content;
              Hashtbl.remove collapsed_note_ids nid;
              focused_note_id := Some nid;
              focused_highlight_id := None;
              scroll_to_focused_ref := true;
              ok := true
            with _ -> ())
       | None ->
           (try
              let nid =
                Db.add_region_note db (current_book_id ()) (page_idx + 1)
                  page_idx x0 y0 x1 y1 color translated
              in
              if nid >= 0 then begin
                Hashtbl.remove collapsed_note_ids nid;
                focused_note_id := Some nid;
                focused_highlight_id := None;
                scroll_to_focused_ref := true;
                ok := true
              end
            with _ -> ()));
      if !ok then begin
        !ensure_notes_visible_ref ();
        refresh_page_notes ();
        render_underlines_only ();
        !refresh_notes_ref ()
      end;
      !ok
  | _ -> false

(** 更新已有区域批注的矩形坐标（拖动移动/缩放边角），刷新页面叠加层与笔记栏 *)
let commit_region_geometry (note_id : int) (x0 : float) (y0 : float)
    (x1 : float) (y1 : float) : unit =
  let x0, y0, x1, y1 = normalize_region (x0, y0, x1, y1) in
  match !db_ref with
  | Some db ->
      (try
         Db.update_note_region db note_id x0 y0 x1 y1;
         refresh_page_notes ();
         render_cur ();
         !refresh_notes_ref ()
       with e ->
         Printf.eprintf "[Region] move/resize failed: %s\n%!"
           (Printexc.to_string e))
  | None -> ()

(** 通用色盘弹窗：10×6 配色网格单击选色，或输入 #RRGGBB 自定义颜色。
    grid_click_applies=true 时点击色块立即应用并关闭（文字高亮）；
    为 false 时点击色块只选中并预览，需点「应用」后才关闭回调（区域批注）。
    高亮颜色与区域批注颜色共用；确认后关闭弹窗并回调 on_pick，
    取消、Esc 或点击弹窗外关闭时回调 on_cancel。 *)
let show_color_palette_dialog
    ~(grid_click_applies : bool)
    ~(initial_hex : string)
    ~(title : string)
    ~(hint : string)
    ~(on_cancel : unit -> unit)
    ~(on_pick : custom:bool -> string -> unit) : unit =
  let open Bogue in
  let c = dialog_colors () in
  let initial_rgb =
    match parse_hex_color initial_hex with
    | Some rgb -> rgb
    | None -> (255, 224, 102)
  in
  let palette_cols = 10 in
  let cell = 26 in
  let gap = 4 in
  let palette_rows = Array.length color_palette / palette_cols in
  let palette_w = palette_cols * cell + (palette_cols - 1) * gap in
  let palette_h = palette_rows * cell + (palette_rows - 1) * gap in
  let content_w = palette_w in
  let input_w = content_w - 70 - 10 - 30 - 10 in
  let resolved = ref false in
  let selected_idx = ref None in
  let (ir, ig, ib) = initial_rgb in
  Array.iteri (fun i (r, g, b) ->
      if r = ir && g = ig && b = ib then selected_idx := Some i
    ) color_palette;
  let selected_custom = ref true in
  let update_grid_selection : (unit -> unit) ref = ref (fun () -> ()) in
  let finish ~(custom : bool) (color : string) =
    resolved := true;
    Input_field.clear_active ();
    close_modal ();
    on_pick ~custom color
  in
  let error_label =
    Widget.label ~size:12 ~align:Draw.Min
      ~fg:(Draw.opaque (if rgb_is_dark c.dc_card then (255, 140, 130)
                         else (190, 60, 50))) ""
  in
  let clear_error () =
    Widget.set_text error_label "";
    Widget.update error_label
  in
  let preview_box =
    Widget.box ~w:30 ~h:30
      ~style:(Style.of_bg (Style.opaque_bg initial_rgb)) ()
  in
  let set_preview rgb =
    Box.set_style (Widget.get_box preview_box)
      (Style.of_bg (Style.opaque_bg rgb));
    Widget.update preview_box
  in
  let input_ref : Input_field.t option ref = ref None in
  let submit () =
    match !input_ref with
    | None -> ()
    | Some inp ->
        (match parse_hex_color (Input_field.get_text inp) with
         | Some rgb ->
             clear_error ();
             finish ~custom:!selected_custom (hex_of_rgb rgb)
         | None ->
             Widget.set_text error_label (Locale.tr "highlight.palette_error");
             Widget.update error_label)
  in
  let input =
    Input_field.create ~font_size:14 ~width:input_w ~height:30
      ~prompt:"#RRGGBB" ~max_chars:7
      ~bg_rgb:c.dc_input_bg ~fg_rgb:c.dc_text ~prompt_rgb:c.dc_muted
      ~border_rgb:c.dc_input_border
      ~on_change:(fun i ->
        match parse_hex_color (Input_field.get_text i) with
        | Some ((rr, gg, bb) as rgb) ->
            set_preview rgb;
            clear_error ();
            selected_custom := true;
            let found = ref None in
            Array.iteri (fun idx (r, g, b) ->
                if r = rr && g = gg && b = bb then found := Some idx
              ) color_palette;
            selected_idx := !found;
            !update_grid_selection ()
        | None -> ())
      initial_hex
  in
  input_ref := Some input;
  let input_widget = Input_field.widget input in
  Widget.add_connection input_widget
    (Widget.connect_main input_widget input_widget
       (fun _ _ ev ->
         if Trigger.event_kind ev = `Key_down then begin
           let key = Tsdl.Sdl.Event.get ev Tsdl.Sdl.Event.keyboard_keycode in
           if key = Tsdl.Sdl.K.return || key = Tsdl.Sdl.K.kp_enter then submit ()
         end)
       [Trigger.key_down]);
  let input_room =
    match Input_field.layout input with
    | Some r -> r
    | None -> Layout.empty ~w:input_w ~h:30 ()
  in
  let grid_widget =
    Widget.sdl_area ~w:palette_w ~h:palette_h
      ~style:(Style.of_bg (Style.opaque_bg c.dc_card)) ()
  in
  let grid_area = Widget.get_sdl_area grid_widget in
  update_grid_selection := (fun () -> Sdl_area.update grid_area);
  let grid_room = Layout.resident ~w:palette_w ~h:palette_h grid_widget in
  let (lr, lg, lb) = c.dc_line in
  let (ar, ag, ab) = c.dc_accent in
  Sdl_area.clear grid_area;
  Sdl_area.add grid_area ~name:"highlight_palette" (fun renderer ->
      Array.iteri (fun i (r, g, b) ->
          let col = i mod palette_cols in
          let row = i / palette_cols in
          let x = col * (cell + gap) in
          let y = row * (cell + gap) in
          let rect = Tsdl.Sdl.Rect.create ~x ~y ~w:cell ~h:cell in
          ignore (Tsdl.Sdl.set_render_draw_color renderer r g b 255);
          ignore (Tsdl.Sdl.render_fill_rect renderer (Some rect));
          ignore (Tsdl.Sdl.set_render_draw_color renderer lr lg lb 255);
          ignore (Tsdl.Sdl.render_draw_rect renderer (Some rect));
          (match !selected_idx with
           | Some sel when sel = i ->
               ignore (Tsdl.Sdl.set_render_draw_color renderer ar ag ab 255);
               ignore (Tsdl.Sdl.render_draw_rect renderer (Some rect));
               let inner =
                 Tsdl.Sdl.Rect.create ~x:(x + 1) ~y:(y + 1)
                   ~w:(cell - 2) ~h:(cell - 2)
               in
               ignore (Tsdl.Sdl.render_draw_rect renderer (Some inner))
           | _ -> ())
        ) color_palette);
  Sdl_area.update grid_area;
  Widget.add_connection grid_widget
    (Widget.connect_main grid_widget grid_widget
       (fun _ _ ev ->
         let kind = Trigger.event_kind ev in
         let button =
           if kind = `Mouse_button_down
           then Tsdl.Sdl.Event.get ev Tsdl.Sdl.Event.mouse_button_button
           else 0
         in
         if kind = `Finger_down || button = 1 then begin
           let mx, my = Mouse.pointer_pos ev in
           let x = mx - Layout.xpos grid_room in
           let y = my - Layout.ypos grid_room in
           let col = x / (cell + gap) in
           let row = y / (cell + gap) in
           let rx = x - col * (cell + gap) in
           let ry = y - row * (cell + gap) in
           if col >= 0 && col < palette_cols
              && row >= 0 && row < palette_rows
              && rx < cell && ry < cell then begin
             let idx = row * palette_cols + col in
             if idx < Array.length color_palette then begin
               let hex = hex_of_rgb color_palette.(idx) in
               if grid_click_applies then
                 finish ~custom:false hex
               else begin
                 selected_idx := Some idx;
                 set_preview color_palette.(idx);
                 clear_error ();
                 (match !input_ref with
                  | Some inp when Input_field.get_text inp <> hex ->
                      Input_field.set_text inp hex
                  | _ -> ());
                 selected_custom := false;
                 Sdl_area.update grid_area
               end
             end
           end
         end)
       Trigger.buttons_down);
  let title_room =
    Layout.resident ~w:content_w ~h:26
      (Widget.label ~size:17 ~align:Draw.Min
         ~fg:(Draw.opaque c.dc_text) title)
  in
  let hint_rooms =
    wrapped_label_rooms ~w:content_w ~size:12 ~line_h:18
      ~fg:c.dc_muted hint
  in
  let hex_label =
    Layout.resident ~w:70 ~h:30
      (Widget.label ~size:13 ~align:Draw.Min
         ~fg:(Draw.opaque c.dc_text)
         (Locale.tr "highlight.palette_custom"))
  in
  let swatch_room = Layout.resident ~w:30 ~h:30 preview_box in
  let hex_row =
    Layout.flat ~name:"highlight_hex_row" ~sep:10 ~margins:0 ~align:Draw.Center
      [hex_label; input_room; swatch_room]
  in
  let cancel_btn =
    make_dialog_button ~w:88 ~h:30
      ~text:(Locale.tr "custom.cancel") ~primary:false
      ~action:(fun () -> close_modal ())
  in
  let apply_btn =
    make_dialog_button ~w:88 ~h:30
      ~text:(Locale.tr "highlight.palette_apply") ~primary:true
      ~action:(fun () -> submit ())
  in
  let footer =
    Layout.flat ~name:"highlight_palette_footer" ~sep:8 ~margins:0 [
      Layout.empty ~w:(content_w - 88 - 8 - 88) ~h:30 ();
      cancel_btn;
      apply_btn;
    ]
  in
  let popup =
    Layout.tower ~name:"highlight_palette_popup" ~sep:8 ~hmargin:16 ~vmargin:12
      ~align:Draw.Min ~background:(dialog_card_background c)
      (title_room :: hint_rooms
       @ [dialog_separator ~w:content_w ~color:c.dc_line;
          grid_room;
          hex_row;
          Layout.resident ~w:content_w ~h:18 error_label;
          footer])
  in
  show_modal
    ~on_close:(fun () -> if not !resolved then on_cancel ())
    popup;
  Sync.push (fun () -> (try Input_field.focus input with _ -> ()))

(** 区域框选操作弹窗：新建区域笔记 / 编辑已有区域笔记 / 翻译区域文本 /
    重新选择颜色（与文字高亮一致的 6 个预设色块 + 末尾「...」自定义色按钮）/ 删除 *)
let rec show_region_action_dialog ~(page_idx : int) ~x0 ~y0 ~x1 ~y1
    ~(color : string) ~(existing : Db.note option) : unit =
  let open Bogue in
  let c = dialog_colors () in
  let x0, y0, x1, y1 = normalize_region (x0, y0, x1, y1) in
  let content_w = 260 in
  let normalize_color s =
    match normalize_highlight_color s with
    | Some v -> v
    | None -> current_highlight_color ()
  in
  let initial_color = normalize_color color in
  let color_ref = ref initial_color in
  let persisted_color_ref = ref initial_color in
  let title =
    Layout.resident ~w:content_w ~h:26
      (Widget.label ~size:16 ~align:Draw.Min
         ~fg:(Draw.opaque c.dc_text) (Locale.tr "region.title"))
  in
  let subtitle =
    Layout.resident ~w:content_w ~h:18
      (Widget.label ~size:11 ~align:Draw.Min
         ~fg:(Draw.opaque c.dc_muted) (note_page_label (page_idx + 1)))
  in
  let update_existing_color (norm : string) =
    match existing with
    | Some n when !persisted_color_ref <> norm ->
        persisted_color_ref := norm;
        (match !db_ref with
         | Some db when current_book_id () <> "" ->
             (try
                Db.update_note_region_color db n.Db.n_id norm;
                refresh_page_notes ();
                render_cur ();
                !refresh_notes_ref ()
              with e ->
                Printf.eprintf "[Region] color update failed: %s\n%!"
                  (Printexc.to_string e))
         | _ -> ())
    | _ -> ()
  in
  let select_region_color (raw : string) =
    let norm = normalize_color raw in
    update_existing_color norm;
    let refreshed =
      match existing with
      | Some n ->
          List.find_opt (fun (x : Db.note) -> x.Db.n_id = n.Db.n_id)
            !all_notes_ref
      | None -> None
    in
    show_region_action_dialog ~page_idx ~x0 ~y0 ~x1 ~y1
      ~color:norm ~existing:refreshed
  in
  let custom_click_pending = ref false in
  let custom_click_last = ref 0.0 in
  let custom_click_gen = ref 0 in
  let custom_click_timeout : Timeout.t option ref = ref None in
  let cancel_custom_click () =
    incr custom_click_gen;
    (match !custom_click_timeout with
     | Some t -> Timeout.cancel t
     | None -> ());
    custom_click_timeout := None;
    custom_click_pending := false
  in
  let open_region_palette () =
    let current = !color_ref in
    close_modal ();
    show_color_palette_dialog ~grid_click_applies:false
      ~initial_hex:(hex_of_rgb (custom_highlight_rgb ()))
      ~title:(Locale.tr "region.palette_title")
      ~hint:(Locale.tr "highlight.palette_hint")
      ~on_cancel:(fun () ->
        show_region_action_dialog ~page_idx ~x0 ~y0 ~x1 ~y1
          ~color:current ~existing)
      ~on_pick:(fun ~custom hex ->
        ignore custom;
        (* 从区域颜色色盘选定颜色后，同步更新自定义色块背景与保存的自定义颜色 *)
        let chosen = remember_custom_highlight_color hex in
        select_region_color chosen)
  in
  let on_custom_click () =
    let now = Unix.gettimeofday () in
    if !custom_click_pending && now -. !custom_click_last <= 0.35 then begin
      cancel_custom_click ();
      open_region_palette ()
    end else begin
      cancel_custom_click ();
      custom_click_last := now;
      custom_click_pending := true;
      let gen = !custom_click_gen in
      custom_click_timeout :=
        Some (Timeout.add 360 (fun () ->
          if gen = !custom_click_gen && !custom_click_pending then begin
            custom_click_pending := false;
            custom_click_timeout := None;
            select_region_color (custom_highlight_color ())
          end))
    end
  in
  let make_swatch (hex : string) =
    let rgb =
      match parse_hex_color hex with
      | Some rgb -> rgb
      | None -> (255, 224, 102)
    in
    let selected = normalize_color hex = !color_ref in
    let border_line =
      Style.mk_line
        ~color:(Draw.opaque
                  (if selected then c.dc_accent else (110, 110, 110)))
        ~width:(if selected then 2 else 1) ()
    in
    let style =
      Style.create
        ~background:(Style.Solid (Draw.opaque rgb))
        ~border:(Style.mk_border border_line) ()
    in
    let box = Widget.box ~w:22 ~h:22 ~style () in
    Widget.on_click ~click:(fun _ -> select_region_color hex) box;
    Layout.resident ~w:22 ~h:22 box
  in
  let custom_btn =
    let custom_rgb = custom_highlight_rgb () in
    let (hover, press, border, fg) = palette_button_palette custom_rgb in
    let label =
      Label.create ~size:12 ~align:Draw.Center ~fg:(Draw.opaque fg) "..."
    in
    let btn =
      Widget.button ~kind:Button.Trigger ~label
        ~bg_off:(Style.opaque_bg custom_rgb)
        ~bg_on:(Style.opaque_bg press)
        ~bg_over:(Some (Style.opaque_bg hover))
        ~border_color:(Draw.opaque border)
        ~action:(fun _ -> on_custom_click ())
        "..."
    in
    Layout.resident ~w:22 ~h:22 btn
  in
  let color_row =
    Layout.flat ~name:"region_color_row" ~sep:4 ~hmargin:4 ~vmargin:2
      ~align:Draw.Center
      (List.map make_swatch highlight_palette @ [custom_btn])
  in
  let translate_action () =
    let chosen_color = !color_ref in
    close_modal ();
    let text = fixed_region_text_request page_idx x0 y0 x1 y1 in
    if String.trim text = "" then
      show_info_dialog (Locale.tr "region.no_text")
    else
      let existing_id =
        Option.map (fun (n : Db.note) -> n.Db.n_id) existing
      in
      start_translation_text ~text
        ~on_save:(fun translated ->
          save_region_translation_note ~page_idx ~x0 ~y0 ~x1 ~y1
            ~color:chosen_color ~existing_id translated)
  in
  let main_btn =
    match existing with
    | Some n ->
        make_dialog_button ~w:content_w ~h:32
          ~text:(Locale.tr "region.edit_note") ~primary:true
          ~action:(fun () ->
            close_modal ();
            let nid = n.Db.n_id in
            Hashtbl.remove collapsed_note_ids nid;
            editing_note_id := Some nid;
            new_note_editing_id := None;
            note_edit_draft := None;
            focused_note_id := Some nid;
            focused_highlight_id := None;
            scroll_to_focused_ref := true;
            !ensure_notes_visible_ref ();
            !refresh_notes_ref ())
    | None ->
        make_dialog_button ~w:content_w ~h:32
          ~text:(Locale.tr "region.add_note") ~primary:true
          ~action:(fun () ->
            let chosen_color = !color_ref in
            close_modal ();
            if not (create_blank_region_note ~page_idx ~x0 ~y0 ~x1 ~y1
                      ~color:chosen_color) then
              show_info_dialog (Locale.tr "region.add_failed"))
  in
  let translate_btn =
    make_dialog_button ~w:content_w ~h:32
      ~text:(Locale.tr "region.translate") ~primary:false
      ~action:translate_action
  in
  let delete_btns =
    match existing with
    | Some n ->
        [ make_dialog_button ~w:content_w ~h:32
            ~text:(Locale.tr "region.delete") ~primary:false
            ~action:(fun () ->
              close_modal ();
              delete_note_by_id n.Db.n_id) ]
    | None -> []
  in
  let cancel_btn =
    make_dialog_button ~w:content_w ~h:32
      ~text:(Locale.tr "region.cancel") ~primary:false
      ~action:(fun () -> close_modal ())
  in
  let popup =
    Layout.tower ~name:"region_action_popup" ~sep:6 ~hmargin:18 ~vmargin:14
      ~align:Draw.Center ~background:(dialog_card_background c)
      ([ title; subtitle;
         dialog_separator ~w:content_w ~color:c.dc_line;
         color_row;
         dialog_separator ~w:content_w ~color:c.dc_line;
         main_btn; translate_btn ]
       @ delete_btns @ [ cancel_btn ])
  in
  show_modal ~on_close:(fun () -> cancel_custom_click ()) popup

(** ── 图形标注的增删改与操作弹窗 ── *)

let create_drawing_annotation ~(page_idx : int) ~(kind : drawing_kind)
    ~(color : int * int * int) ~(width : float) : int option =
  match !db_ref with
  | Some db when current_book_id () <> "" ->
      (try
         let id =
           Db.add_annotation db (current_book_id ()) page_idx
             (drawing_kind_name kind) (hex_of_rgb color) width
             (drawing_kind_to_data kind)
         in
         refresh_annotations ();
         selected_drawing_id_ref := Some id;
         render_cur ();
         Some id
       with e ->
         Printf.eprintf "[Drawing] create failed: %s\n%!"
           (Printexc.to_string e);
         None)
  | _ -> None

let commit_drawing_geometry (annotation_id : int) (kind : drawing_kind) : unit =
  match !db_ref with
  | Some db ->
      (try
         Db.update_annotation_data db annotation_id (drawing_kind_to_data kind);
         refresh_annotations ();
         render_cur ()
       with e ->
         Printf.eprintf "[Drawing] update failed: %s\n%!"
           (Printexc.to_string e))
  | None -> ()

let update_drawing_color (annotation_id : int) (rgb : int * int * int) : unit =
  match !db_ref with
  | Some db ->
      (try
         Db.update_annotation_color db annotation_id (hex_of_rgb rgb);
         refresh_annotations ();
         render_cur ()
       with e ->
         Printf.eprintf "[Drawing] recolor failed: %s\n%!"
           (Printexc.to_string e))
  | None -> ()

let delete_drawing_annotation (annotation_id : int) : unit =
  match !db_ref with
  | Some db ->
      (try
         Db.delete_annotation db annotation_id;
         if !selected_drawing_id_ref = Some annotation_id then
           selected_drawing_id_ref := None;
         if !drawing_drag_id_ref = Some annotation_id then begin
           drawing_drag_id_ref := None;
           drawing_draft_ref := None
         end;
         refresh_annotations ();
         render_cur ()
       with e ->
         Printf.eprintf "[Drawing] delete failed: %s\n%!"
           (Printexc.to_string e))
  | None -> ()

let drawing_kind_label (kind : drawing_kind) : string =
  match kind with
  | Dk_ink _ -> Locale.tr "toolbar.pdf_ink"
  | Dk_arrow _ -> Locale.tr "toolbar.pdf_arrow"
  | Dk_rect _ -> Locale.tr "toolbar.pdf_rect"
  | Dk_stamp _ -> Locale.tr "toolbar.pdf_stamp"

let rec show_drawing_action_dialog (d : drawing_info) : unit =
  match d.di_id with
  | None -> ()
  | Some annotation_id ->
      let open Bogue in
      let c = dialog_colors () in
      let content_w = 240 in
      let title =
        Layout.resident ~w:content_w ~h:26
          (Widget.label ~size:16 ~align:Draw.Min
             ~fg:(Draw.opaque c.dc_text) (Locale.tr "drawing.title"))
      in
      let subtitle =
        Layout.resident ~w:content_w ~h:18
          (Widget.label ~size:11 ~align:Draw.Min
             ~fg:(Draw.opaque c.dc_muted)
             (drawing_kind_label d.di_kind))
      in
      let color_label =
        Layout.resident ~w:content_w ~h:20
          (Widget.label ~size:12 ~align:Draw.Min
             ~fg:(Draw.opaque c.dc_accent) (Locale.tr "drawing.color"))
      in
      let make_swatch (hex : string) =
        let rgb =
          match parse_hex_color hex with
          | Some rgb -> rgb
          | None -> default_drawing_color
        in
        let selected = d.di_color = rgb in
        let border_line =
          Style.mk_line
            ~color:(Draw.opaque
                      (if selected then c.dc_accent else (110, 110, 110)))
            ~width:(if selected then 2 else 1) ()
        in
        let style =
          Style.create
            ~background:(Style.Solid (Draw.opaque rgb))
            ~border:(Style.mk_border border_line) ()
        in
        let box = Widget.box ~w:22 ~h:22 ~style () in
        Widget.on_click ~click:(fun _ ->
            update_drawing_color annotation_id rgb;
            show_drawing_action_dialog { d with di_color = rgb }) box;
        Layout.resident ~w:22 ~h:22 box
      in
      let color_row =
        Layout.flat ~name:"drawing_color_row" ~sep:4 ~hmargin:4 ~vmargin:2
          ~align:Draw.Center (List.map make_swatch highlight_palette)
      in
      let delete_btn =
        make_dialog_button ~w:content_w ~h:32
          ~text:(Locale.tr "drawing.delete") ~primary:false
          ~action:(fun () ->
            close_modal ();
            delete_drawing_annotation annotation_id)
      in
      let close_btn =
        make_dialog_button ~w:content_w ~h:32
          ~text:(Locale.tr "drawing.close") ~primary:true
          ~action:(fun () -> close_modal ())
      in
      let popup =
        Layout.tower ~name:"drawing_action_popup" ~sep:6 ~hmargin:18 ~vmargin:14
          ~align:Draw.Center ~background:(dialog_card_background c) [
          title;
          subtitle;
          dialog_separator ~w:content_w ~color:c.dc_line;
          color_label;
          color_row;
          dialog_separator ~w:content_w ~color:c.dc_line;
          delete_btn;
          close_btn;
        ]
      in
      show_modal popup

let show_stamp_picker_dialog ~(page_idx : int) ~(x : float) ~(y : float) : unit =
  let open Bogue in
  let c = dialog_colors () in
  let content_w = 360 in
  let title =
    Layout.resident ~w:content_w ~h:26
      (Widget.label ~size:16 ~align:Draw.Min
         ~fg:(Draw.opaque c.dc_text) (Locale.tr "stamp.title"))
  in
  let hint_lines =
    wrapped_label_rooms ~w:content_w ~size:11 ~line_h:17
      ~fg:c.dc_muted (Locale.tr "stamp.hint")
  in
  let hint =
    Layout.tower ~name:"stamp_hint" ~sep:2 ~margins:0
      ~align:Draw.Min hint_lines
  in
  let place (raw : string) =
    let text = String.trim raw in
    if text <> "" then begin
      close_modal ();
      let bound =
        match String.length text with
        | n when n > 24 -> String.sub text 0 24
        | _ -> text
      in
      ignore
        (create_drawing_annotation ~page_idx
           ~kind:(Dk_stamp (x, y, bound, stamp_default_size))
           ~color:default_drawing_color ~width:default_shape_width)
    end
  in
  let presets = [ "★"; "重要"; "已阅"; "?"; "!"; "OK"; "▲"; "●" ] in
  let btn_w = (content_w - 4) / 2 in
  let make_preset_btn text =
    make_dialog_button ~w:btn_w ~h:28 ~text ~primary:false
      ~action:(fun () -> place text)
  in
  let rec pair_rows = function
    | a :: b :: rest -> [ a; b ] :: pair_rows rest
    | [ a ] -> [ [ a ] ]
    | [] -> []
  in
  let preset_rows =
    List.map (fun pair ->
        Layout.flat ~name:"stamp_row" ~sep:4 ~margins:0
          (List.map make_preset_btn pair)) (pair_rows presets)
  in
  let preset_grid =
    Layout.tower ~name:"stamp_grid" ~sep:4 ~margins:0 ~align:Draw.Min
      preset_rows
  in
  let input_ref : Input_field.t option ref = ref None in
  let submit () =
    match !input_ref with
    | Some inp -> place (Input_field.get_text inp)
    | None -> ()
  in
  let input =
    Input_field.create ~font_size:13 ~width:(content_w - 92) ~height:30
      ~prompt:(Locale.tr "stamp.custom_prompt") ~max_chars:16
      ~bg_rgb:c.dc_input_bg ~fg_rgb:c.dc_text ~prompt_rgb:c.dc_muted
      ~border_rgb:c.dc_input_border
      ~on_submit:(fun _ -> submit ()) ""
  in
  input_ref := Some input;
  let input_widget = Input_field.widget input in
  Widget.add_connection input_widget
    (Widget.connect_main input_widget input_widget
       (fun _ _ ev ->
         if Trigger.event_kind ev = `Key_down then begin
           let key = Tsdl.Sdl.Event.get ev Tsdl.Sdl.Event.keyboard_keycode in
           if key = Tsdl.Sdl.K.return || key = Tsdl.Sdl.K.kp_enter then submit ()
         end)
       [Trigger.key_down]);
  let input_room =
    match Input_field.layout input with
    | Some r -> r
    | None -> Layout.empty ~w:(content_w - 92) ~h:30 ()
  in
  let place_btn =
    make_dialog_button ~w:84 ~h:30 ~text:(Locale.tr "stamp.place")
      ~primary:true ~action:(fun () -> submit ())
  in
  let custom_row =
    Layout.flat ~name:"stamp_custom_row" ~sep:8 ~margins:0
      [input_room; place_btn]
  in
  let cancel_btn =
    make_dialog_button ~w:88 ~h:30 ~text:(Locale.tr "stamp.cancel")
      ~primary:false ~action:(fun () -> close_modal ())
  in
  let footer =
    Layout.flat ~name:"stamp_footer" ~sep:0 ~margins:0 [
      Layout.empty ~w:(content_w - 88) ~h:30 ();
      cancel_btn;
    ]
  in
  let popup =
    Layout.tower ~name:"stamp_picker_popup" ~sep:7 ~hmargin:18 ~vmargin:14
      ~align:Draw.Min ~background:(dialog_card_background c) [
      title;
      hint;
      dialog_separator ~w:content_w ~color:c.dc_line;
      preset_grid;
      custom_row;
      footer;
    ]
  in
  show_modal popup;
  Sync.push (fun () -> (try Input_field.focus input with _ -> ()))

(** 高亮颜色弹窗：复用通用色盘弹窗；点击色块立即应用，或输入 #RRGGBB
    自定义颜色。已有高亮只更新颜色并保留当前样式；未高亮则创建背景高亮。 *)
let show_highlight_color_dialog (ch : int) (s : int) (e : int)
    (existing : Db.highlight option) : unit =
  let initial_hex = hex_of_rgb (custom_highlight_rgb ()) in
  show_color_palette_dialog ~grid_click_applies:false ~initial_hex
    ~title:(Locale.tr "highlight.palette_title")
    ~hint:(Locale.tr "highlight.palette_hint")
    ~on_cancel:(fun () -> ())
    ~on_pick:(fun ~custom color ->
      let chosen =
        if custom then remember_custom_highlight_color color else color
      in
      apply_highlight_color ch s e existing chosen)

let () = show_highlight_palette_ref := show_highlight_color_dialog

(** 导出当前书籍的全部高亮/笔记为 Markdown 文件（默认保存到书籍同目录，
    不可写时回退到应用数据目录 exports/） *)
let export_notes_markdown () =
  match !db_ref, !kernel_ref with
  | Some db, Some k ->
      (match (Kernel.get_ctx k).Plugin_intf.current_book with
       | None -> show_info_dialog (Locale.tr "export.no_book")
       | Some book ->
           let book_id = book.Plugin_intf.id in
           let highlights =
             try Db.get_highlights_for_book db book_id with _ -> []
           in
           let notes =
             try Db.get_notes_for_book db book_id with _ -> []
           in
           let buf = Buffer.create 4096 in
           let add_line s =
             Buffer.add_string buf s;
             Buffer.add_char buf '\n'
           in
           let quote_text text =
             let lines = String.split_on_char '\n' text in
             List.iter (fun line ->
               let len = String.length line in
               let line =
                 if len > 0 && line.[len - 1] = '\r' then
                   String.sub line 0 (len - 1)
                 else line
               in
               if String.trim line = "" then add_line ">"
               else add_line ("> " ^ line)
             ) lines
           in
           add_line ("# " ^ book.Plugin_intf.title
                     ^ Locale.tr "export.notes_suffix");
           add_line "";
           add_line (Locale.tr "export.author_label"
                     ^ book.Plugin_intf.author);
           let tm = Unix.localtime (Unix.gettimeofday ()) in
           add_line (Printf.sprintf "%s%04d-%02d-%02d %02d:%02d"
             (Locale.tr "export.time_label")
             (tm.Unix.tm_year + 1900) (tm.Unix.tm_mon + 1)
             tm.Unix.tm_mday tm.Unix.tm_hour tm.Unix.tm_min);
           add_line "";
           let highlights_sorted =
             List.map (fun (h : Db.highlight) ->
               ((highlight_display_page h, h.Db.h_start_offset), `Highlight h)
             ) highlights
           in
           let notes_sorted =
             List.map (fun (n : Db.note) ->
               ((note_display_page n, n.Db.n_char_offset), `Note n)
             ) notes
           in
           let items =
             List.sort (fun (k1, _) (k2, _) -> compare k1 k2)
               (highlights_sorted @ notes_sorted)
           in
           if items = [] then add_line (Locale.tr "export.empty")
           else
             List.iter (fun (_, item) ->
               match item with
               | `Highlight h ->
                   let h_page = highlight_display_page h in
                   add_line "";
                   add_line ("## " ^ note_page_label h_page
                             ^ " · " ^ Locale.tr "export.highlight_label");
                   add_line "";
                   let h_ch, h_s, h_e =
                     if h.Db.h_chapter_index >= 0
                        && h.Db.h_end_offset > h.Db.h_start_offset then
                       (Some h.Db.h_chapter_index, Some h.Db.h_start_offset,
                        Some h.Db.h_end_offset)
                     else (None, None, None)
                   in
                   add_line (Notes_import.format_anchor ~kind:"highlight"
                     ~page:h_page ?ch:h_ch ?s:h_s ?e:h_e
                     ~color:h.Db.h_color
                     ~style:(highlight_style_code h) ());
                   add_line "";
                   quote_text h.Db.h_text;
                   add_line ""
               | `Note n ->
                   let n_page = note_display_page n in
                   add_line "";
                   if note_is_region n then begin
                     let region_color =
                       match normalize_highlight_color n.Db.n_region_color with
                       | Some c -> c
                       | None -> hex_of_rgb (note_region_rgb n)
                     in
                     let n_ch =
                       if n.Db.n_chapter_index >= 0
                       then Some n.Db.n_chapter_index else None
                     in
                     add_line ("## " ^ note_page_label n_page
                               ^ " · " ^ Locale.tr "export.region_label");
                     add_line "";
                     add_line (Notes_import.format_anchor ~kind:"note"
                       ~page:n_page ?ch:n_ch
                       ~region:(n.Db.n_region_x0, n.Db.n_region_y0,
                                n.Db.n_region_x1, n.Db.n_region_y1)
                       ~color:region_color ());
                     add_line "";
                     add_line n.Db.n_content;
                     add_line ""
                   end else begin
                     add_line ("## " ^ note_page_label n_page
                               ^ " · " ^ Locale.tr "export.note_label");
                     add_line "";
                     let n_ch, n_s, n_e =
                       if n.Db.n_chapter_index >= 0
                          && n.Db.n_char_end_offset > n.Db.n_char_offset then
                         (Some n.Db.n_chapter_index, Some n.Db.n_char_offset,
                          Some n.Db.n_char_end_offset)
                       else if n.Db.n_chapter_index >= 0
                               && n.Db.n_char_offset >= 0 then
                         (Some n.Db.n_chapter_index, Some n.Db.n_char_offset, None)
                       else
                         match n.Db.n_highlight_id with
                         | Some hid ->
                             (match List.find_opt (fun (h : Db.highlight) ->
                                      h.Db.h_id = hid) highlights with
                              | Some h when h.Db.h_chapter_index >= 0
                                            && h.Db.h_end_offset > h.Db.h_start_offset ->
                                  (Some h.Db.h_chapter_index,
                                   Some h.Db.h_start_offset,
                                   Some h.Db.h_end_offset)
                              | _ -> (None, None, None))
                         | None -> (None, None, None)
                     in
                     add_line (Notes_import.format_anchor ~kind:"note"
                       ~page:n_page ?ch:n_ch ?s:n_s ?e:n_e ());
                     add_line "";
                     let raw_quote =
                       let q = note_quote_source_text n in
                       if q <> "" then q
                       else
                         match n.Db.n_highlight_id with
                         | Some hid ->
                             (match List.find_opt
                                      (fun (h : Db.highlight) -> h.Db.h_id = hid)
                                      highlights with
                              | Some h -> h.Db.h_text
                              | None -> "")
                         | None -> ""
                     in
                     if raw_quote <> "" then begin
                       quote_text raw_quote;
                       add_line ""
                     end;
                     add_line n.Db.n_content;
                     add_line ""
                   end
             ) items;
           let content = Buffer.contents buf in
           let base_of name =
             try Filename.chop_extension name with Invalid_argument _ -> name
           in
           let safe_base =
             let b = base_of (Filename.basename book.Plugin_intf.file_path) in
             if b = "" then "book" else b
           in
           let book_dir = Filename.dirname book.Plugin_intf.file_path in
           let fallback_dir =
             let d = Filename.concat (Engine.get_data_dir ()) "exports" in
             (try
                if not (Sys.file_exists d) then Unix.mkdir d 0o755
              with _ -> ());
             d
           in
           let candidates =
             if book_dir <> "" then
               [Filename.concat book_dir (safe_base ^ ".notes.md");
                Filename.concat fallback_dir (safe_base ^ ".notes.md")]
             else [Filename.concat fallback_dir (safe_base ^ ".notes.md")]
           in
           let rec write_first = function
             | [] -> Error "cannot write file"
             | path :: rest ->
                 (try
                    let oc = open_out_bin path in
                    output_string oc content;
                    close_out oc;
                    Ok path
                  with _ -> write_first rest)
           in
           (match write_first candidates with
            | Ok path ->
                show_info_dialog (Locale.tr "export.success" ^ "\n" ^ path)
            | Error msg ->
                show_info_dialog (Locale.tr "export.failed" ^ msg)))
  | _ -> show_info_dialog (Locale.tr "export.no_book")

(** 从 Markdown 文件导入高亮/笔记到当前书籍。
    优先使用导出文件中的隐藏锚点并校验原文；没有锚点或校验失败时按引用文本
    在书内搜索（兼容空白差异），按页码提示选择位置；重复条目跳过。 *)
let import_notes_markdown (path : string) =
  match !db_ref, !kernel_ref with
  | Some db, Some k ->
      (match (Kernel.get_ctx k).Plugin_intf.current_book with
       | None -> show_info_dialog (Locale.tr "export.no_book")
       | Some book ->
           let raw =
             try
               let ic = open_in_bin path in
               let len = in_channel_length ic in
               let s = really_input_string ic len in
               close_in ic;
               Some s
             with _ -> None
           in
           (match raw with
            | None -> show_info_dialog (Locale.tr "import.failed")
            | Some raw ->
                let entries = Notes_import.parse_markdown raw in
                if entries = [] then
                  show_info_dialog (Locale.tr "import.empty")
                else begin
                  ensure_fixed_texts_loaded ();
                  let texts = !ch_texts_cache in
                  let fixed = !fixed_mode_ref in
                  let has_region_entry =
                    List.exists (fun (e : Notes_import.entry) ->
                      e.Notes_import.e_kind = Notes_import.Note
                      && (match e.Notes_import.e_anchor with
                          | Some a -> a.Notes_import.a_region <> None
                          | None -> false)) entries
                  in
                  if Array.length texts = 0
                     && not (fixed && has_region_entry) then
                    show_info_dialog (Locale.tr "import.no_text")
                  else begin
                    let book_id = book.Plugin_intf.id in
                    let all_h =
                      ref (try Db.get_highlights_for_book db book_id with _ -> [])
                    in
                    let all_n =
                      ref (try Db.get_notes_for_book db book_id with _ -> [])
                    in
                    let added_h = ref 0 and added_n = ref 0 in
                    let duplicate = ref 0 and unresolved = ref 0 in
                    List.iter (fun (e : Notes_import.entry) ->
                      let hint_page =
                        match e.Notes_import.e_anchor with
                        | Some a ->
                            (match a.Notes_import.a_page with
                             | Some _ as p -> p
                             | None -> e.Notes_import.e_page)
                        | None -> e.Notes_import.e_page
                      in
                      let page_for ch start =
                        if fixed then ch + 1
                        else
                          match page_of_anchor ch start with
                          | Some p -> p + 1
                          | None -> Option.value hint_page ~default:1
                      in
                      match e.Notes_import.e_kind with
                      | Notes_import.Highlight ->
                          if e.Notes_import.e_quote = "" then incr unresolved
                          else
                            (match Notes_import.resolve_quote ~texts ~fixed
                                     ~chapter_of_page ~page_of_anchor
                                     ~hint_page ~anchor:e.Notes_import.e_anchor
                                     ~quote:e.Notes_import.e_quote with
                             | None -> incr unresolved
                             | Some r ->
                                 let is_dup =
                                   List.exists (fun (h : Db.highlight) ->
                                     h.Db.h_chapter_index = r.Notes_import.r_ch
                                     && h.Db.h_start_offset = r.Notes_import.r_start
                                     && h.Db.h_end_offset = r.Notes_import.r_end
                                   ) !all_h
                                 in
                                 if is_dup then incr duplicate
                                 else begin
                                   let text =
                                     let t = texts.(r.Notes_import.r_ch) in
                                     if r.Notes_import.r_start >= 0
                                        && r.Notes_import.r_end > r.Notes_import.r_start
                                        && r.Notes_import.r_end <= String.length t
                                     then String.trim
                                            (String.sub t r.Notes_import.r_start
                                               (r.Notes_import.r_end
                                                - r.Notes_import.r_start))
                                     else e.Notes_import.e_quote
                                   in
                                   let text =
                                     if text = "" then e.Notes_import.e_quote else text
                                   in
                                   let color =
                                     if Notes_import.normalize_color e.Notes_import.e_color <> None
                                     then e.Notes_import.e_color
                                     else Notes_import.default_color
                                   in
                                   let style =
                                     if Notes_import.valid_style e.Notes_import.e_style
                                     then e.Notes_import.e_style
                                     else "highlight"
                                   in
                                   let page = page_for r.Notes_import.r_ch r.Notes_import.r_start in
                                   (try
                                      ignore (Db.add_highlight
                                                ~chapter_index:r.Notes_import.r_ch
                                                ~style db book_id page
                                                r.Notes_import.r_start
                                                r.Notes_import.r_end
                                                text color);
                                      all_h := Db.get_highlights_for_book db book_id;
                                      incr added_h
                                    with _ -> incr unresolved)
                                 end)
                      | Notes_import.Note ->
                          if e.Notes_import.e_content = "" then incr unresolved
                          else
                            let region_anchor =
                              match e.Notes_import.e_anchor with
                              | Some a -> a.Notes_import.a_region
                              | None -> None
                            in
                            match region_anchor with
                            | Some (rx0, ry0, rx1, ry1) ->
                                if not fixed then incr unresolved
                                else
                                  let page_limit =
                                    if !fixed_page_count_ref > 0 then
                                      !fixed_page_count_ref
                                    else Array.length texts
                                  in
                                  let page_idx =
                                    match e.Notes_import.e_anchor with
                                    | Some a ->
                                        (match a.Notes_import.a_ch with
                                         | Some ch -> ch
                                         | None ->
                                             (match hint_page with
                                              | Some p -> p - 1
                                              | None -> -1))
                                    | None ->
                                        (match hint_page with
                                         | Some p -> p - 1
                                         | None -> -1)
                                  in
                                  if page_idx < 0
                                     || (page_limit > 0
                                         && page_idx >= page_limit) then
                                    incr unresolved
                                  else
                                    let cl v = max 0.0 (min 1.0 v) in
                                    let rx0, ry0, rx1, ry1 =
                                      let x0 = cl rx0 and y0 = cl ry0 in
                                      let x1 = cl rx1 and y1 = cl ry1 in
                                      (min x0 x1, min y0 y1,
                                       max x0 x1, max y0 y1)
                                    in
                                    if rx1 -. rx0 < 0.005
                                       || ry1 -. ry0 < 0.005 then
                                      incr unresolved
                                    else
                                      let color =
                                        match Notes_import.normalize_color
                                                e.Notes_import.e_color with
                                        | Some c -> c
                                        | None -> Notes_import.default_color
                                      in
                                      let is_dup =
                                        List.exists (fun (n : Db.note) ->
                                          note_is_region n
                                          && n.Db.n_chapter_index = page_idx
                                          && Float.abs (n.Db.n_region_x0 -. rx0) < 0.001
                                          && Float.abs (n.Db.n_region_y0 -. ry0) < 0.001
                                          && Float.abs (n.Db.n_region_x1 -. rx1) < 0.001
                                          && Float.abs (n.Db.n_region_y1 -. ry1) < 0.001
                                          && n.Db.n_content = e.Notes_import.e_content
                                        ) !all_n
                                      in
                                      if is_dup then incr duplicate
                                      else begin
                                        (try
                                           ignore (Db.add_region_note db book_id
                                                     (page_idx + 1) page_idx
                                                     rx0 ry0 rx1 ry1 color
                                                     e.Notes_import.e_content);
                                           all_n := Db.get_notes_for_book db book_id;
                                           incr added_n
                                         with _ -> incr unresolved)
                                      end
                            | None ->
                                let span =
                                  if e.Notes_import.e_quote <> "" then
                                    Notes_import.resolve_quote ~texts ~fixed
                                      ~chapter_of_page ~page_of_anchor
                                      ~hint_page ~anchor:e.Notes_import.e_anchor
                                      ~quote:e.Notes_import.e_quote
                                  else
                                    Notes_import.resolve_page_note ~texts ~fixed
                                      ~chapter_of_page ~anchor_of_page
                                      ~hint_page ~anchor:e.Notes_import.e_anchor
                                in
                                (match span with
                                 | None -> incr unresolved
                                 | Some r ->
                                     let end_off =
                                       if r.Notes_import.r_range then r.Notes_import.r_end
                                       else -1
                                     in
                                     let is_dup =
                                       List.exists (fun (n : Db.note) ->
                                         n.Db.n_chapter_index = r.Notes_import.r_ch
                                         && n.Db.n_char_offset = r.Notes_import.r_start
                                         && n.Db.n_char_end_offset = end_off
                                         && n.Db.n_content = e.Notes_import.e_content
                                       ) !all_n
                                     in
                                     if is_dup then incr duplicate
                                     else begin
                                       let linked =
                                         if r.Notes_import.r_range then
                                           List.find_opt (fun (h : Db.highlight) ->
                                             h.Db.h_chapter_index = r.Notes_import.r_ch
                                             && h.Db.h_start_offset = r.Notes_import.r_start
                                             && h.Db.h_end_offset = r.Notes_import.r_end
                                           ) !all_h
                                           |> Option.map (fun (h : Db.highlight) -> h.Db.h_id)
                                         else None
                                       in
                                       let page = page_for r.Notes_import.r_ch r.Notes_import.r_start in
                                       (try
                                          ignore (Db.add_note
                                                    ~chapter_index:r.Notes_import.r_ch
                                                    ~char_offset:r.Notes_import.r_start
                                                    ~char_end_offset:end_off
                                                    db book_id page linked
                                                    e.Notes_import.e_content);
                                          all_n := Db.get_notes_for_book db book_id;
                                          incr added_n
                                        with _ -> incr unresolved)
                                     end)
                    ) entries;
                    refresh_page_highlights ();
                    refresh_page_notes ();
                    render_underlines_only ();
                    (try !refresh_notes_ref () with _ -> ());
                    let summary =
                      try
                        Printf.sprintf
                          (Scanf.format_from_string (Locale.tr "import.done")
                             "%d %d %d %d")
                          !added_h !added_n !duplicate !unresolved
                      with _ ->
                        Printf.sprintf
                          "Import complete: %d highlights, %d notes; %d duplicates skipped; %d not located."
                          !added_h !added_n !duplicate !unresolved
                    in
                    show_info_dialog summary
                  end
                end))
  | _ -> show_info_dialog (Locale.tr "export.no_book")

let format_file_size (n : int) : string =
  if n < 1024 then Printf.sprintf "%d B" n
  else if n < 1024 * 1024 then Printf.sprintf "%.1f KB" (float n /. 1024.0)
  else Printf.sprintf "%.2f MB" (float n /. (1024.0 *. 1024.0))

let export_candidate_paths (book : Plugin_intf.book_handle) (suffix : string)
    : string list =
  let base =
    let b = Filename.basename book.Plugin_intf.file_path in
    let b = try Filename.chop_extension b with Invalid_argument _ -> b in
    if b = "" then "book" else b
  in
  let dir = Filename.dirname book.Plugin_intf.file_path in
  let fallback = Filename.concat (Engine.get_data_dir ()) "exports" in
  (try
     if not (Sys.file_exists fallback) then Unix.mkdir fallback 0o755
   with _ -> ());
  if dir <> "" then
    [Filename.concat dir (base ^ suffix);
     Filename.concat fallback (base ^ suffix)]
  else [Filename.concat fallback (base ^ suffix)]

let write_text_first (candidates : string list) (content : string) =
  let rec loop = function
    | [] -> Error "cannot write file"
    | path :: rest ->
        (try
           let oc = open_out_bin path in
           output_string oc content;
           close_out oc;
           Ok path
         with _ -> loop rest)
  in
  loop candidates

let copy_file_to (src : string) (dst : string) : unit =
  let ic = open_in_bin src in
  Fun.protect ~finally:(fun () -> close_in_noerr ic) (fun () ->
      let oc = open_out_bin dst in
      Fun.protect ~finally:(fun () -> close_out_noerr oc) (fun () ->
          let buf = Bytes.create 65536 in
          let rec loop () =
            let n = input ic buf 0 65536 in
            if n > 0 then begin
              output oc buf 0 n;
              loop ()
            end
          in
          loop ()))

let copy_file_first (candidates : string list) (src : string) =
  let rec loop = function
    | [] -> Error "cannot write file"
    | path :: rest ->
        (try copy_file_to src path; Ok path with _ -> loop rest)
  in
  loop candidates

let show_document_properties () =
  match !kernel_ref with
  | None -> show_info_dialog (Locale.tr "export.no_book")
  | Some k ->
      (match (Kernel.get_ctx k).Plugin_intf.current_book with
       | None -> show_info_dialog (Locale.tr "export.no_book")
       | Some book ->
           let pages =
             if !fixed_mode_ref then !fixed_page_count_ref
             else List.length !engine_pages
           in
           let fmt =
             match Kernel.request k "Reader" "get_document_format" with
             | Some f when f <> "" -> String.uppercase_ascii f
             | _ ->
                 let ext = Filename.extension book.Plugin_intf.file_path in
                 if String.length ext > 1 then
                   String.uppercase_ascii
                     (String.sub ext 1 (String.length ext - 1))
                 else "?"
           in
           let size =
             try
               format_file_size
                 (Unix.stat book.Plugin_intf.file_path).Unix.st_size
             with _ -> "?"
           in
           let lines = [
             Locale.tr "docprops.title" ^ ": " ^ book.Plugin_intf.title;
             Locale.tr "docprops.author" ^ ": " ^ book.Plugin_intf.author;
             Locale.tr "docprops.format" ^ ": " ^ fmt;
             Locale.tr "docprops.pages" ^ ": " ^ string_of_int pages;
             Locale.tr "docprops.size" ^ ": " ^ size;
             Locale.tr "docprops.path" ^ ": " ^ book.Plugin_intf.file_path;
           ] in
           show_info_dialog (String.concat "\n" lines))

let fmt_page_suffix key page =
  try Printf.sprintf (Scanf.format_from_string (Locale.tr key) "%d") page
  with _ -> " - " ^ string_of_int page

let export_current_page_image () =
  if not (!fixed_mode_ref && !fixed_page_count_ref > 0) then
    show_info_dialog (Locale.tr "export.page_image_unsupported")
  else
    match !kernel_ref with
    | None -> show_info_dialog (Locale.tr "export.no_book")
    | Some k ->
        (match (Kernel.get_ctx k).Plugin_intf.current_book with
         | None -> show_info_dialog (Locale.tr "export.no_book")
         | Some book ->
             let page = !engine_cur_page + 1 in
             let src =
               match Kernel.request k "Reader"
                       (Printf.sprintf "get_fixed_page_render:%d:2000:2800" page) with
               | Some p -> p
               | None -> ""
             in
             if src = "" || not (Sys.file_exists src) then
               show_info_dialog (Locale.tr "export.failed" ^ "render failed")
             else begin
               let ext =
                 let e = Filename.extension src in
                 if e = "" then ".png" else e
               in
               let suffix = fmt_page_suffix "export.page_image_suffix" page ^ ext in
               match copy_file_first
                       (export_candidate_paths book suffix) src with
               | Ok path ->
                   show_info_dialog (Locale.tr "export.success" ^ "\n" ^ path)
               | Error msg ->
                   show_info_dialog (Locale.tr "export.failed" ^ msg)
             end)

let export_current_page_text () =
  match !kernel_ref with
  | None -> show_info_dialog (Locale.tr "export.no_book")
  | Some k ->
      (match (Kernel.get_ctx k).Plugin_intf.current_book with
       | None -> show_info_dialog (Locale.tr "export.no_book")
       | Some book ->
           let page = !engine_cur_page + 1 in
           let text =
             if !fixed_mode_ref then
               match Kernel.request k "Reader"
                       (Printf.sprintf "get_page_content:%d" page) with
               | Some t -> t
               | None -> ""
             else
               match List.nth_opt !engine_pages !engine_cur_page with
               | None -> ""
               | Some p ->
                   let parts =
                     List.filter_map (fun (l : Engine.line) ->
                       match l.Engine.image with
                       | Some _ -> None
                       | None ->
                           if l.Engine.parts <> [] then begin
                             let s =
                               List.fold_left (fun acc part ->
                                 match part with
                                 | Engine.LText s -> acc ^ s
                                 | Engine.LImage _ -> acc
                               ) "" l.Engine.parts
                             in
                             if s = "" then None else Some s
                           end else Some l.Engine.text
                     ) p.Engine.lines
                   in
                   String.concat "\n" parts
           in
           if String.trim text = "" then
             show_info_dialog (Locale.tr "export.page_text_empty")
           else begin
             let suffix = fmt_page_suffix "export.page_text_suffix" page ^ ".txt" in
             match write_text_first (export_candidate_paths book suffix) text with
             | Ok path ->
                 show_info_dialog (Locale.tr "export.success" ^ "\n" ^ path)
             | Error msg ->
                 show_info_dialog (Locale.tr "export.failed" ^ msg)
           end)

(** 构建笔记/高亮导出条目（PDF 导出与系统打印共用） *)
let notes_export_entries (db : Db.t) (book_id : string) : Pdf_export.entry list =
  let highlights =
    try Db.get_highlights_for_book db book_id with _ -> []
  in
  let notes =
    try Db.get_notes_for_book db book_id with _ -> []
  in
  let note_raw_quote (n : Db.note) =
    let q = note_quote_source_text n in
    if q <> "" then q
    else
      match n.Db.n_highlight_id with
      | Some hid ->
          (match List.find_opt
                   (fun (h : Db.highlight) -> h.Db.h_id = hid)
                   highlights with
           | Some h -> h.Db.h_text
           | None -> "")
      | None -> ""
  in
  let note_color (n : Db.note) =
    let linked =
      match n.Db.n_highlight_id with
      | Some hid ->
          List.find_opt
            (fun (h : Db.highlight) -> h.Db.h_id = hid) highlights
      | None ->
          if n.Db.n_char_end_offset > n.Db.n_char_offset then
            List.find_opt (fun (h : Db.highlight) ->
              h.Db.h_chapter_index = n.Db.n_chapter_index
              && h.Db.h_start_offset = n.Db.n_char_offset
              && h.Db.h_end_offset = n.Db.n_char_end_offset
            ) highlights
          else None
    in
    Option.map highlight_rgb linked
  in
  let highlight_items =
    List.map (fun (h : Db.highlight) ->
      ((highlight_display_page h, h.Db.h_start_offset), `Highlight h)
    ) highlights
  in
  let note_items =
    List.map (fun (n : Db.note) ->
      ((note_display_page n, n.Db.n_char_offset), `Note n)
    ) notes
  in
  let items =
    List.sort (fun (k1, _) (k2, _) -> compare k1 k2)
      (highlight_items @ note_items)
  in
  let region_color_hex (n : Db.note) =
    match normalize_highlight_color n.Db.n_region_color with
    | Some c -> c
    | None -> hex_of_rgb (note_region_rgb n)
  in
  let region_detail (n : Db.note) =
    Printf.sprintf "%s%.1f%%, %.1f%% - %.1f%%, %.1f%%  ·  %s"
      (Locale.tr "export.region_coords")
      (n.Db.n_region_x0 *. 100.0) (n.Db.n_region_y0 *. 100.0)
      (n.Db.n_region_x1 *. 100.0) (n.Db.n_region_y1 *. 100.0)
      (region_color_hex n)
  in
  List.map (fun (_, item) ->
    match item with
    | `Highlight h ->
        { Pdf_export.page_label =
            note_page_label (highlight_display_page h);
          kind_label = Locale.tr "export.highlight_label";
          quote = h.Db.h_text;
          note = "";
          color = Some (highlight_rgb h);
          region = None;
          region_detail = "" }
    | `Note n ->
        if note_is_region n then
          let rgb = note_region_rgb n in
          { Pdf_export.page_label = note_page_label (note_display_page n);
            kind_label = Locale.tr "export.region_label";
            quote = "";
            note = n.Db.n_content;
            color = Some rgb;
            region = Some (n.Db.n_region_x0, n.Db.n_region_y0,
                           n.Db.n_region_x1, n.Db.n_region_y1, rgb);
            region_detail = region_detail n }
        else
          { Pdf_export.page_label = note_page_label (note_display_page n);
            kind_label = Locale.tr "export.note_label";
            quote = note_raw_quote n;
            note = n.Db.n_content;
            color = note_color n;
            region = None;
            region_detail = "" }
  ) items

(** 把 RGB 原始像素页保存为 24 位 BMP（供系统打印多页使用） *)
let save_raw_rgb_bmp ~(w : int) ~(h : int) (raw : string) (path : string) : bool =
  let total = w * h * 3 in
  if w <= 0 || h <= 0 || String.length raw < total then false
  else begin
    let buf =
      Bigarray.Array1.create Bigarray.int8_unsigned Bigarray.c_layout total
    in
    for i = 0 to total - 1 do
      Bigarray.Array1.set buf i (Char.code raw.[i])
    done;
    match
      Tsdl.Sdl.create_rgb_surface_with_format_from buf ~w ~h ~depth:24
        ~pitch:(w * 3) Tsdl.Sdl.Pixel.format_rgb24
    with
    | Ok surf ->
        let ok =
          match Tsdl.Sdl.convert_surface_format surf Tsdl.Sdl.Pixel.format_rgb24 with
          | Ok conv ->
              let ok =
                match Tsdl.Sdl.save_bmp conv path with
                | Ok () -> true
                | Error _ -> false
              in
              Tsdl.Sdl.free_surface conv;
              ok
          | Error _ -> false
        in
        Tsdl.Sdl.free_surface surf;
        ignore (Bigarray.Array1.dim buf);
        ok
    | Error _ -> false
  end

let notes_export_meta ~(title : string) : string * string * string =
  let tm = Unix.localtime (Unix.gettimeofday ()) in
  let exported =
    Printf.sprintf "%04d-%02d-%02d %02d:%02d"
      (tm.Unix.tm_year + 1900) (tm.Unix.tm_mon + 1)
      tm.Unix.tm_mday tm.Unix.tm_hour tm.Unix.tm_min
  in
  let font_path =
    let p = reader_font_path () in
    if Sys.file_exists p then p else Engine.default_font_path
  in
  (font_path, title, exported)

(** 导出当前书籍的全部高亮/笔记为单文件 PDF（每页栅格化为图片并压缩嵌入 PDF） *)
let export_notes_pdf () =
  match !db_ref, !kernel_ref with
  | Some db, Some k ->
      (match (Kernel.get_ctx k).Plugin_intf.current_book with
       | None -> show_info_dialog (Locale.tr "export.no_book")
       | Some book ->
           let entries = notes_export_entries db book.Plugin_intf.id in
           let font_path, title, exported =
             notes_export_meta
               ~title:(book.Plugin_intf.title ^ Locale.tr "export.notes_suffix")
           in
           match
             Pdf_export.render_notes_pdf ~font_path ~title
               ~author:book.Plugin_intf.author ~exported
               ~empty_text:(Locale.tr "export.empty") entries
           with
           | Error msg ->
               show_info_dialog (Locale.tr "export.failed" ^ msg)
           | Ok pdf ->
               (match write_text_first
                        (export_candidate_paths book ".notes.pdf") pdf with
                | Ok path ->
                    show_info_dialog (Locale.tr "export.success" ^ "\n" ^ path)
                | Error msg ->
                    show_info_dialog (Locale.tr "export.failed" ^ msg)))
  | _ -> show_info_dialog (Locale.tr "export.no_book")

(** 系统打印全书笔记/高亮：复用 PDF 导出的排版分页，把每页渲染为 BMP
    后通过原生打印对话框一次打印多页 *)
let print_notes_highlights () =
  match !db_ref, !kernel_ref with
  | Some db, Some k ->
      (match (Kernel.get_ctx k).Plugin_intf.current_book with
       | None -> show_info_dialog (Locale.tr "export.no_book")
       | Some book ->
           let entries = notes_export_entries db book.Plugin_intf.id in
           if entries = [] then
             show_info_dialog (Locale.tr "export.empty")
           else begin
             let font_path, title, exported =
               notes_export_meta
                 ~title:(book.Plugin_intf.title ^ Locale.tr "export.notes_suffix")
             in
             match
               Pdf_export.render_notes_pages ~font_path ~title
                 ~author:book.Plugin_intf.author ~exported
                 ~empty_text:(Locale.tr "export.empty") entries
             with
             | Error msg ->
                 show_info_dialog (Locale.tr "export.failed" ^ msg)
             | Ok pages ->
                 let tmp_paths =
                   List.map (fun (w, h, _raw) ->
                     Filename.temp_file
                       (Printf.sprintf "learningabook_notes_print_%dx%d_" w h)
                       ".bmp"
                   ) pages
                 in
                 let pairs =
                   List.combine pages tmp_paths
                 in
                 let save_ok = ref true in
                 List.iter (fun ((w, h, raw), path) ->
                   if not (save_raw_rgb_bmp ~w ~h raw path) then
                     save_ok := false
                 ) pairs;
                 let code =
                   if !save_ok then
                     try
                       print_bitmap_files
                         (Array.of_list tmp_paths) title
                     with _ -> 0
                   else 0
                 in
                 List.iter (fun p -> (try Sys.remove p with _ -> ())) tmp_paths;
                 if code = 0 then
                   show_info_dialog (Locale.tr "print.failed")
           end)
  | _ -> show_info_dialog (Locale.tr "export.no_book")

(** 加密 PDF 密码输入弹窗：用 probe_open 预先验证密码，验证通过后才真正打开书籍 *)
let show_pdf_password_dialog ~(kernel : Kernel.t) ~(path : string)
    ~(retry : bool) ~(on_ok : string -> unit) : unit =
  let open Bogue in
  let c = dialog_colors () in
  let w = 380 in
  let content_w = w - 40 in
  let title =
    Layout.resident ~w:content_w ~h:26
      (Widget.label ~size:16 ~align:Draw.Min
         ~fg:(Draw.opaque c.dc_text) (Locale.tr "pdf.password_title"))
  in
  let prompt_lines =
    wrapped_label_rooms ~w:content_w ~size:13 ~line_h:20
      ~fg:c.dc_text (Locale.tr "pdf.password_prompt")
  in
  let error_label =
    Widget.label ~size:12 ~align:Draw.Min
      ~fg:(Draw.opaque
             (if rgb_is_dark c.dc_card then (255, 140, 130) else (190, 60, 50)))
      (if retry then Locale.tr "pdf.password_error" else "")
  in
  let input_ref = ref None in
  let submit () =
    match !input_ref with
    | None -> ()
    | Some inp ->
        let pw = Input_field.get_text inp in
        let probe =
          match Kernel.request kernel "Reader"
                  ("probe_open:" ^ hex_encode_string pw ^ ":"
                   ^ hex_encode_string path) with
          | Some s -> s
          | None -> "ok"
        in
        if probe = "password" then begin
          Widget.set_text error_label (Locale.tr "pdf.password_error");
          Widget.update error_label;
          (try Input_field.focus inp with _ -> ())
        end else begin
          close_modal ();
          on_ok pw
        end
  in
  let input =
    Input_field.create ~font_size:14 ~width:content_w ~height:30
      ~prompt:(Locale.tr "pdf.password_prompt") ~max_chars:128
      ~bg_rgb:c.dc_input_bg ~fg_rgb:c.dc_text ~prompt_rgb:c.dc_muted
      ~border_rgb:c.dc_input_border
      ~on_submit:(fun _ -> submit ()) ""
  in
  input_ref := Some input;
  let input_room =
    match Input_field.layout input with
    | Some r -> r
    | None -> Layout.empty ~w:content_w ~h:30 ()
  in
  let cancel_btn =
    make_dialog_button ~w:88 ~h:30 ~text:(Locale.tr "pdf.password_cancel")
      ~primary:false ~action:(fun () -> close_modal ())
  in
  let ok_btn =
    make_dialog_button ~w:88 ~h:30 ~text:(Locale.tr "pdf.password_ok")
      ~primary:true ~action:(fun () -> submit ())
  in
  let footer =
    Layout.flat ~name:"pdf_password_footer" ~sep:8 ~margins:0 [
      Layout.empty ~w:(content_w - 88 - 8 - 88) ~h:30 ();
      cancel_btn;
      ok_btn;
    ]
  in
  let popup =
    Layout.tower ~name:"pdf_password_popup" ~sep:10 ~hmargin:20 ~vmargin:16
      ~align:Draw.Min ~background:(dialog_card_background c)
      (title :: prompt_lines
       @ [input_room;
          Layout.resident ~w:content_w ~h:20 error_label;
          footer])
  in
  show_modal popup;
  Sync.push (fun () -> (try Input_field.focus input with _ -> ()))

let show_custom_theme_dialog () =
  let open Bogue in
  let c = dialog_colors () in
  let content_w = 460 in
  let label_w = 170 in
  let input_w = 180 in
  let swatch_w = 30 in
  let preview_h = 160 in
  let active_entry =
    match Styles.get_active_custom_id () with
    | Some id -> Styles.find_custom_theme id
    | None -> None
  in
  let (initial_name, custom) =
    match current_theme_mode (), active_entry with
    | `Custom, Some e -> (e.Styles.ct_name, e.Styles.ct_theme)
    | _ ->
        let base = Locale.tr "custom.default_name" in
        let names =
          List.map (fun (e : Styles.custom_theme_entry) ->
            String.lowercase_ascii (String.trim e.Styles.ct_name))
            (Styles.get_custom_themes ())
        in
        let rec pick n =
          let cand =
            if n <= 1 then base else base ^ " " ^ string_of_int n
          in
          if List.mem (String.lowercase_ascii cand) names then pick (n + 1)
          else cand
        in
        (pick 1, Styles.default_custom_theme)
  in
  let error_label =
    Widget.label ~size:12 ~align:Draw.Min
      ~fg:(Draw.opaque (if rgb_is_dark c.dc_card then (255, 140, 130)
                         else (190, 60, 50))) ""
  in
  let make_input ?(max_chars = 9) ?(width = input_w)
      ?(on_change = fun _ -> ()) initial =
    let inp =
      Input_field.create ~font_size:14 ~width ~height:30
        ~prompt:initial ~max_chars
        ~bg_rgb:c.dc_input_bg ~fg_rgb:c.dc_text ~prompt_rgb:c.dc_muted
        ~border_rgb:c.dc_input_border ~on_change initial
    in
    let room =
      match Input_field.layout inp with
      | Some r -> r
      | None -> Layout.empty ~w:width ~h:30 ()
    in
    (inp, room)
  in
  let make_swatch rgb =
    let w =
      Widget.box ~w:swatch_w ~h:24
        ~style:(Style.of_bg (Style.opaque_bg rgb)) ()
    in
    (w, Layout.resident ~w:swatch_w ~h:30 w)
  in
  let set_swatch w rgb =
    Box.set_style (Widget.get_box w) (Style.of_bg (Style.opaque_bg rgb));
    Widget.update w
  in
  let clear_error () =
    Widget.set_text error_label "";
    Widget.update error_label
  in
  let bg_rgb_ref = ref custom.Styles.bg_color in
  let text_rgb_ref = ref custom.Styles.text_color in
  let side_rgb_ref = ref custom.Styles.sidebar_bg in
  let accent_rgb_ref = ref custom.Styles.accent_color in
  (* ── 实时效果预览（样片） ── *)
  let preview_widget =
    Widget.sdl_area ~w:content_w ~h:preview_h
      ~style:(Style.of_bg (Style.opaque_bg custom.Styles.bg_color)) ()
  in
  let preview_area = Widget.get_sdl_area preview_widget in
  let preview_room = Layout.resident ~w:content_w ~h:preview_h preview_widget in
  let preview_title_font =
    try Engine.open_font ~size:17 (reader_font_path ())
    with _ -> Engine.open_font ~size:17 Engine.default_font_path
  in
  let preview_body_font =
    try Engine.open_font ~size:13 (reader_font_path ())
    with _ -> Engine.open_font ~size:13 Engine.default_font_path
  in
  let render_preview () =
    let (br, bg, bb) = !bg_rgb_ref in
    let (tr, tg, tb) = !text_rgb_ref in
    let (sr, sg, sb) = !side_rgb_ref in
    let (ar, ag, ab) = !accent_rgb_ref in
    let (or_, og, ob) = c.dc_line in
    let sidebar_w = 108 in
    Sdl_area.clear preview_area;
    Sdl_area.add preview_area ~name:"preview" (fun renderer ->
        let fill (r, g, b) x y w h =
          ignore (Tsdl.Sdl.set_render_draw_color renderer r g b 255);
          let rect = Tsdl.Sdl.Rect.create ~x ~y ~w ~h in
          ignore (Tsdl.Sdl.render_fill_rect renderer (Some rect))
        in
        let draw_text (font : Engine.font) x y text (r, g, b) =
          let color = Tsdl.Sdl.Color.create ~r ~g ~b ~a:255 in
          match Tsdl_ttf.Ttf.render_utf8_blended font.Engine.ttf text color with
          | Ok surface ->
              (match Tsdl.Sdl.create_texture_from_surface renderer surface with
               | Ok tex ->
                   (match Tsdl.Sdl.query_texture tex with
                    | Ok (_, _, (tw, th)) ->
                        let dst = Tsdl.Sdl.Rect.create ~x ~y ~w:tw ~h:th in
                        ignore (Tsdl.Sdl.render_copy renderer tex ~dst)
                    | Error _ -> ());
                   Tsdl.Sdl.destroy_texture tex
               | Error _ -> ());
              Tsdl.Sdl.free_surface surface
          | Error _ -> ()
        in
        let line_color = rgb_mix (ar, ag, ab) (sr, sg, sb) 0.35 in
        let item_bg = rgb_mix (ar, ag, ab) (sr, sg, sb) 0.22 in
        (* 页面背景 + 侧栏/界面背景 *)
        fill (br, bg, bb) 0 0 content_w preview_h;
        fill (sr, sg, sb) 0 0 sidebar_w preview_h;
        fill line_color sidebar_w 0 1 preview_h;
        fill item_bg 4 38 (sidebar_w - 8) 24;
        draw_text preview_body_font 10 10
          (Locale.tr "custom.preview_sidebar") (ar, ag, ab);
        for i = 0 to 2 do
          let label = Locale.tr "custom.preview_item" ^ " " ^ string_of_int (i + 1) in
          draw_text preview_body_font 10 (40 + i * 26) label (ar, ag, ab)
        done;
        (* 正文文字 *)
        let px = sidebar_w + 16 in
        draw_text preview_title_font px 14
          (Locale.tr "custom.preview_title") (tr, tg, tb);
        draw_text preview_body_font px 48
          (Locale.tr "custom.preview_body") (tr, tg, tb);
        (* 强调色按钮与强调线 *)
        let btn_w = 88 and btn_h = 28 and btn_y = 80 in
        fill (ar, ag, ab) px btn_y btn_w btn_h;
        let button_fg =
          if rgb_is_dark (ar, ag, ab) then (255, 255, 255) else (24, 24, 24)
        in
        let button_text = Locale.tr "custom.preview_button" in
        let (tw, th) =
          match Tsdl_ttf.Ttf.size_utf8 preview_body_font.Engine.ttf button_text with
          | Ok (w, h) -> (w, h)
          | Error _ -> (0, 0)
        in
        draw_text preview_body_font
          (px + max 4 ((btn_w - tw) / 2))
          (btn_y + max 2 ((btn_h - th) / 2))
          button_text button_fg;
        fill (ar, ag, ab) px 122 72 3;
        (* 底部状态栏同样使用侧栏背景色 *)
        let status_y = preview_h - 20 in
        fill (sr, sg, sb) 0 status_y content_w 20;
        fill line_color 0 status_y content_w 1;
        draw_text preview_body_font 10 (status_y + 2)
          (Locale.tr "custom.preview_status") (tr, tg, tb);
        (* 预览边框 *)
        ignore (Tsdl.Sdl.set_render_draw_color renderer or_ og ob 255);
        let border = Tsdl.Sdl.Rect.create ~x:0 ~y:0 ~w:content_w ~h:preview_h in
        ignore (Tsdl.Sdl.render_draw_rect renderer (Some border))
      );
    Sdl_area.update preview_area;
    Widget.update preview_widget
  in
  let bg_sw, bg_sw_room = make_swatch custom.Styles.bg_color in
  let text_sw, text_sw_room = make_swatch custom.Styles.text_color in
  let side_sw, side_sw_room = make_swatch custom.Styles.sidebar_bg in
  let accent_sw, accent_sw_room = make_swatch custom.Styles.accent_color in
  let make_color_input initial target_ref swatch =
    make_input
      ~on_change:(fun inp ->
        match parse_hex_color (Input_field.get_text inp) with
        | Some rgb ->
            target_ref := rgb;
            set_swatch swatch rgb;
            render_preview ();
            clear_error ()
        | None -> ())
      initial
  in
  let name_in, name_room =
    make_input ~max_chars:40 ~width:(input_w + swatch_w + 10)
      ~on_change:(fun _ -> clear_error ()) initial_name
  in
  let bg_in, bg_room =
    make_color_input (hex_of_rgb custom.Styles.bg_color) bg_rgb_ref bg_sw
  in
  let text_in, text_room =
    make_color_input (hex_of_rgb custom.Styles.text_color) text_rgb_ref text_sw
  in
  let side_in, side_room =
    make_color_input (hex_of_rgb custom.Styles.sidebar_bg) side_rgb_ref side_sw
  in
  let accent_in, accent_room =
    make_color_input (hex_of_rgb custom.Styles.accent_color) accent_rgb_ref accent_sw
  in
  render_preview ();
  let make_label key =
    Layout.resident ~w:label_w ~h:30
      (Widget.label ~size:14 ~align:Draw.Min
         ~fg:(Draw.opaque c.dc_text) (Locale.tr key))
  in
  let make_row key input_room swatch_room =
    Layout.flat ~name:"custom_color_row" ~sep:10 ~margins:0 ~align:Draw.Min
      [make_label key; input_room; swatch_room]
  in
  let name_row =
    Layout.flat ~name:"custom_name_row" ~sep:10 ~margins:0 ~align:Draw.Min
      [make_label "custom.name"; name_room]
  in
  let rows = [
    name_row;
    make_row "custom.bg" bg_room bg_sw_room;
    make_row "custom.text" text_room text_sw_room;
    make_row "custom.sidebar" side_room side_sw_room;
    make_row "custom.accent" accent_room accent_sw_room;
  ] in
  (* ── 色盘选色 ── *)
  let picker_pair_ref : (Layout.t * Layout.t) option ref = ref None in
  let picker_bounds_ref : (int * int * int * int) option ref = ref None in
  let picker_target_ref = ref Custom_bg in
  let close_picker () =
    (match !picker_pair_ref with
     | Some (popup, screen) ->
         Layout.hide ~duration:0 popup;
         Layout.hide ~duration:0 screen
     | None -> ());
    picker_bounds_ref := None
  in
  let palette_colors = color_palette in
  let palette_cols = 10 in
  let cell = 24 in
  let gap = 4 in
  let palette_rows = Array.length palette_colors / palette_cols in
  let palette_w = palette_cols * cell + (palette_cols - 1) * gap in
  let palette_h = palette_rows * cell + (palette_rows - 1) * gap in
  let apply_palette_color target rgb =
    let inp =
      match target with
      | Custom_bg -> bg_in
      | Custom_text -> text_in
      | Custom_sidebar -> side_in
      | Custom_accent -> accent_in
    in
    close_picker ();
    Input_field.set_text inp (hex_of_rgb rgb)
  in
  let build_picker_popup () : Layout.t =
    let grid_widget =
      Widget.sdl_area ~w:palette_w ~h:palette_h
        ~style:(Style.of_bg (Style.opaque_bg c.dc_card)) ()
    in
    let grid_area = Widget.get_sdl_area grid_widget in
    let grid_room = Layout.resident ~w:palette_w ~h:palette_h grid_widget in
    let (lr, lg, lb) = c.dc_line in
    Sdl_area.clear grid_area;
    Sdl_area.add grid_area ~name:"palette" (fun renderer ->
        Array.iteri (fun i (r, g, b) ->
            let col = i mod palette_cols in
            let row = i / palette_cols in
            let x = col * (cell + gap) in
            let y = row * (cell + gap) in
            let rect = Tsdl.Sdl.Rect.create ~x ~y ~w:cell ~h:cell in
            ignore (Tsdl.Sdl.set_render_draw_color renderer r g b 255);
            ignore (Tsdl.Sdl.render_fill_rect renderer (Some rect));
            ignore (Tsdl.Sdl.set_render_draw_color renderer lr lg lb 255);
            ignore (Tsdl.Sdl.render_draw_rect renderer (Some rect))
          ) palette_colors);
    Sdl_area.update grid_area;
    Widget.add_connection grid_widget
      (Widget.connect_main grid_widget grid_widget
         (fun _ _ ev ->
           let kind = Trigger.event_kind ev in
           let button =
             if kind = `Mouse_button_down
             then Tsdl.Sdl.Event.get ev Tsdl.Sdl.Event.mouse_button_button
             else 0
           in
           if kind = `Finger_down || button = 1 then begin
             let mx, my = Mouse.pointer_pos ev in
             let x = mx - Layout.xpos grid_room in
             let y = my - Layout.ypos grid_room in
             let col = x / (cell + gap) in
             let row = y / (cell + gap) in
             let rx = x - col * (cell + gap) in
             let ry = y - row * (cell + gap) in
             if col >= 0 && col < palette_cols
                && row >= 0 && row < palette_rows
                && rx < cell && ry < cell then begin
               let idx = row * palette_cols + col in
               if idx < Array.length palette_colors then
                 apply_palette_color !picker_target_ref palette_colors.(idx)
             end
           end)
         Trigger.buttons_down);
    let title_room =
      Layout.resident ~w:(palette_w - 74) ~h:26
        (Widget.label ~size:14 ~align:Draw.Min
           ~fg:(Draw.opaque c.dc_text) (Locale.tr "custom.palette_title"))
    in
    let close_btn =
      make_dialog_button ~w:66 ~h:24 ~text:(Locale.tr "font.close")
        ~primary:false ~action:(fun () -> close_picker ())
    in
    let header =
      Layout.flat ~name:"picker_header" ~sep:8 ~margins:0 ~align:Draw.Min
        [title_room; close_btn]
    in
    Layout.tower ~name:"theme_color_picker" ~sep:8 ~hmargin:12 ~vmargin:10
      ~align:Draw.Min ~background:(dialog_card_background c) [
      header; grid_room;
    ]
  in
  let ensure_picker () =
    match !picker_pair_ref with
    | Some pair -> Some pair
    | None ->
        (match !root_layout_ref with
         | None -> None
         | Some root ->
             let popup = build_picker_popup () in
             let screen = Popup.attach ~show:false root popup in
             Layout.disable_resize popup;
             let screen_widget = Layout.widget screen in
             Widget.add_connection screen_widget
               (Widget.connect_main screen_widget screen_widget
                  (fun _ _ ev ->
                    let kind = Trigger.event_kind ev in
                    let button =
                      if kind = `Mouse_button_down
                      then Tsdl.Sdl.Event.get ev Tsdl.Sdl.Event.mouse_button_button
                      else 0
                    in
                    if kind = `Finger_down || button = 1 then begin
                      let x, y =
                        try Mouse.pointer_pos ev with _ -> Mouse.pos ()
                      in
                      match !picker_bounds_ref with
                      | Some (bx, by, bw, bh)
                        when x >= bx && x <= bx + bw && y >= by && y <= by + bh -> ()
                      | Some _ -> close_picker ()
                      | None -> ()
                    end)
                  Trigger.buttons_down);
             let pair = (popup, screen) in
             picker_pair_ref := Some pair;
             Some pair)
  in
  let open_picker target =
    Input_field.clear_active ();
    match ensure_picker () with
    | None -> ()
    | Some (popup, screen) ->
        close_picker ();
        picker_target_ref := target;
        Layout.show ~duration:0 screen;
        Layout.show ~duration:0 popup;
        (match !root_layout_ref with
         | Some root ->
             let rw = Layout.width root in
             let rh = Layout.height root in
             let pw = Layout.width popup in
             let ph = Layout.height popup in
             let px = max 8 ((rw - pw) / 2) in
             let py = max 8 ((rh - ph) / 2) in
             Layout.setx popup px;
             Layout.sety popup py;
             picker_bounds_ref := Some (px, py, pw, ph);
             (try Bogue__B_layout.update_current_geom (Obj.magic popup) with _ -> ())
         | None -> ())
  in
  let connect_swatch target sw =
    Widget.add_connection sw
      (Widget.connect_main sw sw
         (fun _ _ ev ->
           let kind = Trigger.event_kind ev in
           let button =
             if kind = `Mouse_button_down
             then Tsdl.Sdl.Event.get ev Tsdl.Sdl.Event.mouse_button_button
             else 0
           in
           if kind = `Finger_down || button = 1 then open_picker target)
         Trigger.buttons_down)
  in
  connect_swatch Custom_bg bg_sw;
  connect_swatch Custom_text text_sw;
  connect_swatch Custom_sidebar side_sw;
  connect_swatch Custom_accent accent_sw;
  let destroy_picker () =
    close_picker ();
    (match !picker_pair_ref, !root_layout_ref with
     | Some (popup, screen), Some root ->
         (try
            let rooms = Layout.get_rooms root in
            let same_room a b =
              Bogue__B_layout.equal
                (Obj.magic a : Bogue__B_layout.room)
                (Obj.magic b : Bogue__B_layout.room)
            in
            let kept =
              List.filter (fun r ->
                  not (same_room r popup) && not (same_room r screen)) rooms
            in
            Layout.set_rooms root ~sync:false kept
          with _ -> ())
     | _ -> ());
    picker_pair_ref := None
  in
  let on_ok () =
    let name = String.trim (Input_field.get_text name_in) in
    if name = "" then begin
      Widget.set_text error_label (Locale.tr "custom.error_name");
      Widget.update error_label
    end else
      match parse_hex_color (Input_field.get_text bg_in),
            parse_hex_color (Input_field.get_text text_in),
            parse_hex_color (Input_field.get_text side_in),
            parse_hex_color (Input_field.get_text accent_in) with
      | Some bg, Some text, Some side, Some accent ->
          let th : Styles.theme =
            { Styles.bg_color = bg;
              text_color = text;
              accent_color = accent;
              sidebar_bg = side;
              statusbar_bg = side;
              highlight_colors =
                (Styles.get_custom_theme ()).Styles.highlight_colors }
          in
          let entry = Styles.upsert_custom_theme ~name th in
          save_theme_file ~name:entry.Styles.ct_name entry.Styles.ct_theme;
          (match !db_ref with
           | Some db -> save_custom_themes db
           | None -> ());
          close_modal ();
          set_theme_now `Custom
      | _ ->
          Widget.set_text error_label (Locale.tr "custom.error");
          Widget.update error_label
  in
  let on_import () =
    close_modal ();
    File_dialog.open_theme_dialog
      ~theme:(current_theme_mode ())
      ~initial_dir:(custom_theme_file_dir ())
      ~on_open:(fun path ->
        match read_theme_file path with
        | Some (name, th) ->
            let entry = Styles.upsert_custom_theme ~name th in
            save_theme_file ~name:entry.Styles.ct_name entry.Styles.ct_theme;
            (match !db_ref with
             | Some db -> save_custom_themes db
             | None -> ());
            set_theme_now `Custom
        | None ->
            show_info_dialog (Locale.tr "custom.import_error"))
      ()
  in
  let import_btn =
    make_dialog_button ~w:86 ~h:30 ~text:(Locale.tr "custom.import")
      ~primary:false ~action:on_import
  in
  let ok_btn =
    make_dialog_button ~w:96 ~h:30 ~text:(Locale.tr "custom.ok")
      ~primary:true ~action:on_ok
  in
  let cancel_btn =
    make_dialog_button ~w:96 ~h:30 ~text:(Locale.tr "custom.cancel")
      ~primary:false ~action:(fun () -> close_modal ())
  in
  let footer =
    Layout.flat ~name:"custom_footer" ~sep:8 ~margins:0 [
      import_btn;
      Layout.empty ~w:(content_w - 86 - 96 - 96 - 24) ~h:30 ();
      cancel_btn;
      ok_btn;
    ]
  in
  let title =
    Layout.resident ~w:content_w ~h:26
      (Widget.label ~size:18 ~align:Draw.Min
         ~fg:(Draw.opaque c.dc_text) (Locale.tr "custom.title"))
  in
  let hint =
    Layout.resident ~w:content_w ~h:20
      (Widget.label ~size:12 ~align:Draw.Min
         ~fg:(Draw.opaque c.dc_muted) (Locale.tr "custom.hint"))
  in
  let error_room =
    Layout.resident ~w:content_w ~h:20 error_label
  in
  let popup =
    Layout.tower ~name:"custom_theme_popup" ~sep:10 ~hmargin:20 ~vmargin:16
      ~align:Draw.Min ~background:(dialog_card_background c) [
      title;
      dialog_separator ~w:content_w ~color:c.dc_line;
      hint;
      preview_room;
      Layout.tower ~name:"custom_rows" ~sep:8 ~margins:0 rows;
      error_room;
      footer;
    ]
  in
  show_modal ~on_close:destroy_picker popup

let select_custom_theme (id : int) =
  match Styles.find_custom_theme id with
  | Some _ ->
      Styles.set_active_custom_theme id;
      set_theme_now `Custom
  | None -> ()

(** 管理/删除自定义主题视图：仅列出用户创建的自定义主题，默认主题不可删除 *)
let show_manage_custom_themes_dialog () =
  let open Bogue in
  let c = dialog_colors () in
  let content_w = 420 in
  let themes = Styles.get_custom_themes () in
  let rows =
    if themes = [] then
      [ Layout.resident ~w:content_w ~h:60
          (Widget.label ~size:13 ~align:Draw.Min
             ~fg:(Draw.opaque c.dc_muted) (Locale.tr "manage.empty")) ]
    else
      List.map (fun (e : Styles.custom_theme_entry) ->
        let lbl =
          Layout.resident ~w:(content_w - 90) ~h:32
            (Widget.label ~size:14 ~align:Draw.Min
               ~fg:(Draw.opaque c.dc_text) e.Styles.ct_name)
        in
        let del_btn =
          make_dialog_button ~w:78 ~h:28
            ~text:(Locale.tr "manage.delete") ~primary:false
            ~action:(fun () ->
              let was_active =
                Styles.get_active_custom_id () = Some e.Styles.ct_id
              in
              ignore (Styles.delete_custom_theme e.Styles.ct_id);
              delete_theme_file e.Styles.ct_name;
              (match !db_ref with
               | Some db -> save_custom_themes db
               | None -> ());
              close_modal ();
              if was_active && current_theme_mode () = `Custom then
                set_theme_now `Light
              else
                !do_refresh_menubar ())
        in
        Layout.flat ~name:"manage_row" ~sep:10 ~margins:0 ~align:Draw.Center
          [lbl; del_btn]
      ) themes
  in
  let content = Layout.tower ~name:"manage_list" ~sep:6 ~margins:4 rows in
  let clip_h = min 300 (max 80 (List.length rows * 40)) in
  let clip =
    Layout.make_clip ~w:content_w ~h:clip_h ~scrollbar:(List.length rows > 6)
      content
  in
  let title =
    Layout.resident ~w:content_w ~h:26
      (Widget.label ~size:18 ~align:Draw.Min
         ~fg:(Draw.opaque c.dc_text) (Locale.tr "manage.title"))
  in
  let close_btn =
    make_dialog_button ~w:96 ~h:30 ~text:(Locale.tr "manage.close")
      ~primary:true ~action:(fun () -> close_modal ())
  in
  let footer =
    Layout.flat ~name:"manage_footer" ~sep:0 ~margins:0 [
      Layout.empty ~w:(content_w - 96) ~h:30 ();
      close_btn;
    ]
  in
  let popup =
    Layout.tower ~name:"manage_custom_popup" ~sep:10 ~hmargin:20 ~vmargin:16
      ~align:Draw.Min ~background:(dialog_card_background c) [
      title;
      dialog_separator ~w:content_w ~color:c.dc_line;
      clip;
      footer;
    ]
  in
  show_modal popup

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

let build_layout (kernel : Kernel.t) (state : window_state) : Bogue.Layout.t =
  let open Bogue in
  (* 默认书本内容区按 A4 纸高宽比（297:210）设置：560×792 精确满足 297/210 *)
  let default_reader_w = 560 in
  let default_reader_h =
    int_of_float (float default_reader_w *. 297. /. 210. +. 0.5)
  in
  (* 视图菜单切换目录栏/笔记栏显示：具体实现在 apply_window_layout 之后绑定 *)
  (* ── 菜单回调 ── *)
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
    let book = make_book_handle path in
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
    do_full_layout ~book_changed:true ();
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
    refresh_tab_after_open ~tab_id path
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
             let ok = save_surface_bmp surf path in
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
             let ok = save_surface_bmp surf path in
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
                         refresh_page_highlights ();
                         refresh_page_notes ();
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
                    refresh_page_highlights ();
                    refresh_page_notes ();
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
    on_import_notes = (fun () ->
      match !kernel_ref with
      | Some k ->
          (match (Kernel.get_ctx k).Plugin_intf.current_book with
           | Some book ->
               let dir = Filename.dirname book.Plugin_intf.file_path in
               let initial_dir =
                 if dir <> "" && Sys.file_exists dir && Sys.is_directory dir
                 then dir
                 else get_last_dir ()
               in
               File_dialog.open_notes_dialog
                 ~theme:(current_theme_mode ())
                 ~initial_dir
                 ~on_open:import_notes_markdown ()
           | None -> show_info_dialog (Locale.tr "export.no_book"))
      | None -> show_info_dialog (Locale.tr "export.no_book"));
    on_export_notes = (fun () -> export_notes_markdown ());
    on_export_notes_pdf = (fun () -> export_notes_pdf ());
    on_export_page_image = (fun () -> export_current_page_image ());
    on_export_page_text = (fun () -> export_current_page_text ());
    on_print_pages = (fun () -> print_pages ());
    on_print_notes = (fun () -> print_notes_highlights ());
    on_show_doc_properties = (fun () -> show_document_properties ());
    on_close = (fun () ->
        !save_ui_state_ref ();
        (try save_current_anchor () with _ -> ());
        Kernel.shutdown kernel; exit 0);
    on_switch_lang = (fun lang ->
        Locale.set_lang lang;
        reset_selection_menu ();
        (match !db_ref with Some d ->
           Db.save_setting d "language" (Locale.lang_to_string lang)
         | None -> ());
        !do_refresh_menubar ();
        !do_refresh_toolbar ();
        (try !refresh_tabs_bar_ref () with _ -> ());
        refresh_statusbar ();
        refresh_toc ();
        !refresh_notes_ref ());
    on_set_theme = (fun theme -> set_theme_now theme);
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
    on_show_help = (fun () -> show_help_dialog ());
    on_show_about = (fun () -> show_about_dialog ());
    on_show_classroom_pending = (fun () -> show_classroom_pending_dialog ());
    on_toggle_menubar = (fun () -> !toggle_menubar_ref ());
    on_toggle_fullscreen = (fun () -> !toggle_fullscreen_ref ());
    on_toggle_toc = (fun () -> !toggle_sidebar_ref `Left);
    on_toggle_notes = (fun () -> !toggle_sidebar_ref `Right);
    on_toggle_toolbar = (fun () -> !toggle_toolbar_ref ());
    on_toggle_statusbar = (fun () -> !toggle_statusbar_ref ());
    on_toggle_tabs = (fun () -> !toggle_tabs_ref ());
    is_tabs_visible = (fun () -> state.tabs_visible);
    on_toggle_zen = (fun () -> !toggle_zen_ref ());
    is_zen = (fun () -> !zen_mode_ref);
    on_show_search = (fun () -> open_search ());
    on_search_next = (fun () -> search_next ());
    on_search_prev = (fun () -> search_prev ());
    on_close_search = (fun () -> close_search ());
    on_toggle_bookmark = (fun () -> toggle_bookmark_current_page ());
    on_show_bookmarks = (fun () ->
      if current_book_id () = "" then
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
    get_last_dir;
    get_home = (fun () -> try Sys.getenv "HOME" with Not_found -> "/");
  } in
  menu_cbs_ref := Some menu_cbs;

  (* ── 第一行：菜单 ── *)
  let menu = Menubar.build_menubar menu_cbs in
  menubar_ref := Some menu;
  topbar_ref := Some menu;

  (* ── 第二行：工具栏（Windows 风格，控件紧凑左对齐；宽度足够单行，否则两行） ── *)
  let toolbar =
    Menubar.build_top_toolbar ~theme:(current_theme_mode ())
      ~available_width:!toolbar_width_ref () in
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
            ~available_width ()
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

  (* ── 标签拖动重排 / 拖出新窗口 ── *)
  let tab_drag_state_ref : (int * int * int * bool) option ref = ref None in
  let tab_drag_timer_ref : Timeout.t option ref = ref None in
  let tab_drag_suppress_click_ref : bool ref = ref false in
  let tab_dragging_id_ref : int option ref = ref None in
  let tabs_bar_bounds_ref : (int * (int * int)) list ref = ref [] in
  let tabs_bar_top_ref : int ref = ref 0 in
  let tabs_bar_width_ref = ref 1200 in
  let tabs_bar_h_ref = ref 0 in
  let tab_drag_ghost_ref : (Layout.t * Layout.t) option ref =
    ref None
  in
  let tab_drag_ghost_widget_ref : Widget.t option ref = ref None in
  let tab_drag_ghost_geom_ref : (int * int * int * int) option ref = ref None in
  let tab_drag_left_pressed () =
    let m, _ = Tsdl.Sdl.get_mouse_state () in
    Int32.logand m Tsdl.Sdl.Button.lmask = Tsdl.Sdl.Button.lmask
  in
  let reorder_tab_to_index (id : int) (target_idx : int) =
    let tabs = !reader_tabs_ref in
    let rec remove acc = function
      | [] -> (List.rev acc, None)
      | (t : reader_tab) :: rest ->
          if t.tab_id = id then (List.rev_append acc rest, Some t)
          else remove (t :: acc) rest
    in
    let rest, moved = remove [] tabs in
    match moved with
    | None -> ()
    | Some t ->
        let target_idx = max 0 (min target_idx (List.length rest)) in
        let rec insert i acc = function
          | xs when i <= 0 -> List.rev_append acc (t :: xs)
          | [] -> List.rev (t :: acc)
          | x :: xs -> insert (i - 1) (x :: acc) xs
        in
        reader_tabs_ref := insert target_idx [] rest;
        save_open_tabs_state ()
  in
  (* 拖动标签越过相邻标签中线时移动一步；一次跨多格会在后续轮询中继续移动 *)
  let apply_tab_drag_reorder (id : int) (x : int) : bool =
    let arr = Array.of_list !tabs_bar_bounds_ref in
    let n = Array.length arr in
    let cur = ref (-1) in
    Array.iteri (fun i (tid, _) -> if tid = id then cur := i) arr;
    if !cur < 0 then false
    else begin
      let target = ref !cur in
      if !cur < n - 1 then begin
        let (_, (nx0, nx1)) = arr.(!cur + 1) in
        if x >= (nx0 + nx1) / 2 then target := !cur + 1
      end;
      if !target = !cur && !cur > 0 then begin
        let (_, (px0, px1)) = arr.(!cur - 1) in
        if x <= (px0 + px1) / 2 then target := !cur - 1
      end;
      if !target <> !cur then begin
        reorder_tab_to_index id !target;
        true
      end else false
    end
  in
  (* 指针离开标签栏区域即视为拖出：松开后在新窗口中打开该标签书籍 *)
  let tab_drag_pointer_outside (x : int) (y : int) : bool =
    let m = 12 in
    y < !tabs_bar_top_ref - m
    || y > !tabs_bar_top_ref + !tabs_bar_h_ref + m
    || x < -m
    || x > !tabs_bar_width_ref + m
  in
  (* 当前窗口左上角的逻辑屏幕坐标（与保存的 window_x/window_y 同一坐标系） *)
  let own_window_logical_pos () =
    match !root_layout_ref with
    | None -> (0, 0)
    | Some root ->
        (match Layout.window_opt root with
         | Some win ->
             if !custom_titlebar_active_ref then
               (get_window_pos_x (), get_window_pos_y ())
             else Tsdl.Sdl.get_window_position win
         | None -> (0, 0))
  in
  let tab_drag_ghost_size_for (id : int) : int * int =
    let w =
      match List.find_opt (fun (tid, _) -> tid = id) !tabs_bar_bounds_ref with
      | Some (_, (x0, x1)) -> max 64 (min 220 (x1 - x0))
      | None -> 120
    in
    (w, 26)
  in
  let destroy_tab_drag_ghost () =
    (match !tab_drag_ghost_ref with
     | Some (popup, screen) ->
         (try Layout.hide ~duration:0 popup with _ -> ());
         (try Layout.hide ~duration:0 screen with _ -> ());
         (match !root_layout_ref with
          | Some root ->
              (try
                 let rooms = Layout.get_rooms root in
                 let same_room a b =
                   Bogue__B_layout.equal
                     (Obj.magic a : Bogue__B_layout.room)
                     (Obj.magic b : Bogue__B_layout.room)
                 in
                 let kept =
                   List.filter (fun r ->
                       not (same_room r popup) && not (same_room r screen))
                     rooms
                 in
                 Layout.set_rooms root ~sync:false kept
               with _ -> ())
          | None -> ())
     | None -> ());
    tab_drag_ghost_ref := None;
    tab_drag_ghost_widget_ref := None;
    tab_drag_ghost_geom_ref := None
  in
  let ensure_tab_drag_ghost (id : int) =
    if !tab_drag_ghost_ref = None then
      match !root_layout_ref, tab_by_id id with
      | Some root, Some tab ->
          let theme_mode = current_theme_mode () in
          let theme = Styles.get_theme theme_mode in
          let bar_bg = chrome_bg_rgb () in
          let drag_bg = rgb_mix theme.Styles.accent_color bar_bg 0.52 in
          let text_rgb = theme.Styles.text_color in
          let gw, gh = tab_drag_ghost_size_for id in
          let font = Lazy.force search_result_font in
          let title_text =
            truncate_single_line font ~max_w:(max 8 (gw - 14)) tab.tab_title
          in
          let label =
            Widget.label ~size:12 ~align:Draw.Min
              ~fg:(Draw.opaque text_rgb) title_text
          in
          let label_room =
            Layout.resident ~w:gw ~h:gh label
          in
          let bg_color = Draw.set_alpha 215 drag_bg in
          let popup =
            Layout.tower ~name:"tab_drag_ghost" ~sep:0 ~margins:0
              ~align:Draw.Min ~background:(Layout.color_bg bg_color)
              [label_room]
          in
          Layout.set_shadow popup
            (Some (Style.mk_shadow ~offset:(2, 4) ~size:4 ~width:10
                     ~radius:2 ()));
          let screen = Popup.attach ~show:false root popup in
          Layout.disable_resize popup;
          Layout.disable_resize screen;
          tab_drag_ghost_ref := Some (popup, screen);
          tab_drag_ghost_widget_ref := Some label
      | _ -> ()
  in
  let update_tab_drag_ghost (id : int) (x : int) (y : int) =
    ensure_tab_drag_ghost id;
    let gw, gh = tab_drag_ghost_size_for id in
    let root_w, root_h =
      match !root_layout_ref with
      | Some r -> (Layout.width r, Layout.height r)
      | None -> (1000, 800)
    in
    let gx = max 0 (min (max 0 (root_w - gw)) (x - gw / 2)) in
    let gy = max 0 (min (max 0 (root_h - gh)) (y - 12)) in
    let first = !tab_drag_ghost_geom_ref = None in
    tab_drag_ghost_geom_ref := Some (gx, gy, gw, gh);
    match !tab_drag_ghost_ref with
    | Some (popup, screen) ->
        (try Layout.setx popup gx with _ -> ());
        (try Layout.sety popup gy with _ -> ());
        if first then begin
          (try Layout.show ~duration:0 screen with _ -> ());
          (try Layout.show ~duration:0 popup with _ -> ())
        end;
        (match !tab_drag_ghost_widget_ref with
         | Some w -> (try Widget.update w with _ -> ())
         | None -> ())
    | None -> ()
  in
  (* 拖出新窗口的落点：与虚拟影子同一位置换算为逻辑屏幕坐标并限制在屏幕内 *)
  let tab_drag_new_window_pos (id : int) (x : int) (y : int)
      : (int * int) option =
    match !root_layout_ref with
    | None -> None
    | Some root ->
        let win_opt = Layout.window_opt root in
        let win_x, win_y = own_window_logical_pos () in
        let root_w = max 1 (Layout.width root) in
        let root_h = max 1 (Layout.height root) in
        let scale_x, scale_y =
          match win_opt with
          | Some win ->
              let sw, sh = Tsdl.Sdl.get_window_size win in
              (max 0.01 (float (max 1 sw) /. float root_w),
               max 0.01 (float (max 1 sh) /. float root_h))
          | None -> (1.0, 1.0)
        in
        let gw, _ = tab_drag_ghost_size_for id in
        let desired_x = win_x + x - gw / 2 in
        let desired_y = win_y + y - 12 in
        let bounds =
          let n =
            match Tsdl.Sdl.get_num_video_displays () with
            | Ok n -> n
            | Error _ -> 0
          in
          let rec collect i acc =
            if i >= n then List.rev acc
            else
              match Tsdl.Sdl.get_display_bounds i with
              | Ok r ->
                  let rx = Tsdl.Sdl.Rect.x r and ry = Tsdl.Sdl.Rect.y r
                  and rw = Tsdl.Sdl.Rect.w r and rh = Tsdl.Sdl.Rect.h r in
                  let lx = int_of_float (Float.round (float rx /. scale_x)) in
                  let ly = int_of_float (Float.round (float ry /. scale_y)) in
                  let lw = int_of_float (Float.round (float rw /. scale_x)) in
                  let lh = int_of_float (Float.round (float rh /. scale_y)) in
                  collect (i + 1)
                    ((lx, ly, max root_w lw, max root_h lh) :: acc)
              | Error _ -> collect (i + 1) acc
          in
          collect 0 []
        in
        let contains (bx, by, bw, bh) =
          desired_x >= bx && desired_x <= bx + bw
          && desired_y >= by && desired_y <= by + bh
        in
        let bx, by, bw, bh =
          match bounds with
          | [] ->
              (0, 0, max root_w (desired_x + root_w),
               max root_h (desired_y + root_h))
          | first :: _ ->
              (match List.find_opt contains bounds with
               | Some b -> b
               | None -> first)
        in
        let nx = max bx (min (max bx (bx + bw - root_w)) desired_x) in
        let ny = max by (min (max by (by + bh - root_h)) desired_y) in
        Some (nx, ny)
  in
  (* 跨窗口标签合并：每个窗口在数据目录发布自己的标签栏屏幕区域，并轮询发给自己的合并请求 *)
  let window_presence_last_write_ref = ref 0.0 in
  let window_presence_last_geom_ref = ref (-1, -1, -1, -1) in
  let update_window_presence () =
    match !root_layout_ref with
    | None -> ()
    | Some root ->
        let win_x, win_y = own_window_logical_pos () in
        let root_w = max 1 (Layout.width root) in
        let tab_h = max 1 !tabs_bar_h_ref in
        let geom = (win_x, win_y + !tabs_bar_top_ref, root_w, tab_h) in
        let now = Unix.gettimeofday () in
        if geom <> !window_presence_last_geom_ref
           || now -. !window_presence_last_write_ref >= 0.8 then begin
          let tx, ty, tw, th = geom in
          let json =
            Yojson.Basic.to_string
              (`Assoc [
                  ("ts", `Float now);
                  ("tab_x", `Int tx);
                  ("tab_y", `Int ty);
                  ("tab_w", `Int tw);
                  ("tab_h", `Int th);
                ])
          in
          (try write_file_atomic (window_presence_file_for (Unix.getpid ())) json
           with _ -> ());
          window_presence_last_geom_ref := geom;
          window_presence_last_write_ref := now
        end
  in
  let find_tab_drop_target (global_x : int) (global_y : int) : int option =
    let data_dir = Engine.get_data_dir () in
    let my_pid = Unix.getpid () in
    let now = Unix.gettimeofday () in
    let starts_with p s =
      String.length s >= String.length p
      && String.sub s 0 (String.length p) = p
    in
    let ends_with p s =
      String.length s >= String.length p
      && String.sub s (String.length s - String.length p) (String.length p) = p
    in
    let find_pid name =
      let pre = "window_presence_" and suf = ".json" in
      if starts_with pre name && ends_with suf name then
        let mid =
          String.sub name (String.length pre)
            (String.length name - String.length pre - String.length suf)
        in
        int_of_string_opt mid
      else None
    in
    let best = ref None in
    (try
       Array.iter (fun name ->
         match find_pid name with
         | Some pid when pid <> my_pid ->
             let p = Filename.concat data_dir name in
             (try
                if Sys.file_exists p then begin
                  let ic = open_in_bin p in
                  let len = in_channel_length ic in
                  let raw = really_input_string ic len in
                  close_in ic;
                  match Yojson.Basic.from_string raw with
                  | `Assoc fields ->
                      let fnum k =
                        match List.assoc_opt k fields with
                        | Some (`Float f) -> Some f
                        | Some (`Int i) -> Some (float_of_int i)
                        | _ -> None
                      in
                      let inum k =
                        match List.assoc_opt k fields with
                        | Some (`Int i) -> Some i
                        | Some (`Float f) -> Some (int_of_float f)
                        | _ -> None
                      in
                      (match fnum "ts", inum "tab_x", inum "tab_y",
                             inum "tab_w", inum "tab_h" with
                       | Some ts, Some tx, Some ty, Some tw, Some th
                         when now -. ts < 3.0 ->
                           let m = 6 in
                           if global_x >= tx - m && global_x <= tx + tw + m
                              && global_y >= ty - m && global_y <= ty + th + m
                           then
                             (match !best with
                              | None -> best := Some (pid, ts)
                              | Some (_, old_ts) when ts > old_ts ->
                                  best := Some (pid, ts)
                              | _ -> ())
                       | _ -> ())
                  | _ -> ()
                end
              with _ -> ())
         | _ -> ()) (Sys.readdir data_dir)
     with _ -> ());
    match !best with Some (pid, _) -> Some pid | None -> None
  in
  let poll_tab_merge_request () =
    let req = window_merge_request_file_for (Unix.getpid ()) in
    if Sys.file_exists req then begin
      let raw =
        try
          let ic = open_in_bin req in
          let len = in_channel_length ic in
          let s = really_input_string ic len in
          close_in ic;
          Some s
        with _ -> None
      in
      (match raw with
       | Some raw ->
           let parsed =
             try
               match Yojson.Basic.from_string raw with
               | `Assoc fields ->
                   let path =
                     match List.assoc_opt "path" fields with
                     | Some (`String s) -> Some s
                     | _ -> None
                   in
                   let ts =
                     match List.assoc_opt "ts" fields with
                     | Some (`Float f) -> f
                     | Some (`Int i) -> float_of_int i
                     | _ -> 0.0
                   in
                   (match path with Some p -> Some (p, ts) | None -> None)
               | _ -> None
             with _ -> None
           in
           (try Sys.remove req with _ -> ());
           (match parsed with
            | Some (path, ts) when Unix.gettimeofday () -. ts < 5.0 ->
                let path = normalize_path path in
                if Sys.file_exists path && not (Sys.is_directory path) then
                  (try open_path_in_new_tab path with _ -> ())
            | _ -> ())
       | None -> ())
    end
  in
  let write_merge_request (target_pid : int) (path : string)
      (global_x : int) (global_y : int) : bool =
    let req = window_merge_request_file_for target_pid in
    let json =
      Yojson.Basic.to_string
        (`Assoc [
            ("path", `String path);
            ("x", `Int global_x);
            ("y", `Int global_y);
            ("ts", `Float (Unix.gettimeofday ()));
            ("source_pid", `Int (Unix.getpid ()));
          ])
    in
    try
      write_file_atomic req json;
      true
    with _ -> false
  in
  let wait_merge_request_consumed (target_pid : int) : bool =
    let req = window_merge_request_file_for target_pid in
    let deadline = Unix.gettimeofday () +. 1.0 in
    let rec loop () =
      if not (Sys.file_exists req) then true
      else if Unix.gettimeofday () >= deadline then false
      else begin
        (try Unix.sleepf 0.02 with _ -> ());
        loop ()
      end
    in
    loop ()
  in
  window_presence_poll_ref := (fun () ->
    (try update_window_presence () with _ -> ());
    (try poll_tab_merge_request () with _ -> ()));
  let detach_tab_to_new_window (id : int) (drop_x : int) (drop_y : int) =
    match tab_by_id id with
    | None -> ()
    | Some tab ->
        let tabs = !reader_tabs_ref in
        let count = List.length tabs in
        let save_active_state () =
          (try save_current_anchor () with _ -> ());
          (try save_pdf_view_state () with _ -> ())
        in
        let pos_opt = tab_drag_new_window_pos id drop_x drop_y in
        let spawn_for_tab () =
          match pos_opt with
          | Some (x, y) ->
              spawn_new_window ~path:tab.tab_path ~window_pos:(x, y) ()
          | None -> spawn_new_window ~path:tab.tab_path ()
        in
        if count <= 1 then begin
          save_active_state ();
          if spawn_for_tab () then begin
            save_open_tabs_state ();
            Trigger.push_quit ()
          end else
            !refresh_tabs_bar_ref ()
        end else begin
          let idx =
            let rec find i = function
              | [] -> -1
              | (t : reader_tab) :: rest ->
                  if t.tab_id = id then i else find (i + 1) rest
            in
            find 0 tabs
          in
          let was_active = id = !active_tab_id_ref in
          if was_active then save_active_state ();
          if spawn_for_tab () then begin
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
          end else
            !refresh_tabs_bar_ref ()
        end
  in
  (* 把标签合并到另一个窗口的标签栏：写入请求并等待目标窗口接收后移除源标签/关闭单标签窗口 *)
  let merge_tab_into_window (id : int) (target_pid : int)
      (drop_x : int) (drop_y : int) =
    match tab_by_id id with
    | None -> ()
    | Some tab ->
        let was_active = id = !active_tab_id_ref in
        let save_active_state () =
          (try save_current_anchor () with _ -> ());
          (try save_pdf_view_state () with _ -> ())
        in
        if was_active then save_active_state ();
        let wx, wy = own_window_logical_pos () in
        if write_merge_request target_pid tab.tab_path (wx + drop_x) (wy + drop_y)
        then begin
          let accepted = wait_merge_request_consumed target_pid in
          if not accepted then
            (try Sys.remove (window_merge_request_file_for target_pid)
             with _ -> ());
          if accepted then begin
            let tabs = !reader_tabs_ref in
            let count = List.length tabs in
            if count <= 1 then begin
              save_open_tabs_state ();
              Trigger.push_quit ()
            end else begin
              let idx =
                let rec find i = function
                  | [] -> -1
                  | (t : reader_tab) :: rest ->
                      if t.tab_id = id then i else find (i + 1) rest
                in
                find 0 tabs
              in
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
          end else
            !refresh_tabs_bar_ref ()
        end else
          !refresh_tabs_bar_ref ()
  in
  let rec tab_drag_tick () =
    tab_drag_timer_ref := None;
    match !tab_drag_state_ref with
    | None -> ()
    | Some (id, start_x, start_y, moved) ->
        let x, y = Mouse.pos () in
        let pressed = tab_drag_left_pressed () in
        let moved =
          moved
          || Float.abs (float_of_int (x - start_x)) > 6.0
          || Float.abs (float_of_int (y - start_y)) > 6.0
        in
        if pressed then begin
          if moved then begin
            tab_drag_suppress_click_ref := true;
            let highlight_changed = !tab_dragging_id_ref <> Some id in
            if highlight_changed then tab_dragging_id_ref := Some id;
            update_tab_drag_ghost id x y;
            let reordered =
              if tab_drag_pointer_outside x y then false
              else apply_tab_drag_reorder id x
            in
            tab_drag_state_ref := Some (id, start_x, start_y, moved);
            if highlight_changed || reordered then
              !refresh_tabs_bar_ref ()
          end;
          tab_drag_timer_ref := Some (Timeout.add 16 tab_drag_tick)
        end else begin
          tab_drag_state_ref := None;
          let had_highlight = !tab_dragging_id_ref <> None in
          let outside = tab_drag_pointer_outside x y in
          tab_dragging_id_ref := None;
          destroy_tab_drag_ghost ();
          if moved then begin
            tab_drag_suppress_click_ref := true;
            if outside then begin
              let wx, wy = own_window_logical_pos () in
              match find_tab_drop_target (wx + x) (wy + y) with
              | Some target_pid -> merge_tab_into_window id target_pid x y
              | None -> detach_tab_to_new_window id x y
            end else begin
              ignore (apply_tab_drag_reorder id x);
              save_open_tabs_state ();
              !refresh_tabs_bar_ref ()
            end
          end else if had_highlight then
            !refresh_tabs_bar_ref ()
        end
  in
  let start_tab_drag (id : int) (x : int) (y : int) =
    tab_drag_suppress_click_ref := false;
    destroy_tab_drag_ghost ();
    (match !tab_drag_timer_ref with
     | Some t -> Timeout.cancel t; tab_drag_timer_ref := None
     | None -> ());
    tab_drag_state_ref := Some (id, x, y, false);
    tab_drag_timer_ref := Some (Timeout.add 16 tab_drag_tick)
  in

  (* ── 多标签页栏 ── *)
  let build_tabs_bar ~(width : int) () : Layout.t =
    let theme_mode = current_theme_mode () in
    let theme = Styles.get_theme theme_mode in
    let bar_bg = chrome_bg_rgb () in
    let line_rgb = chrome_line_rgb () in
    let active_bg = rgb_mix theme.Styles.accent_color bar_bg 0.28 in
    let active_hover = rgb_mix theme.Styles.accent_color bar_bg 0.36 in
    let active_press = rgb_mix theme.Styles.accent_color bar_bg 0.45 in
    let inactive_bg = rgb_mix theme.Styles.sidebar_bg bar_bg 0.65 in
    let hover_bg = rgb_mix theme.Styles.accent_color bar_bg 0.14 in
    let drag_bg = rgb_mix theme.Styles.accent_color bar_bg 0.52 in
    let drag_border = theme.Styles.accent_color in
    let text_rgb = theme.Styles.text_color in
    let muted_rgb = rgb_mix text_rgb bar_bg 0.45 in
    let tabs = !reader_tabs_ref in
    let n = List.length tabs in
    let plus_w = 28 in
    let gap = 3 in
    let avail = max 120 (width - 12 - plus_w) in
    let tab_w =
      if n <= 0 then 0
      else max 56 (min 170 ((avail - gap * max 0 (n - 1)) / n))
    in
    let close_w = if n > 1 then 20 else 0 in
    let title_w = max 24 (tab_w - close_w - 4) in
    let tab_room_w = title_w + close_w in
    let bounds =
      let x = ref 4 in
      List.map (fun (tab : reader_tab) ->
        let b = (tab.tab_id, (!x, !x + tab_room_w)) in
        x := !x + tab_room_w + gap;
        b) tabs
    in
    tabs_bar_bounds_ref := bounds;
    let make_tab (tab : reader_tab) =
      let active = tab.tab_id = !active_tab_id_ref in
      let dragging = !tab_dragging_id_ref = Some tab.tab_id in
      let bg =
        if dragging then drag_bg
        else if active then active_bg
        else inactive_bg
      in
      let fg = if active || dragging then text_rgb else muted_rgb in
      let title_text =
        let font = Lazy.force search_result_font in
        truncate_single_line font ~max_w:(max 8 (title_w - 10)) tab.tab_title
      in
      let title_lbl =
        Widget.label ~size:12 ~align:Draw.Min ~fg:(Draw.opaque fg) title_text
      in
      let title_btn =
        Widget.button ~kind:Button.Trigger
          ~label:(Widget.get_label title_lbl)
          ~bg_on:(Style.opaque_bg
                    (if dragging then drag_bg
                     else if active then active_press else hover_bg))
          ~bg_off:(Style.opaque_bg bg)
          ~bg_over:(Some (Style.opaque_bg
                            (if dragging then drag_bg
                             else if active then active_hover else hover_bg)))
          ~border_color:(Draw.opaque (if dragging then drag_border else line_rgb))
          ~action:(fun _ ->
            if not !tab_drag_suppress_click_ref then switch_tab_to tab.tab_id)
          ""
      in
      Widget.add_connection title_btn
        (Widget.connect_main title_btn title_btn
           (fun _ _ ev ->
             match Trigger.event_kind ev with
             | `Mouse_button_down
               when Tsdl.Sdl.Event.get ev Tsdl.Sdl.Event.mouse_button_button = 1 ->
                 let x, y = Mouse.pos () in
                 start_tab_drag tab.tab_id x y
             | `Finger_down ->
                 let x, y = Mouse.pos () in
                 start_tab_drag tab.tab_id x y
             | _ -> ())
           Trigger.buttons_down);
      let title_room =
        Layout.resident ~name:("tab_title_" ^ string_of_int tab.tab_id)
          ~w:title_w ~h:24 title_btn
      in
      let close_rooms =
        if n > 1 then
          let x_lbl = Widget.label ~size:12 ~fg:(Draw.opaque fg) "×" in
          let x_btn =
            Widget.button ~kind:Button.Trigger
              ~label:(Widget.get_label x_lbl)
              ~bg_on:(Style.opaque_bg bg)
              ~bg_off:(Style.opaque_bg bg)
              ~bg_over:(Some (Style.opaque_bg (rgb_mix (200, 70, 70) bar_bg 0.35)))
              ~border_color:(Draw.opaque line_rgb)
              ~action:(fun _ -> close_tab tab.tab_id) ""
          in
          [Layout.resident ~w:20 ~h:24 x_btn]
        else []
      in
      Layout.flat ~name:("tab_" ^ string_of_int tab.tab_id)
        ~sep:0 ~margins:0 ~background:(Layout.opaque_bg bg)
        (title_room :: close_rooms)
    in
    let plus_lbl = Widget.label ~size:15 ~fg:(Draw.opaque muted_rgb) "+" in
    let plus_btn =
      Widget.button ~kind:Button.Trigger
        ~label:(Widget.get_label plus_lbl)
        ~bg_on:(Style.opaque_bg hover_bg)
        ~bg_off:(Style.opaque_bg bar_bg)
        ~bg_over:(Some (Style.opaque_bg hover_bg))
        ~border_color:(Draw.opaque line_rgb)
        ~action:(fun _ -> !new_tab_dialog_ref ()) "+"
    in
    let plus_room = Layout.resident ~w:plus_w ~h:24 plus_btn in
    let row =
      Layout.flat ~name:"tabs_row" ~sep:gap ~hmargin:4 ~vmargin:3
        ~align:Draw.Min ~background:(Layout.opaque_bg bar_bg)
        (List.map make_tab tabs @ [plus_room])
    in
    Layout.disable_resize row;
    let line_w = max 1 width in
    let line =
      Layout.resident ~w:line_w ~h:1
        (Widget.box ~w:line_w ~h:1
           ~style:(Style.of_bg (Style.opaque_bg line_rgb)) ())
    in
    let bar =
      Layout.tower ~name:"tabs_bar" ~sep:0 ~margins:0 ~align:Draw.Min
        ~background:(Layout.opaque_bg bar_bg) [row; line]
    in
    Layout.disable_resize bar;
    bar
  in
  let tabs_bar_ref = ref (build_tabs_bar ~width:1200 ()) in
  tabs_bar_h_ref := Layout.height !tabs_bar_ref;
  let rebuild_tabs_bar_for_width (w : int) =
    let old = !tabs_bar_ref in
    let new_bar = build_tabs_bar ~width:w () in
    let ok = Layout.replace_room ~by:new_bar old in
    if ok then begin
      tabs_bar_ref := new_bar;
      tabs_bar_width_ref := w;
      tabs_bar_h_ref := Layout.height new_bar;
      Layout.disable_resize new_bar
    end
  in
  let refresh_tabs_bar () =
    try
      rebuild_tabs_bar_for_width !tabs_bar_width_ref;
      !relayout_ref ();
      (* 新标签栏替换后立即刷新命中几何，避免刚切完标签就按下拖动时鼠标仍命中旧房间 *)
      (try Bogue__B_layout.update_current_geom (Obj.magic !tabs_bar_ref)
       with _ -> ())
    with _ -> ()
  in
  refresh_tabs_bar_ref := refresh_tabs_bar;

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
  let line_at_y (page : Engine.page) (y : int) : Engine.line option =
    let rec loop y = function
      | [] -> None
      | [l] -> Some l
      | (l : Engine.line) :: rest ->
          if y < l.Engine.height then Some l
          else loop (y - l.Engine.height) rest
    in
    loop (max 0 y) page.Engine.lines
  in
  let line_top_at_y (page : Engine.page) (y : int)
      : (Engine.line * int) option =
    let y = max 0 y in
    let rec loop top = function
      | [] -> None
      | [l] -> Some (l, top)
      | (l : Engine.line) :: rest ->
          if y < top + l.Engine.height then Some (l, top)
          else loop (top + l.Engine.height) rest
    in
    loop 0 page.Engine.lines
  in
  (* 把窗口位置换算为固定页 (0-based 页索引, 归一化 x, y)，未旋转页面左上原点 *)
  let fixed_page_point_at_window_pos (px : int) (py : int)
      : (int * float * float) option =
    if !fixed_spread_ref && !pdf_mode_ref then
      match !reader_room with
      | None -> None
      | Some room ->
          let lx = float px -. float (Layout.xpos room) in
          let ly = float py -. float (Layout.ypos room) in
          let hit = ref None in
          Array.iter (fun (g : spread_page_geom) ->
            if lx >= g.spg_x && lx <= g.spg_x +. g.spg_w
               && ly >= g.spg_y && ly <= g.spg_y +. g.spg_h then
              hit := Some g
          ) !fixed_spread_geom_ref;
          (match !hit with
           | None -> None
           | Some g ->
               let ru = (lx -. g.spg_x) /. max 1.0 g.spg_w in
               let rv = (ly -. g.spg_y) /. max 1.0 g.spg_h in
               let nx, ny =
                 match ((!fixed_rotation_ref mod 360) + 360) mod 360 with
                 | 90 -> (rv, 1.0 -. ru)
                 | 180 -> (1.0 -. ru, 1.0 -. rv)
                 | 270 -> (1.0 -. rv, ru)
                 | _ -> (ru, rv)
               in
               Some (g.spg_index, nx, ny))
    else if !fixed_continuous_ref && !pdf_mode_ref then
      match !reader_room with
      | None -> None
      | Some room ->
          let lx = float px -. float (Layout.xpos room) in
          let ly = float py -. float (Layout.ypos room) in
          let geoms = !fixed_continuous_geom_ref in
          let scroll = !continuous_scroll_ref in
          let hit = ref None in
          (try
             Array.iteri (fun i (g : continuous_page_geom) ->
               let top = g.cg_top -. scroll in
               if lx >= g.cg_x && lx <= g.cg_x +. g.cg_w
                  && ly >= top && ly <= top +. g.cg_h then begin
                 hit := Some (i, g, top);
                 raise Exit
               end
             ) geoms
           with Exit -> ());
          (match !hit with
           | None -> None
           | Some (i, g, top) ->
               let ru = (lx -. g.cg_x) /. max 1.0 g.cg_w in
               let rv = (ly -. top) /. max 1.0 g.cg_h in
               let nx, ny =
                 match ((!fixed_rotation_ref mod 360) + 360) mod 360 with
                 | 90 -> (rv, 1.0 -. ru)
                 | 180 -> (1.0 -. ru, 1.0 -. rv)
                 | 270 -> (1.0 -. rv, ru)
                 | _ -> (ru, rv)
               in
               Some (i, nx, ny))
    else
    match !reader_room, !fixed_view_rect_ref with
    | Some room, Some r ->
        let lx = float px -. float (Layout.xpos room) -. r.Engine.fx_x in
        let ly = float py -. float (Layout.ypos room) -. r.Engine.fx_y in
        let ru = lx /. max 1.0 r.Engine.fx_w in
        let rv = ly /. max 1.0 r.Engine.fx_h in
        if ru < 0.0 || ru > 1.0 || rv < 0.0 || rv > 1.0 then None
        else
          let nx, ny =
            match ((r.Engine.fx_rotation mod 360) + 360) mod 360 with
            | 90 -> (rv, 1.0 -. ru)
            | 180 -> (1.0 -. ru, 1.0 -. rv)
            | 270 -> (1.0 -. rv, ru)
            | _ -> (ru, rv)
          in
          Some (!engine_cur_page, nx, ny)
    | _ -> None
  in
  let fixed_offset_at_window_pos (px : int) (py : int)
      : (int * int) option =
    match fixed_page_point_at_window_pos px py with
    | None -> None
    | Some (idx, nx, ny) ->
        (match !kernel_ref with
         | Some kernel ->
             (match Kernel.request kernel "Reader"
                (Printf.sprintf "get_fixed_char_offset:%d:%.6f:%.6f"
                   (idx + 1) nx ny) with
              | Some s ->
                  (match int_of_string_opt s with
                   | Some off -> Some (idx, off)
                   | None -> None)
              | None -> None)
         | None -> None)
  in
  let fixed_link_at_window_pos (px : int) (py : int)
      : Book_format.fixed_link option =
    if not !fixed_mode_ref then None
    else
      match fixed_page_point_at_window_pos px py with
      | None -> None
      | Some (idx, nx, ny) ->
          let links = get_fixed_page_links_cached (idx + 1) in
          let tol = 0.002 in
          Array.find_opt (fun (l : Book_format.fixed_link) ->
            nx >= l.Book_format.fl_x0 -. tol
            && nx <= l.Book_format.fl_x1 +. tol
            && ny >= l.Book_format.fl_y0 -. tol
            && ny <= l.Book_format.fl_y1 +. tol
          ) links
  in
  let activate_fixed_link_at (px : int) (py : int) : bool =
    match fixed_link_at_window_pos px py with
    | None -> false
    | Some (l : Book_format.fixed_link) ->
        (match l.Book_format.fl_kind with
         | Book_format.Fl_goto target ->
             if target >= 0 && target < !fixed_page_count_ref then begin
               go_page_abs (target + 1);
               true
             end else false
         | Book_format.Fl_uri url ->
             open_external_url url)
  in
  let pos_to_anchor (ev : Tsdl.Sdl.event) : (int * int) option =
    if !fixed_mode_ref then
      let px, py = Mouse.pointer_pos ev in
      fixed_offset_at_window_pos px py
    else
    match !reader_room, !engine_font,
          List.nth_opt !engine_pages !engine_cur_page with
    | Some room, Some font, Some page ->
        let px, py = Mouse.pointer_pos ev in
        let lx = px - Layout.xpos room - !Menubar.margin_left_ref in
        let ly = py - Layout.ypos room in
        (match line_at_y page ly with
         | Some line ->
             let local = Engine.char_offset_at_x
                 ~char_spacing:!Menubar.char_spacing_ref font line lx in
             let ch = chapter_of_page !engine_cur_page in
             Some (ch, line.Engine.start_off + local)
         | None -> None)
    | _ -> None
  in
  (* 根据章节内字符偏移查找所在下划线对应的笔记/高亮 *)
  let target_at_offset (ch : int) (off : int)
      : [ `Note of int | `Highlight of int ] option =
    let note =
      let source_notes = if !fixed_mode_ref then !all_notes_ref else !page_notes in
      List.find_opt (fun (n : Db.note) ->
        n.Db.n_chapter_index = ch
        && n.Db.n_char_end_offset > n.Db.n_char_offset
        && off >= n.Db.n_char_offset
        && off < n.Db.n_char_end_offset) source_notes
    in
    match note with
    | Some n -> Some (`Note n.Db.n_id)
    | None ->
        let source_highlights =
          if !fixed_mode_ref then !all_highlights_ref else !page_highlights
        in
        List.find_opt (fun (h : Db.highlight) ->
          h.Db.h_chapter_index = ch
          && h.Db.h_end_offset > h.Db.h_start_offset
          && off >= h.Db.h_start_offset
          && off < h.Db.h_end_offset) source_highlights
        |> Option.map (fun h -> `Highlight h.Db.h_id)
  in
  let target_range = function
    | `Note id ->
        let source_notes = if !fixed_mode_ref then !all_notes_ref else !page_notes in
        Option.map (fun (n : Db.note) ->
            (n.Db.n_chapter_index, n.Db.n_char_offset, n.Db.n_char_end_offset))
          (List.find_opt (fun (n : Db.note) -> n.Db.n_id = id) source_notes)
    | `Highlight id ->
        let source_highlights =
          if !fixed_mode_ref then !all_highlights_ref else !page_highlights
        in
        Option.map (fun (h : Db.highlight) ->
            (h.Db.h_chapter_index, h.Db.h_start_offset, h.Db.h_end_offset))
          (List.find_opt (fun (h : Db.highlight) -> h.Db.h_id = id) source_highlights)
  in
  (* 点击位置落在带下划线的整段文字内（不限于最底部 8px），用于双击定位 *)
  let underline_at_pos (px : int) (py : int)
      : [ `Note of int | `Highlight of int ] option =
    if !fixed_mode_ref then
      match fixed_offset_at_window_pos px py with
      | Some (ch, off) -> target_at_offset ch off
      | None -> None
    else
    match !reader_room, !engine_font,
          List.nth_opt !engine_pages !engine_cur_page with
    | Some room, Some font, Some page ->
        let lx = px - Layout.xpos room - !Menubar.margin_left_ref in
        let ly = py - Layout.ypos room in
        if lx < 0 then None
        else
          (match line_top_at_y page ly with
           | Some (line, _top) ->
               let line_w = Engine.display_width font
                   ~char_spacing:!Menubar.char_spacing_ref line.Engine.text in
               if lx > line_w + 2 then None
               else begin
                 let local = Engine.char_offset_at_x
                     ~char_spacing:!Menubar.char_spacing_ref font line lx in
                 let off = line.Engine.start_off + local in
                 let ch = chapter_of_page !engine_cur_page in
                 target_at_offset ch off
               end
           | _ -> None)
    | _ -> None
  in
  (* 点击下划线：单击把对应卡片置顶；快速双击再次闪烁高亮原文并将卡片置顶 *)
  let handle_underline_click (target : [ `Note of int | `Highlight of int ])
      ~(force_double : bool) =
    let kind, id = match target with
      | `Note id -> (0, id)
      | `Highlight id -> (1, id)
    in
    let now = Unix.gettimeofday () in
    let is_double =
      force_double ||
      match !last_underline_click with
      | Some (k, i, t) when k = kind && i = id && now -. t < 0.5 -> true
      | _ -> false
    in
    last_underline_click := if is_double then None else Some (kind, id, now);
    let editing_new =
      match !new_note_editing_id, !editing_note_id with
      | Some a, Some b -> a = b
      | _ -> false
    in
    reset_selection ();
    !ensure_notes_visible_ref ();
    (match target_range target with
     | Some (ch, s, e) when ch >= 0 && e > s ->
         context_range_ref := Some (ch, s, e)
     | _ -> ());
    (match target with
     | `Note id ->
         focused_note_id := Some id;
         focused_highlight_id := None
     | `Highlight id ->
         focused_highlight_id := Some id;
         focused_note_id := None);
    (* 若刚取消了新建空白笔记（删除了红色下划线），需要整页重绘；否则只更新选区/闪烁层 *)
    if editing_new then render_underlines_only ();
    scroll_to_focused_ref := true;
    if is_double then begin
      (match target_range target with
       | Some (ch, s, e) when ch >= 0 && e > s -> flash_text_range ch s e
       | _ -> render_marks_only ());
      !refresh_notes_ref ()
    end else begin
      render_marks_only ();
      !refresh_notes_ref ()
    end
  in
  let throttle_render () =
    let now = Unix.gettimeofday () in
    if now -. !sel_last_render > 0.016 then begin
      sel_last_render := now;
      render_marks_only ()
    end
  in
  let fixed_hand_dragging = ref false in
  let fixed_hand_start_mx = ref 0 in
  let fixed_hand_start_my = ref 0 in
  let fixed_hand_start_pan_x = ref 0.0 in
  let fixed_hand_start_pan_y = ref 0.0 in
  let fixed_hand_start_scroll = ref 0.0 in
  (* 区域框选拖拽状态 *)
  let region_dragging = ref false in
  let region_drag_page = ref (-1) in
  let region_drag_start_mx = ref 0 in
  let region_drag_start_my = ref 0 in
  let region_drag_start_nx = ref 0.0 in
  let region_drag_start_ny = ref 0.0 in
  let region_drag_existing : Db.note option ref = ref None in
  let region_drag_mode_ref = ref Region_drag_new in
  let region_drag_orig_rect = ref (0.0, 0.0, 0.0, 0.0) in
  let select_mouse_down = ref false in
  let select_created_selection = ref false in
  let select_start_mx = ref 0 in
  let select_start_my = ref 0 in
  (* 图形标注拖拽状态 *)
  let drawing_dragging = ref false in
  let drawing_drag_page = ref (-1) in
  let drawing_drag_mode_ref = ref Drawing_move in
  let drawing_drag_start_mx = ref 0 in
  let drawing_drag_start_my = ref 0 in
  let drawing_drag_start_nx = ref 0.0 in
  let drawing_drag_start_ny = ref 0.0 in
  let drawing_drag_is_new = ref false in
  let drawing_drag_new_kind : [ `Ink | `Arrow | `Rect ] option ref = ref None in
  let drawing_drag_orig_kind : drawing_kind option ref = ref None in
  let drawing_drag_orig_bounds = ref (0.0, 0.0, 0.0, 0.0) in
  let drawing_drag_info : drawing_info option ref = ref None in
  let stamp_pending_ref : (int * float * float) option ref = ref None in
  let start_text_selection ev mx my =
    select_mouse_down := true;
    select_created_selection := false;
    select_start_mx := mx;
    select_start_my := my;
    let now = Unix.gettimeofday () in
    let is_double_click =
      match !last_reader_click with
      | Some (lx, ly, t) ->
          now -. t < 0.5
          && abs (mx - lx) <= 6 && abs (my - ly) <= 6
      | None -> false
    in
    last_reader_click := Some (mx, my, now);
    let start_selection () =
      match pos_to_anchor ev with
      | Some p ->
          select_created_selection := true;
          context_range_ref := None;
          sel_anchor := Some p;
          sel_cursor := Some p;
          sel_dragging := true;
          sel_last_render := 0.0;
          render_marks_only ()
      | None -> ()
    in
    (* 只有双击下划线才定位/跳转；单击下划线保持普通划词选择 *)
    if is_double_click then
      match underline_at_pos mx my with
      | Some target ->
          select_mouse_down := false;
          handle_underline_click target ~force_double:true
      | None -> start_selection ()
    else start_selection ()
  in
  let start_existing_drawing_drag (d : drawing_info) mode idx nx ny mx my =
    select_mouse_down := false;
    sel_dragging := false;
    region_dragging := false;
    drawing_dragging := true;
    drawing_drag_page := idx;
    drawing_drag_start_mx := mx;
    drawing_drag_start_my := my;
    drawing_drag_start_nx := nx;
    drawing_drag_start_ny := ny;
    drawing_drag_mode_ref := mode;
    drawing_drag_is_new := false;
    drawing_drag_new_kind := None;
    drawing_drag_info := Some d;
    drawing_drag_orig_kind := Some d.di_kind;
    drawing_drag_orig_bounds := drawing_bounds d.di_kind;
    drawing_drag_id_ref := d.di_id;
    selected_drawing_id_ref := d.di_id;
    drawing_draft_ref := Some { d with di_page = idx };
    render_cur ()
  in
  let start_new_drawing_drag kind idx nx ny mx my =
    reset_selection ();
    select_mouse_down := false;
    sel_dragging := false;
    region_dragging := false;
    drawing_dragging := true;
    drawing_drag_page := idx;
    drawing_drag_start_mx := mx;
    drawing_drag_start_my := my;
    drawing_drag_start_nx := nx;
    drawing_drag_start_ny := ny;
    drawing_drag_is_new := true;
    drawing_drag_new_kind := Some kind;
    drawing_drag_info := None;
    drawing_drag_orig_kind := None;
    drawing_drag_id_ref := None;
    selected_drawing_id_ref := None;
    let (dk, w) =
      match kind with
      | `Ink -> (Dk_ink [ (nx, ny) ], default_ink_width)
      | `Arrow -> (Dk_arrow (nx, ny, nx, ny), default_shape_width)
      | `Rect -> (Dk_rect (nx, ny, nx, ny), default_shape_width)
    in
    drawing_draft_ref :=
      Some { di_id = None; di_page = idx; di_kind = dk;
             di_color = default_drawing_color; di_width = w };
    render_cur ()
  in
  let reader_widget = Engine.widget canvas in
  reader_widget_ref := Some reader_widget;
  update_reader_cursor ();
  Widget.add_connection reader_widget
    (Widget.connect_main reader_widget reader_widget
       (fun _ _ ev ->
         let kind = Trigger.event_kind ev in
         let mouse_down = (kind = `Mouse_button_down) in
         let button =
           if mouse_down
           then Tsdl.Sdl.Event.get ev Tsdl.Sdl.Event.mouse_button_button
           else 0
         in
         if (not mouse_down) || button = 1 then begin
           let mx, my = Mouse.pointer_pos ev in
           stamp_pending_ref := None;
           if !fixed_mode_ref && !fixed_tool_ref = `Region then begin
             if mouse_down && button = 1 then begin
               select_mouse_down := false;
               sel_dragging := false;
               region_dragging := false;
               region_drag_note_id_ref := None;
               match fixed_page_point_at_window_pos mx my with
               | Some (idx, nx, ny) ->
                   reset_selection ();
                   region_dragging := true;
                   region_drag_page := idx;
                   region_drag_start_mx := mx;
                   region_drag_start_my := my;
                   region_drag_start_nx := nx;
                   region_drag_start_ny := ny;
                   (match region_hit_test idx nx ny with
                    | Some (n, mode) ->
                        let x0, y0, x1, y1 =
                          normalize_region (n.Db.n_region_x0, n.Db.n_region_y0,
                                            n.Db.n_region_x1, n.Db.n_region_y1)
                        in
                        let (cr, cg, cb) = note_region_rgb n in
                        region_drag_existing := Some n;
                        region_drag_mode_ref := mode;
                        region_drag_orig_rect := (x0, y0, x1, y1);
                        region_drag_note_id_ref := Some n.Db.n_id;
                        region_draft_ref :=
                          Some (idx, x0, y0, x1, y1, (cr, cg, cb))
                    | None ->
                        region_drag_existing := None;
                        region_drag_mode_ref := Region_drag_new;
                        region_drag_orig_rect := (nx, ny, nx, ny);
                        let (cr, cg, cb) = current_highlight_rgb () in
                        region_draft_ref :=
                          Some (idx, nx, ny, nx, ny, (cr, cg, cb)));
                   render_cur ()
               | None -> ()
             end
           end else if !fixed_mode_ref
                       && (fixed_drawing_tool () <> None
                           || !fixed_tool_ref = `Select) then begin
             if mouse_down && button = 1 then begin
               let tool = fixed_drawing_tool () in
               match fixed_page_point_at_window_pos mx my with
               | Some (idx, nx, ny) ->
                   (match drawing_hit_test idx nx ny with
                    | Some (d, mode) ->
                        start_existing_drawing_drag d mode idx nx ny mx my
                    | None ->
                        (match tool with
                         | Some `Ink ->
                             start_new_drawing_drag `Ink idx nx ny mx my
                         | Some `Arrow ->
                             start_new_drawing_drag `Arrow idx nx ny mx my
                         | Some `Rect ->
                             start_new_drawing_drag `Rect idx nx ny mx my
                         | Some `Stamp ->
                             reset_selection ();
                             select_mouse_down := false;
                             sel_dragging := false;
                             stamp_pending_ref := Some (idx, nx, ny)
                         | None -> start_text_selection ev mx my))
               | None ->
                   (match tool with
                    | Some _ -> ()
                    | None -> start_text_selection ev mx my)
             end
           end else if !fixed_mode_ref && !fixed_tool_ref = `Hand then begin
             if mouse_down && button = 1 then begin
               reset_selection ();
               select_mouse_down := false;
               fixed_hand_dragging := true;
               fixed_hand_start_mx := mx;
               fixed_hand_start_my := my;
               fixed_hand_start_pan_x := !fixed_pan_x_ref;
               fixed_hand_start_pan_y := !fixed_pan_y_ref;
               fixed_hand_start_scroll := !continuous_scroll_ref;
               last_reader_click := None
             end
           end else begin
             start_text_selection ev mx my
           end
         end)
       Trigger.buttons_down);
  Widget.add_connection reader_widget
    (Widget.connect_main reader_widget reader_widget
       (fun _ _ ev ->
         let mx, my = Mouse.pointer_pos ev in
         if !drawing_dragging then begin
           if mouse_left_pressed () then begin
             match fixed_page_point_at_window_pos mx my with
             | Some (idx, nx, ny) when idx = !drawing_drag_page ->
                 if !drawing_drag_is_new then begin
                   match !drawing_drag_new_kind, !drawing_draft_ref with
                   | Some `Ink, Some d ->
                       (match d.di_kind with
                        | Dk_ink pts ->
                            let add =
                              match pts with
                              | [] -> true
                              | (lx, ly) :: _ ->
                                  let dx = nx -. lx and dy = ny -. ly in
                                  sqrt (dx *. dx +. dy *. dy) > 0.0025
                            in
                            if add && List.length pts < 5000 then begin
                              drawing_draft_ref :=
                                Some { d with di_kind = Dk_ink ((nx, ny) :: pts) };
                              throttle_render ()
                            end
                        | _ -> ())
                   | Some `Arrow, Some d ->
                       drawing_draft_ref :=
                         Some { d with di_kind =
                                          Dk_arrow (!drawing_drag_start_nx,
                                                    !drawing_drag_start_ny,
                                                    clamp01 nx, clamp01 ny) };
                       throttle_render ()
                   | Some `Rect, Some d ->
                       let x0 = min !drawing_drag_start_nx (clamp01 nx) in
                       let y0 = min !drawing_drag_start_ny (clamp01 ny) in
                       let x1 = max !drawing_drag_start_nx (clamp01 nx) in
                       let y1 = max !drawing_drag_start_ny (clamp01 ny) in
                       drawing_draft_ref :=
                         Some { d with di_kind = Dk_rect (x0, y0, x1, y1) };
                       throttle_render ()
                   | _ -> ()
                 end else begin
                   let (ox0, oy0, ox1, oy1) = !drawing_drag_orig_bounds in
                   let min_size = 0.02 in
                   let (nx0, ny0, nx1, ny1) =
                     match !drawing_drag_mode_ref with
                     | Drawing_move ->
                         let dx = nx -. !drawing_drag_start_nx in
                         let dy = ny -. !drawing_drag_start_ny in
                         let dx = max (-.ox0) (min (1.0 -. ox1) dx) in
                         let dy = max (-.oy0) (min (1.0 -. oy1) dy) in
                         (ox0 +. dx, oy0 +. dy, ox1 +. dx, oy1 +. dy)
                     | Drawing_resize (hx, hy) ->
                         let x0 =
                           if hx < 0 then min (clamp01 nx) (ox1 -. min_size)
                           else ox0 in
                         let x1 =
                           if hx > 0 then max (clamp01 nx) (ox0 +. min_size)
                           else ox1 in
                         let y0 =
                           if hy < 0 then min (clamp01 ny) (oy1 -. min_size)
                           else oy0 in
                         let y1 =
                           if hy > 0 then max (clamp01 ny) (oy0 +. min_size)
                           else oy1 in
                         (x0, y0, x1, y1)
                   in
                   match !drawing_drag_info, !drawing_drag_orig_kind with
                   | Some info, Some orig_kind ->
                       let new_kind =
                         transform_drawing_kind orig_kind
                           ~orig_rect:!drawing_drag_orig_bounds
                           ~new_rect:(nx0, ny0, nx1, ny1)
                       in
                       drawing_draft_ref :=
                         Some { info with di_page = idx; di_kind = new_kind };
                       throttle_render ()
                   | _ -> ()
                 end
             | _ -> ()
           end else begin
             drawing_dragging := false;
             drawing_drag_id_ref := None;
             drawing_draft_ref := None;
             render_cur ()
           end
         end else if !region_dragging then begin
           if mouse_left_pressed () then begin
             match fixed_page_point_at_window_pos mx my with
             | Some (idx, nx, ny) when idx = !region_drag_page ->
                 let (ox0, oy0, ox1, oy1) = !region_drag_orig_rect in
                 let min_size = 0.01 in
                 let clamp v = max 0.0 (min 1.0 v) in
                 let (x0, y0, x1, y1) =
                   match !region_drag_mode_ref with
                   | Region_drag_new ->
                       (!region_drag_start_nx, !region_drag_start_ny, nx, ny)
                   | Region_drag_move ->
                       let dx = nx -. !region_drag_start_nx in
                       let dy = ny -. !region_drag_start_ny in
                       let dx = max (-.ox0) (min (1.0 -. ox1) dx) in
                       let dy = max (-.oy0) (min (1.0 -. oy1) dy) in
                       (ox0 +. dx, oy0 +. dy, ox1 +. dx, oy1 +. dy)
                   | Region_drag_resize (hx, hy) ->
                       let x0 =
                         if hx < 0 then min (clamp nx) (ox1 -. min_size)
                         else ox0 in
                       let x1 =
                         if hx > 0 then max (clamp nx) (ox0 +. min_size)
                         else ox1 in
                       let y0 =
                         if hy < 0 then min (clamp ny) (oy1 -. min_size)
                         else oy0 in
                       let y1 =
                         if hy > 0 then max (clamp ny) (oy0 +. min_size)
                         else oy1 in
                       (x0, y0, x1, y1)
                 in
                 let (cr, cg, cb) =
                   match !region_drag_existing with
                   | Some n -> note_region_rgb n
                   | None -> current_highlight_rgb ()
                 in
                 region_draft_ref := Some (idx, x0, y0, x1, y1, (cr, cg, cb));
                 throttle_render ()
             | _ -> ()
           end else begin
             region_dragging := false;
             region_drag_note_id_ref := None;
             region_draft_ref := None;
             render_cur ()
           end
         end else if !fixed_hand_dragging then begin
           if mouse_left_pressed () then begin
             let dx = float (mx - !fixed_hand_start_mx) in
             let dy = float (my - !fixed_hand_start_my) in
             if !fixed_continuous_ref && !pdf_mode_ref then begin
               fixed_pan_x_ref := !fixed_hand_start_pan_x +. dx;
               fixed_pan_y_ref := 0.0;
               fixed_clamp_pan ();
               let _, total_h = continuous_geometry () in
               let viewport_h = float (max 1 canvas.Engine.height) in
               let max_scroll = max 0.0 (total_h -. viewport_h) in
               continuous_scroll_ref :=
                 max 0.0 (min max_scroll (!fixed_hand_start_scroll -. dy));
               sync_continuous_current_page ()
             end else begin
               fixed_pan_x_ref := !fixed_hand_start_pan_x +. dx;
               fixed_pan_y_ref := !fixed_hand_start_pan_y +. dy;
               fixed_clamp_pan ()
             end;
             let now = Unix.gettimeofday () in
             if now -. !sel_last_render > 0.025 then begin
               sel_last_render := now;
               render_cur ()
             end
           end else
             fixed_hand_dragging := false
         end else if !sel_dragging && mouse_left_pressed () then
           match pos_to_anchor ev with
           | Some p ->
               sel_cursor := Some p;
               throttle_render ()
           | None -> ())
       Trigger.pointer_motion);
  Widget.add_connection reader_widget
    (Widget.connect_main reader_widget reader_widget
       (fun _ _ ev ->
         let kind = Trigger.event_kind ev in
         let right_up =
           kind = `Mouse_button_up
           && Tsdl.Sdl.Event.get ev Tsdl.Sdl.Event.mouse_button_button = 3
         in
         if !drawing_dragging then begin
           drawing_dragging := false;
           select_mouse_down := false;
           let mx, my = Mouse.pointer_pos ev in
           let draft = !drawing_draft_ref in
           let was_new = !drawing_drag_is_new in
           let new_kind = !drawing_drag_new_kind in
           let drag_id = !drawing_drag_id_ref in
           let moved =
             abs (mx - !drawing_drag_start_mx) > 4
             || abs (my - !drawing_drag_start_my) > 4
           in
           drawing_draft_ref := None;
           drawing_drag_id_ref := None;
           drawing_drag_new_kind := None;
           drawing_drag_info := None;
           drawing_drag_orig_kind := None;
           if was_new then begin
             (match draft with
              | Some d ->
                  (match new_kind, d.di_kind with
                   | Some `Ink, Dk_ink pts when moved && List.length pts >= 2 ->
                       ignore
                         (create_drawing_annotation ~page_idx:d.di_page
                            ~kind:(Dk_ink (List.rev pts))
                            ~color:d.di_color ~width:d.di_width)
                   | Some `Arrow, Dk_arrow (x0, y0, x1, y1) when moved ->
                       let dx = x1 -. x0 and dy = y1 -. y0 in
                       if sqrt (dx *. dx +. dy *. dy) >= 0.015 then
                         ignore
                           (create_drawing_annotation ~page_idx:d.di_page
                              ~kind:(Dk_arrow (x0, y0, x1, y1))
                              ~color:d.di_color ~width:d.di_width)
                       else render_cur ()
                   | Some `Rect, Dk_rect (x0, y0, x1, y1) when moved ->
                       if x1 -. x0 >= 0.01 && y1 -. y0 >= 0.01 then
                         ignore
                           (create_drawing_annotation ~page_idx:d.di_page
                              ~kind:(Dk_rect (x0, y0, x1, y1))
                              ~color:d.di_color ~width:d.di_width)
                       else render_cur ()
                   | _ -> render_cur ())
              | None -> render_cur ())
           end else begin
             (match drag_id, draft with
              | Some id, Some d when moved ->
                  commit_drawing_geometry id d.di_kind
              | _ -> render_cur ())
           end
         end else if !stamp_pending_ref <> None
                    && kind = `Mouse_button_up
                    && Tsdl.Sdl.Event.get ev Tsdl.Sdl.Event.mouse_button_button = 1
         then begin
           let pending = !stamp_pending_ref in
           stamp_pending_ref := None;
           (match pending with
            | Some (idx, nx, ny)
              when !fixed_mode_ref && !fixed_tool_ref = `Stamp ->
                show_stamp_picker_dialog ~page_idx:idx ~x:nx ~y:ny
            | _ -> ())
         end else if !region_dragging then begin
           region_dragging := false;
           select_mouse_down := false;
           let mx, my = Mouse.pointer_pos ev in
           let draft = !region_draft_ref in
           let existing = !region_drag_existing in
           let mode = !region_drag_mode_ref in
           let moved =
             abs (mx - !region_drag_start_mx) > 4
             || abs (my - !region_drag_start_my) > 4
           in
           region_draft_ref := None;
           region_drag_note_id_ref := None;
           match existing, mode, draft with
           | Some n, (Region_drag_move | Region_drag_resize _),
             Some (_, x0, y0, x1, y1, _) when moved ->
               let x0, y0, x1, y1 = normalize_region (x0, y0, x1, y1) in
               if x1 -. x0 >= 0.008 && y1 -. y0 >= 0.008 then
                 commit_region_geometry n.Db.n_id x0 y0 x1 y1
               else
                 render_cur ()
           | Some n, _, _ ->
               render_cur ();
               let color =
                 if String.trim n.Db.n_region_color <> "" then
                   n.Db.n_region_color
                 else current_highlight_color ()
               in
               show_region_action_dialog ~page_idx:n.Db.n_chapter_index
                 ~x0:n.Db.n_region_x0 ~y0:n.Db.n_region_y0
                 ~x1:n.Db.n_region_x1 ~y1:n.Db.n_region_y1
                 ~color ~existing:(Some n)
           | None, _, Some (idx, x0, y0, x1, y1, (cr, cg, cb)) when moved ->
               render_cur ();
               let x0, y0, x1, y1 = normalize_region (x0, y0, x1, y1) in
               if x1 -. x0 >= 0.01 && y1 -. y0 >= 0.01 then
                 show_region_action_dialog ~page_idx:idx ~x0 ~y0 ~x1 ~y1
                   ~color:(hex_of_rgb (cr, cg, cb)) ~existing:None
           | None, _, _ ->
               render_cur ()
         end else if right_up && !fixed_mode_ref && !fixed_tool_ref = `Region then begin
           select_mouse_down := false;
           let mx, my = Mouse.pointer_pos ev in
           (match fixed_page_point_at_window_pos mx my with
            | Some (idx, nx, ny) ->
                (match region_hit_test idx nx ny with
                 | Some (n, _) ->
                     let color =
                       if String.trim n.Db.n_region_color <> "" then
                         n.Db.n_region_color
                       else current_highlight_color ()
                     in
                     show_region_action_dialog ~page_idx:n.Db.n_chapter_index
                       ~x0:n.Db.n_region_x0 ~y0:n.Db.n_region_y0
                       ~x1:n.Db.n_region_x1 ~y1:n.Db.n_region_y1
                       ~color ~existing:(Some n)
                 | None -> ())
            | None -> ())
         end else if !fixed_hand_dragging then begin
           fixed_hand_dragging := false;
           select_mouse_down := false;
           let mx, my = Mouse.pointer_pos ev in
           let moved =
             abs (mx - !fixed_hand_start_mx) > 4
             || abs (my - !fixed_hand_start_my) > 4
           in
           fixed_clamp_pan ();
           let link_clicked =
             if (not moved) && !fixed_mode_ref && !pdf_mode_ref then
               activate_fixed_link_at mx my
             else false
           in
           if not link_clicked then render_cur ()
         end else if right_up then begin
           select_mouse_down := false;
           (* 右键松开时弹出菜单：图形标注优先；否则选区优先，支持右键下划线 *)
           let mx, my = Mouse.pointer_pos ev in
           let handled_drawing =
             if !fixed_mode_ref then
               match !fixed_tool_ref with
               | `Select | `Ink | `Arrow | `Rect | `Stamp ->
                   (match fixed_page_point_at_window_pos mx my with
                    | Some (idx, nx, ny) ->
                        (match drawing_hit_test idx nx ny with
                         | Some (d, _) ->
                             selected_drawing_id_ref := d.di_id;
                             render_cur ();
                             show_drawing_action_dialog d;
                             true
                         | None -> false)
                    | None -> false)
               | _ -> false
             else false
           in
           if not handled_drawing then begin
             let range =
               match selection_range () with
               | Some r -> Some r
               | None ->
                   let from_pos =
                     match underline_at_pos mx my with
                     | Some target -> target_range target
                     | None -> None
                   in
                   match from_pos with
                   | Some _ as r -> r
                   | None -> !context_range_ref
             in
             match range with
             | Some r -> show_selection_menu mx my r
             | None -> ()
           end
         end else begin
           let was_sel = !sel_dragging in
           let down_here = !select_mouse_down in
           select_mouse_down := false;
           if was_sel then begin
             sel_dragging := false;
             (match selection_range () with
              | Some (ch, s, e) ->
                  let text = selected_text ch s e in
                  (match !kernel_ref with
                   | Some k -> Kernel.select_text k text s e
                   | None -> ())
              | None ->
                  (match !kernel_ref with
                   | Some k -> Kernel.clear_selection k
                   | None -> ()))
           end;
           if down_here && !fixed_mode_ref && !pdf_mode_ref then begin
             let mx, my = Mouse.pointer_pos ev in
             let moved =
               abs (mx - !select_start_mx) > 4
               || abs (my - !select_start_my) > 4
             in
             if (not moved)
                && ((not !select_created_selection)
                    || selection_range () = None) then begin
               if activate_fixed_link_at mx my then reset_selection ()
             end
           end;
           if was_sel || down_here then begin
             render_marks_only ();
             !refresh_notes_ref ()
           end
         end)
       Trigger.buttons_up);
  (* 鼠标滚轮：文本模式翻页；PDF 模式优先滚动页面，到边界再翻页；
     Ctrl + 滚轮缩放 PDF 页面 *)
  Widget.add_connection reader_widget
    (Widget.connect_main reader_widget reader_widget
       (fun _ _ ev ->
         if Trigger.event_kind ev = `Mouse_wheel then begin
           let wy = Mouse.wheel_y ev in
           let now = Unix.gettimeofday () in
           if wy <> 0 then begin
             if !fixed_mode_ref then begin
               let ctrl =
                 Tsdl.Sdl.get_mod_state () land Tsdl.Sdl.Kmod.ctrl <> 0
               in
               if ctrl then begin
                 if now -. !last_wheel_turn >= 0.08 then begin
                   last_wheel_turn := now;
                   pdf_view_action (if wy < 0 then "zoom_out" else "zoom_in")
                 end
               end else if now -. !last_wheel_turn >= 0.05 then begin
                 last_wheel_turn := now;
                 let down = wy < 0 in
                 if !fixed_continuous_ref && !pdf_mode_ref then
                   ignore (fixed_scroll_wheel ~down)
                 else if not (fixed_scroll_wheel ~down) then
                   go_page (if down then 1 else -1)
               end
             end else if now -. !last_wheel_turn >= 0.2 then begin
               last_wheel_turn := now;
               go_page (if wy < 0 then 1 else -1)
             end
           end
         end)
       [Tsdl.Sdl.Event.mouse_wheel]);
  (* 右侧笔记分隔线也做成可拖动的手柄，用来调整笔记栏宽度 *)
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
          !tabs_bar_ref;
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
    let tabs_bar_room = !tabs_bar_ref in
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
  let logical_width_of_sdl s =
    let dpi = !Bogue__B_draw.dpi_xscale in
    let scale = !Bogue__B_theme.scale in
    let phys = int_of_float (Float.round (float s *. dpi)) in
    int_of_float (Float.round (float phys /. scale))
  in
  (* 把窗口调整为指定逻辑宽度时对应的 SDL 像素宽度；
     挑选使窗口尺寸换算回的逻辑宽度精确等于目标值的像素宽度，避免取整
     差 1px 导致阅读区宽度变化而重排。 *)
  let sdl_width_for_logical target_w old_sdl_w old_logical_w =
    let guess =
      int_of_float
        (Float.round
           (float target_w *. float old_sdl_w /. float (max 1 old_logical_w)))
    in
    let found = ref None in
    let rec try_offset k =
      if k <= 8 then begin
        let s1 = guess - k and s2 = guess + k in
        if s1 >= 1 && logical_width_of_sdl s1 = target_w then found := Some s1
        else if s2 >= 1 && logical_width_of_sdl s2 = target_w then found := Some s2
        else try_offset (k + 1)
      end
    in
    try_offset 0;
    match !found with
    | Some s -> s
    | None ->
        (* 理论上有精确值；若没有则选最接近的 *)
        let best = ref guess and best_diff = ref max_int in
        for s = max 1 (guess - 8) to guess + 8 do
          let d = abs (logical_width_of_sdl s - target_w) in
          if d < !best_diff then begin best := s; best_diff := d end
        done;
        !best
  in
  let logical_height_of_sdl s =
    let dpi = !Bogue__B_draw.dpi_yscale in
    let scale = !Bogue__B_theme.scale in
    let phys = int_of_float (Float.round (float s *. dpi)) in
    int_of_float (Float.round (float phys /. scale))
  in
  let sdl_height_for_logical target_h old_sdl_h old_logical_h =
    let guess =
      int_of_float
        (Float.round
           (float target_h *. float old_sdl_h /. float (max 1 old_logical_h)))
    in
    let found = ref None in
    let rec try_offset k =
      if k <= 8 then begin
        let s1 = guess - k and s2 = guess + k in
        if s1 >= 1 && logical_height_of_sdl s1 = target_h then found := Some s1
        else if s2 >= 1 && logical_height_of_sdl s2 = target_h then found := Some s2
        else try_offset (k + 1)
      end
    in
    try_offset 0;
    match !found with
    | Some s -> s
    | None ->
        let best = ref guess and best_diff = ref max_int in
        for s = max 1 (guess - 8) to guess + 8 do
          let d = abs (logical_height_of_sdl s - target_h) in
          if d < !best_diff then begin best := s; best_diff := d end
        done;
        !best
  in
  (* 检查保存的窗口坐标是否至少有一部分落在某个显示器范围内；
     避免窗口最小化时 GetWindowRect 返回的 -32000 等离屏坐标被恢复 *)
  let window_pos_on_screen ~(x : int) ~(y : int) ~(w : int) ~(h : int) : bool =
    match Tsdl.Sdl.get_num_video_displays () with
    | Ok n when n > 0 ->
        let rec loop i =
          if i >= n then false
          else
            match Tsdl.Sdl.get_display_bounds i with
            | Ok r ->
                let rx = Tsdl.Sdl.Rect.x r
                and ry = Tsdl.Sdl.Rect.y r
                and rw = Tsdl.Sdl.Rect.w r
                and rh = Tsdl.Sdl.Rect.h r in
                if x + w > rx + 60 && x < rx + rw - 60
                   && y + h > ry + 30 && y < ry + rh - 30
                then true
                else loop (i + 1)
            | Error _ -> loop (i + 1)
        in
        loop 0
    | _ -> true
  in
  let set_window_size_exact win ~w ~h =
    if !custom_titlebar_active_ref then
      ignore (set_window_exact_size w h)
    else
      Tsdl.Sdl.set_window_size win ~w ~h
  in
  let get_window_pos_exact win =
    if !custom_titlebar_active_ref then
      (get_window_pos_x (), get_window_pos_y ())
    else
      Tsdl.Sdl.get_window_position win
  in
  let set_window_pos_exact_named win ~x ~y =
    if !custom_titlebar_active_ref then
      ignore (set_window_pos_exact x y)
    else
      Tsdl.Sdl.set_window_position win ~x ~y
  in
  (* 持久化窗口大小/位置、最大化/全屏和视图菜单开关、侧栏宽度 *)
  (* 禅模式原视图快照：进入禅模式时隐藏视图，退出/退出应用保存时恢复原视图开关与窗口位置尺寸 *)
  let zen_saved_views_ref :
      (bool * bool * bool * bool * bool * bool) option ref = ref None in
  let zen_saved_geometry_ref : (int * int * int * int) option ref = ref None in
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
  root_layout_ref := Some layout;
  layout

(** 语言切换后刷新菜单栏 *)
let refresh_menubar () =
  let open Bogue in
  match !kernel_ref, !menubar_ref, !menu_cbs_ref with
  | Some _kernel, Some old_menu, Some cbs ->
      let new_menu = Menubar.build_menubar cbs in
      let _ = Layout.replace_room ~by:new_menu old_menu in
      menubar_ref := Some new_menu;
      (* 新菜单的弹出层由 Bogue Menu 延迟到 Sync 初始化；在其后统一下拉项左对齐 *)
      Sync.push (fun () -> left_align_menu_labels ());
      !relayout_ref ()
  | _ -> ()

(** 语言/主题/阅读模式或窗口宽度变化后重建工具栏 *)
let refresh_toolbar () =
  match !toolbar_room_ref with
  | Some _ ->
      !toolbar_refresh_for_width_ref !toolbar_width_ref;
      !relayout_ref ()
  | None -> ()

let () = do_refresh_menubar := refresh_menubar
let () = do_refresh_toolbar := refresh_toolbar
let () = document_mode_changed_ref := refresh_toolbar
let () = bg_update_ref := (fun () -> render_cur (); refresh_statusbar (); refresh_toc ())

(** 从应用自己的 SDL renderer 把整个布局渲染到离屏纹理并保存 PNG。
    不依赖桌面截图/后缓冲区，锁屏或窗口被遮挡时也能拿到完整画面。 *)
let save_window_snapshot (layout : Bogue.Layout.t) (path : string) : unit =
  (* Bogue.Layout.t 在实现层就是 B_layout.room；公开接口把它抽象掉了。
     这里为了离屏截图做一次同表示转换，不改变运行时对象。 *)
  let room : Bogue__B_layout.room = Obj.magic layout in
  match Bogue__B_snapshot.surface room with
  | None ->
      Printf.eprintf "[Snapshot] cannot render layout\n%!"
  | Some surface ->
      let rc = Tsdl_image.Image.save_png surface path in
      if rc <> 0 then
        Printf.eprintf "[Snapshot] save_png failed (%d): %s\n%!" rc path;
      Tsdl.Sdl.free_surface surface

(** 设置窗口/任务栏图标：从 exe 目录（MSIX/安装版）或仓库根（开发版）
    查找 assets/icons/app.png。 *)
let set_window_icon (layout : Bogue.Layout.t) : unit =
  match Bogue.Layout.window_opt layout with
  | None -> ()
  | Some win ->
      (match find_app_icon_path () with
       | Some p ->
           (match Tsdl_image.Image.load p with
            | Ok surface ->
                Tsdl.Sdl.set_window_icon win surface;
                Tsdl.Sdl.free_surface surface
            | Error (`Msg e) ->
                Printf.eprintf "[Icon] cannot load %s: %s\n%!" p e)
       | None -> ())

(** 应用工具栏的排版参数：字体大小重新加载字体，边距/字间距直接重排全书 *)
let apply_layout_params () =
  let target_size = !Menubar.font_size_ref in
  (match !engine_font with
   | Some f when f.Engine.size = target_size -> ()
   | _ ->
       let path = reader_font_path () in
       (try engine_font := Some (Engine.open_font ~size:target_size path)
        with _ ->
          (try
             engine_font := Some (Engine.open_font ~size:target_size Engine.default_font_path)
           with _ -> ())));
  (match !db_ref with
   | Some db ->
       Db.save_setting db "font_size" (string_of_int !Menubar.font_size_ref);
       Db.save_setting db "margin_top" (string_of_int !Menubar.margin_top_ref);
       Db.save_setting db "margin_bottom" (string_of_int !Menubar.margin_bottom_ref);
       Db.save_setting db "margin_left" (string_of_int !Menubar.margin_left_ref);
       Db.save_setting db "margin_right" (string_of_int !Menubar.margin_right_ref);
       Db.save_setting db "char_spacing" (string_of_int !Menubar.char_spacing_ref);
       Db.save_setting db "line_spacing" (string_of_int !Menubar.line_spacing_ref)
   | None -> ());
  do_full_layout ();
  render_cur ();
  refresh_statusbar ();
  refresh_toc ();
  !refresh_notes_ref ()

let params_timeout : Bogue.Timeout.t option ref = ref None
let params_pending = ref false
let flush_params_apply () =
  (match !params_timeout with
   | Some t -> Bogue.Timeout.cancel t; params_timeout := None
   | None -> ());
  if !params_pending then begin
    params_pending := false;
    apply_layout_params ()
  end
let schedule_params_apply () =
  params_pending := true;
  (match !params_timeout with
   | Some t -> Bogue.Timeout.cancel t
   | None -> ());
  (* 排版是同步的整书重排，耗时可达数百毫秒；等用户停止输入约 1 秒后再执行，
     避免输入多位数字途中突然重排导致下一个数字卡住；回车或失焦立即应用 *)
  params_timeout := Some (Bogue.Timeout.add 1000 (fun () ->
    params_timeout := None;
    if !params_pending then begin
      params_pending := false;
      apply_layout_params ()
    end))

(** 启动时从数据库读取上次的工具栏排版参数 *)
let load_layout_params (db : Db.t) =
  let load_int key lo hi r =
    match Db.load_setting db key with
    | Some s ->
        (match int_of_string_opt s with
         | Some v when v >= lo && v <= hi -> r := v
         | _ -> ())
    | None -> ()
  in
  load_int "font_size" 8 72 Menubar.font_size_ref;
  load_int "margin_top" 0 100 Menubar.margin_top_ref;
  load_int "margin_bottom" 0 100 Menubar.margin_bottom_ref;
  load_int "margin_left" 0 100 Menubar.margin_left_ref;
  load_int "margin_right" 0 100 Menubar.margin_right_ref;
  load_int "char_spacing" 0 20 Menubar.char_spacing_ref;
  load_int "line_spacing" 0 60 Menubar.line_spacing_ref;
  load_int "brightness" 0 100 Menubar.brightness_ref;
  (match Db.load_setting db "highlight_color" with
   | Some s ->
       (match normalize_highlight_color s with
        | Some c -> current_highlight_color_ref := c
        | None -> ())
   | None -> ());
  (match Db.load_setting db "custom_highlight_color" with
   | Some s ->
       (match normalize_highlight_color s with
        | Some c -> custom_highlight_color_ref := Some c
        | None -> ())
   | None -> ());
  (match Db.load_setting db "translate_target" with
   | Some s ->
       (match Translate.normalize_target_code_input s with
        | Some code -> translate_target_ref := code
        | None -> ())
   | None -> ());
  (match Db.load_setting db "translate_custom_target" with
   | Some s ->
       (match Translate.normalize_target_code_input s with
        | Some code -> translate_custom_target_ref := code
        | None -> translate_custom_target_ref := !translate_target_ref)
   | None -> translate_custom_target_ref := !translate_target_ref);
  (match Db.load_setting db "translate_provider" with
   | Some s when Translate.is_supported_provider s ->
       translate_provider_ref := Translate.normalize_provider s
   | _ -> ());
  (match Db.load_setting db "translate_deepl_key" with
   | Some s -> translate_deepl_key_ref := String.trim s
   | None -> ());
  (match Db.load_setting db "translate_openai_key" with
   | Some s -> translate_openai_key_ref := String.trim s
   | None -> ());
  (match Db.load_setting db "translate_openai_base" with
   | Some s when String.trim s <> "" ->
       translate_openai_base_ref := String.trim s
   | _ -> ());
  (match Db.load_setting db "translate_openai_model" with
   | Some s when String.trim s <> "" ->
       translate_openai_model_ref := String.trim s
   | _ -> ())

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
  Kernel.shutdown kernel
