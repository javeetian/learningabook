(** 固定版式（PDF/CBZ/CBR）视图状态、连续滚动/双页几何、缩放渲染请求与平滑缩放调度。 *)

open Runtime_state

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

(* PDF 阅读工具栏与视图状态（仅 PDF 显示工具栏按钮） *)
let pdf_mode_ref : bool ref = ref false
let fixed_tool_ref :
    [ `Select | `Hand | `Region | `Ink | `Arrow | `Rect | `Stamp ] ref =
  ref `Select
let fixed_rotation_ref : int ref = ref 0
let fixed_zoom_ref : float ref = ref 1.0
let fixed_pan_x_ref : float ref = ref 0.0
let fixed_pan_y_ref : float ref = ref 0.0

(* 连续垂直滚动模式（仅 PDF 固定版式使用） *)
type continuous_page_geom = {
  cg_x : float;
  cg_top : float;   (* 未滚动时页面顶边在内容坐标系中的 y *)
  cg_w : float;
  cg_h : float;
  cg_scale : float; (* 页面 point -> 画布逻辑像素缩放系数 *)
}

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
