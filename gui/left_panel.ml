(** 左侧栏：目录、缩略图、全文搜索、书签面板与书签增删入口。 *)

open Runtime_state
open Fixed_layout
open Ui_theme
open Ui_colors

type host = {
  h_anchor_of_page : int -> (int * int) option;
  h_bookmark_display_page : Db.bookmark -> int;
  h_current_book_id : unit -> string;
  h_current_page_1 : unit -> int;
  h_fixed_lazy_page_text : int -> string;
  h_flash_text_range : int -> int -> int -> unit;
  h_go_page_abs : int -> unit;
  h_layout_chapter : log:bool -> int -> unit;
  h_load_book_bookmarks : Db.t -> string -> Db.bookmark list;
  h_page_of_anchor : int -> int -> int option;
  h_prev_utf8_boundary : string -> int -> int;
  h_plugin_sidebar_widgets : unit -> (string * Bogue.Layout.t) list;
}

let host_ref : host option ref = ref None
let set_host h = host_ref := Some h
let get_host () = match !host_ref with Some h -> h | None -> failwith "left panel host not initialized"
let h_anchor_of_page a0 = (get_host ()).h_anchor_of_page a0
let h_bookmark_display_page a0 = (get_host ()).h_bookmark_display_page a0
let h_current_book_id () = (get_host ()).h_current_book_id ()
let h_current_page_1 () = (get_host ()).h_current_page_1 ()
let h_fixed_lazy_page_text a0 = (get_host ()).h_fixed_lazy_page_text a0
let h_flash_text_range a0 a1 a2 = (get_host ()).h_flash_text_range a0 a1 a2
let h_go_page_abs a0 = (get_host ()).h_go_page_abs a0
let h_layout_chapter ?(log = true) i = (get_host ()).h_layout_chapter ~log i
let h_load_book_bookmarks a0 a1 = (get_host ()).h_load_book_bookmarks a0 a1
let h_page_of_anchor a0 a1 = (get_host ()).h_page_of_anchor a0 a1
let h_prev_utf8_boundary a0 a1 = (get_host ()).h_prev_utf8_boundary a0 a1
let h_plugin_sidebar_widgets () = (get_host ()).h_plugin_sidebar_widgets ()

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
                            h_go_page_abs e.toc_page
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

type left_panel_tab = Left_tab_toc | Left_tab_thumbnails | Left_tab_bookmarks | Left_tab_plugins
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
            h_go_page_abs page1)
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
  let text =
    try
      Printf.sprintf (Scanf.format_from_string (Locale.tr key) "%d %d") a b
    with _ -> Printf.sprintf "%d / %d" a b
  in
  Locale.display_current text

let search_page_label (page : int) : string =
  search_fmt1 "search.page_fmt" page

let search_result_page (r : search_result) : int =
  if !fixed_mode_ref then r.sres_chapter + 1
  else begin
    let ch = r.sres_chapter in
    if ch >= 0 && ch < Array.length !ch_pages_cache
       && !ch_pages_cache.(ch) = None then
      (try h_layout_chapter ch with _ -> ());
    match h_page_of_anchor ch r.sres_start with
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
        else loop (h_prev_utf8_boundary s end_pos)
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
      match h_anchor_of_page (max 0 (bm.Db.bm_page - 1)) with
      | Some (ch, o) -> (ch, o)
      | None -> (-1, -1)
  in
  if !fixed_mode_ref && ch_idx >= 0 then ignore (h_fixed_lazy_page_text ch_idx);
  if ch_idx >= 0 && ch_idx < Array.length !ch_texts_cache then begin
    let text = !ch_texts_cache.(ch_idx) in
    let n = String.length text in
    let start = max 0 (min n off) in
    let max_bytes = 240 in
    let end_pos =
      if start + max_bytes >= n then n
      else h_prev_utf8_boundary text (start + max_bytes)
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
  let book_id = h_current_book_id () in
  let bookmarks =
    match !db_ref with
    | Some db when book_id <> "" ->
        (try h_load_book_bookmarks db book_id with _ -> [])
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
    let cur_page = h_current_page_1 () in
    let rows =
      List.map (fun (bm : Db.bookmark) ->
        let page = h_bookmark_display_page bm in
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
      h_flash_text_range r.sres_chapter r.sres_start r.sres_end;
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
  if plugin_enabled "Search" then
  let n = Array.length !search_results_ref in
  if n > 0 then begin
    let idx =
      if !search_current_ref < 0 then 0
      else (!search_current_ref + 1) mod n
    in
    jump_to_search_result idx
  end

let search_prev () =
  if plugin_enabled "Search" then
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
(* 插件侧栏内容：渲染 Kernel 插件通过 sidebar_widget 贡献的布局 *)
let build_plugin_sidebar_content ~(width : int) ~(height : int)
    ~(plugins : (string * Bogue.Layout.t) list) () : Bogue.Layout.t =
  let open Bogue in
  let theme_mode = current_theme_mode () in
  let theme = Styles.get_theme theme_mode in
  let panel_bg =
    if theme_mode = `Light then (240, 240, 240)
    else theme.Styles.sidebar_bg
  in
  let text_rgb = theme.Styles.text_color in
  let accent_rgb = theme.Styles.accent_color in
  let line_rgb =
    if theme_mode = `Light then (215, 215, 215)
    else if theme_mode = `Dark then (54, 54, 54)
    else if theme_mode = `Paper then (205, 192, 168)
    else rgb_mix text_rgb theme.Styles.sidebar_bg 0.2
  in
  let section_w = max 40 (width - 16) in
  let section (name, layout) =
    let header =
      Layout.resident ~w:section_w ~h:22
        (Widget.label ~size:12 ~align:Draw.Min
           ~fg:(Draw.opaque accent_rgb) name)
    in
    let sep =
      Layout.resident ~w:section_w ~h:1
        (Widget.box ~w:section_w ~h:1
           ~style:(Style.of_bg (Style.opaque_bg line_rgb)) ())
    in
    Layout.tower ~name:("plugin_sidebar_" ^ name) ~sep:4 ~hmargin:0
      ~vmargin:0 [header; sep; layout]
  in
  let body =
    Layout.tower ~name:"plugin_sidebar_content" ~sep:10 ~hmargin:8
      ~vmargin:8 ~align:Draw.Min
      ~background:(Layout.opaque_bg panel_bg)
      (List.map section plugins)
  in
  Layout.disable_resize body;
  (* 高度不足时由父布局裁切；保留 height 参数用于日志/兼容 *)
  ignore height;
  body

let build_left_panel () : Bogue.Layout.t =
  let open Bogue in
  if !search_active_ref && not (plugin_enabled "Search") then begin
    cancel_search_timeout ();
    incr search_generation_ref;
    search_active_ref := false;
    search_query_ref := "";
    search_last_executed_ref := "";
    search_results_ref := [||];
    search_total_ref := 0;
    search_current_ref := -1;
    search_input_ref := None;
    search_count_label_ref := None;
    search_content_ref := None
  end;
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
    if h_current_book_id () <> "" then begin
      let plugin_widgets =
        try h_plugin_sidebar_widgets () with _ -> []
      in
      let has_thumbs = !fixed_mode_ref && !fixed_page_count_ref > 0
                       && plugin_enabled "Thumbnails" in
      if !left_tab_ref = Left_tab_thumbnails && not has_thumbs then
        left_tab_ref := Left_tab_toc;
      if !left_tab_ref = Left_tab_plugins && plugin_widgets = [] then
        left_tab_ref := Left_tab_toc;
      let tabs_spec =
        [(Left_tab_toc, "sidebar.toc")]
        @ (if has_thumbs then [(Left_tab_thumbnails, "sidebar.thumbnails")] else [])
        @ [(Left_tab_bookmarks, "sidebar.bookmarks")]
        @ (if plugin_widgets <> [] then [(Left_tab_plugins, "sidebar.plugins")] else [])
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
        | Left_tab_plugins ->
            clear_thumbnail_state ();
            build_plugin_sidebar_content ~width:w ~height:content_h
              ~plugins:plugin_widgets ()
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
       && h_current_book_id () <> "" then
      refresh_toc ())

(** 打开搜索：切换搜索模式、展开左栏并聚焦搜索框 *)
let open_search () =
  if not (plugin_enabled "Search") then ()
  else if !search_active_ref then begin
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
  | Some db when h_current_book_id () <> "" ->
      let page = h_current_page_1 () in
      (try
         h_load_book_bookmarks db (h_current_book_id ())
         |> List.filter (fun (bm : Db.bookmark) ->
              h_bookmark_display_page bm = page)
       with _ -> [])
  | _ -> []

let is_current_page_bookmarked () : bool =
  current_page_bookmarks () <> []

let toggle_bookmark_current_page () : unit =
  match !db_ref with
  | Some db when h_current_book_id () <> "" ->
      let book_id = h_current_book_id () in
      let page = h_current_page_1 () in
      let existing = current_page_bookmarks () in
      (match existing with
       | _ :: _ ->
           List.iter (fun (bm : Db.bookmark) ->
             (try Db.delete_bookmark db bm.Db.bm_id with _ -> ())
           ) existing
       | [] ->
           let ch_idx, off =
             if !fixed_mode_ref then (!engine_cur_page, 0)
             else match h_anchor_of_page !engine_cur_page with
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
