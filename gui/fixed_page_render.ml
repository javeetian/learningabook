(** 阅读区渲染：固定版式单页/连续/双页渲染、流式文本页渲染、选区/下划线/闪烁图层刷新。 *)

open Runtime_state
open Fixed_layout
open Annotation_model
open Drawing_annotations

type host = {
  h_chapter_of_page : int -> int;
  h_is_front_cover_page : int -> bool;
  h_page_in_chapter : int -> int -> int;
  h_selection_flash_marks : unit -> (int * int * (int * int * int)) list;
  h_selection_range : unit -> (int * int * int) option;
}

let host_ref : host option ref = ref None
let set_host h = host_ref := Some h
let get_host () = match !host_ref with Some h -> h | None -> failwith "render host not initialized"
let h_chapter_of_page a0 = (get_host ()).h_chapter_of_page a0
let h_is_front_cover_page a0 = (get_host ()).h_is_front_cover_page a0
let h_page_in_chapter a0 a1 = (get_host ()).h_page_in_chapter a0 a1
let h_selection_flash_marks () = (get_host ()).h_selection_flash_marks ()
let h_selection_range () = (get_host ()).h_selection_range ()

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
            (match h_selection_range () with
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
          (match h_selection_range () with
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
      (match h_selection_range () with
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
        if h_is_front_cover_page !engine_cur_page
           || (!cover_chapter_index_ref >= 0
               && !cover_chapter_index_ref < Array.length !ch_page_offset
               && h_chapter_of_page !engine_cur_page = !cover_chapter_index_ref
               && h_page_in_chapter !cover_chapter_index_ref !engine_cur_page = 0)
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
             ~marks:(h_selection_flash_marks ()) ~underlines ~cover_image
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
  | Some canvas -> Engine.update_marks canvas (h_selection_flash_marks ())
  | None -> ()

(** 只刷新高亮/笔记下划线图层（复用缓存页内容），增删笔记时避免整页重绘。
    同步刷新选区/闪烁层，避免应用高亮颜色后旧选区预览色块残留在新高亮之上。 *)
let render_underlines_only () =
  if !fixed_mode_ref then render_cur ()
  else
  match !engine_canvas with
  | Some canvas ->
      Engine.update_marks_and_underlines canvas
        (h_selection_flash_marks ()) (current_underlines ())
  | None -> ()

let () = redraw_highlights_ref := render_underlines_only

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
